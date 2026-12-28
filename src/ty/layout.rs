use super::{Base, Shape, Type};
use crate::ast;
use crate::diagnostics::{Diagnostics, primary};
use std::{collections::HashMap, range::Range};

pub struct S {
    ranges: HashMap<ast::StructUnmanaged, Range<usize>>,
    ends: Vec<usize>,
}

impl S {
    fn size(&self, r#struct: ast::StructUnmanaged) -> Option<usize> {
        let range = *self.ranges.get(&r#struct)?;
        Some(self.ends[range].last().copied().unwrap_or(0))
    }

    pub fn field(&self, r#struct: ast::StructUnmanaged, index: usize) -> Range<usize> {
        let fields = &self.ends[self.ranges[&r#struct]];
        let end = fields[index];
        let start = index.checked_sub(1).map_or(0, |prev| fields[prev]);
        (start..end).into()
    }
}

pub fn s<'src>(
    ast: ast::Program<'src>,
    type_expressions: &'src HashMap<ast::TypeExpressionUnmanaged, Type>,
    diagnostics: &mut Diagnostics,
) -> S {
    let mut layouts = S {
        ranges: HashMap::new(),
        ends: Vec::new(),
    };

    let mut tarjan = scc::Tarjan::default();

    let successors = |node: ast::Struct<'src>| {
        node.parameters().filter_map(|it| {
            match type_expressions[&it.ty().unwrap().unmanaged()].base {
                Base::Struct(it) => Some(it),
                _ => None,
            }
        })
    };

    let mut output = |component: &[ast::Struct]| {
        let [it] = *component else {
            let labels = component
                .iter()
                .map(|it| primary(it.name().unwrap().span(), ""));
            diagnostics.error(
                "mutually recursive structs would be infinitely large",
                labels.collect::<Vec<_>>(),
            );
            return;
        };

        if it
            .parameters()
            .map(|field| type_expressions[&field.ty().unwrap().unmanaged()])
            .any(|ty| ty.base == Base::Struct(it))
        {
            diagnostics.error(
                "recursive struct would be infinitely large",
                [primary(it.name().unwrap().span(), "")],
            );
            return;
        }

        let mut struct_size = 0;
        let layout: Vec<usize> = it
            .parameters()
            .map(|field| type_expressions[&field.ty().unwrap().unmanaged()])
            .inspect(|ty| assert_eq!(Shape::Flat, ty.shape))
            .map(|ty| (struct_size += size(ty.base, &layouts), struct_size).1)
            .collect();
        let start = layouts.ends.len();
        layouts.ends.extend(layout);
        let end = layouts.ends.len();
        let range = (start..end).into();
        assert!(layouts.ranges.insert(it.unmanaged(), range).is_none());
    };

    for it in ast.documents().flat_map(ast::Document::structs) {
        tarjan.visit(it, &successors, &ast::Struct::unmanaged, &mut output);
    }

    layouts
}

pub fn size(base: Base, layouts: &S) -> usize {
    match base {
        Base::Unit => 0,
        Base::Num | Base::String | Base::Bool => 1,
        // Recursive structs default to size 0, which is fine since they emit errors,
        // thereby preventing us from ever using any layouts.
        Base::Struct(it) => layouts.size(it.unmanaged()).unwrap_or(0),
        Base::Generic(_) => unreachable!(),
    }
}
