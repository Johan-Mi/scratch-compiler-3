use super::{Base, Shape, Type};
use crate::ast;
use crate::diagnostics::{Diagnostics, primary};
use std::{collections::HashMap, ops::Range};

pub struct Layout(Vec<usize>);

impl Layout {
    pub fn size(&self) -> usize {
        self.0.last().copied().unwrap_or(0)
    }

    pub fn field(&self, index: usize) -> Range<usize> {
        let end = self.0[index];
        let start = index.checked_sub(1).map_or(0, |prev| self.0[prev]);
        start..end
    }
}

pub type S = HashMap<ast::StructUnmanaged, Layout>;

pub fn s<'src>(
    ast: ast::Program<'src>,
    type_expressions: &'src HashMap<ast::TypeExpressionUnmanaged, Type>,
    diagnostics: &mut Diagnostics,
) -> S {
    let mut layouts = S::new();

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

        let mut end = 0;
        let layout = it
            .parameters()
            .map(|field| type_expressions[&field.ty().unwrap().unmanaged()])
            .inspect(|ty| assert_eq!(Shape::Flat, ty.shape))
            .map(|ty| (end += size(ty.base, &layouts), end).1)
            .collect();
        assert!(layouts.insert(it.unmanaged(), Layout(layout)).is_none());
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
        Base::Struct(it) => layouts.get(&it.unmanaged()).map_or(0, Layout::size),
        Base::Generic(_) => unreachable!(),
    }
}
