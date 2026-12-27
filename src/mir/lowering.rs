use crate::ast::{self, Node};
use crate::{Diagnostics, diagnostics::primary, mir, name, parser::K, ty};
use map::Id;
use std::collections::HashMap;

pub fn lower<'src>(
    ast: ast::Program<'src>,
    code_map: &'src codemap::CodeMap,
    diagnostics: &mut Diagnostics,
    resolved_variables: &name::S,
    typing: &ty::Ping<'src>,
    layouts: &ty::layout::S,
) -> mir::Program<'src> {
    let function_asts = || {
        ast.documents()
            .flat_map(ast::Document::functions)
            .chain(
                ast.documents()
                    .flat_map(ast::Document::sprites)
                    .flat_map(ast::Sprite::functions),
            )
            .filter_map(|it| Some((it, it.body()?)))
    };

    let mut program = mir::Program::default();
    let function_bodies: HashMap<_, _> = function_asts()
        .map(|(it, _)| it.unmanaged())
        .zip(std::iter::repeat_with(|| {
            program.basic_blocks.insert(mir::BasicBlock(Vec::new()))
        }))
        .collect();

    program.function_signatures = function_asts()
        .map(|(function, _)| {
            let body = function_bodies[&function.unmanaged()];
            let signature = lower_function_signature(code_map, typing, layouts, function);
            (body, signature)
        })
        .collect();

    let mut context = Context {
        program,
        code_map,
        diagnostics,
        resolved_variables,
        typing,
        layouts,
        function_bodies,
        variables: HashMap::new(),
        current_function: None,
        list_constants: HashMap::new(),
        ref_constants: HashMap::new(),
    };

    for it in ast.documents().flat_map(ast::Document::lets).chain(
        ast.documents()
            .flat_map(ast::Document::sprites)
            .flat_map(ast::Sprite::lets),
    ) {
        lower_let(it, None, &mut context);
    }

    for (function, body) in function_asts() {
        let basic_block = context.function_bodies[&function.unmanaged()];
        context.current_function = Some(function);
        for statement in body.statements() {
            lower_statement(statement, basic_block, &mut context);
        }
    }

    context.program
}

fn lower_function_signature<'src>(
    code_map: &'src codemap::CodeMap,
    typing: &ty::Ping,
    layouts: &HashMap<ast::StructUnmanaged, Vec<std::range::Range<usize>>>,
    function: ast::Function,
) -> mir::FunctionSignature<'src> {
    let pos = function.syntax().span().low();
    let file = code_map.find_file(pos);
    let name = file.source_slice(function.name().unwrap().span());
    match name {
        "when-flag-clicked" => mir::FunctionSignature::WhenFlagClicked,
        "when-key-pressed" => mir::FunctionSignature::WhenKeyPressed {
            key: function.tag().unwrap().span().low(),
        },
        "when-cloned" => mir::FunctionSignature::WhenCloned,
        "when-received" => mir::FunctionSignature::WhenReceived {
            message: function.tag().unwrap().span().low(),
        },
        _ => mir::FunctionSignature::Normal {
            name,
            parameter_count: function
                .parameters()
                .map(|it| typing.type_expressions[&it.ty().unwrap().unmanaged()])
                .map(|it| ty::layout::size(it.base, layouts))
                .sum(),
            return_value_count: ty::layout::size(
                ty::returned_by(function.into(), &typing.type_expressions)
                    .unwrap()
                    .base,
                layouts,
            ),
        },
    }
}

struct Context<'src, 'lower> {
    program: mir::Program<'src>,
    code_map: &'lower codemap::CodeMap,
    diagnostics: &'lower mut Diagnostics,
    resolved_variables: &'lower name::S,
    typing: &'lower ty::Ping<'src>,
    layouts: &'lower ty::layout::S,
    function_bodies: HashMap<ast::FunctionUnmanaged, Id<mir::BasicBlock>>,
    variables: HashMap<ast::VariableDefinitionUnmanaged, Vec<Id<mir::Variable>>>,
    current_function: Option<ast::Function<'src>>,
    list_constants: HashMap<ast::VariableDefinitionUnmanaged, Vec<map::Id<mir::List>>>,
    ref_constants: HashMap<ast::VariableDefinitionUnmanaged, Vec<mir::Ref>>,
}

fn lower_block(block: ast::Block, c: &mut Context) -> Id<mir::BasicBlock> {
    let basic_block = c.program.basic_blocks.insert(mir::BasicBlock(Vec::new()));
    for statement in block.statements() {
        lower_statement(statement, basic_block, c);
    }
    basic_block
}

fn lower_statement(statement: ast::Statement, basic_block: Id<mir::BasicBlock>, c: &mut Context) {
    match statement {
        ast::Statement::Let(it) => lower_let(it, Some(basic_block), c),
        ast::Statement::If(it) => {
            let Ok(condition) =
                lower_value_expression(it.condition().unwrap(), Some(basic_block), c)
            else {
                return;
            };
            let condition = one(condition);
            let then = lower_block(it.then().unwrap(), c);
            let r#else = c.program.basic_blocks.insert(mir::BasicBlock(Vec::new()));
            if let Some(else_clause) = it.else_clause() {
                if let Some(else_if) = else_clause.if_() {
                    lower_statement(ast::Statement::If(else_if), r#else, c);
                } else {
                    for inner_statement in else_clause.block().unwrap().statements() {
                        lower_statement(inner_statement, r#else, c);
                    }
                }
            }
            let op = c.program.ops.insert(mir::Op::If {
                condition,
                then,
                r#else,
            });
            c.program.basic_blocks[basic_block].0.push(op);
        }
        ast::Statement::Forever(it) => {
            let body = lower_block(it.body().unwrap(), c);
            let op = c.program.ops.insert(mir::Op::Forever(body));
            c.program.basic_blocks[basic_block].0.push(op);
        }
        ast::Statement::While(it) => lower_while(
            it.condition().unwrap(),
            it.body().unwrap(),
            LoopKind::While,
            basic_block,
            c,
        ),
        ast::Statement::Until(it) => lower_while(
            it.condition().unwrap(),
            it.body().unwrap(),
            LoopKind::Until,
            basic_block,
            c,
        ),
        ast::Statement::For(it) => {
            let value = mir::Constant::Num(0.0);
            let variable = c.program.variables.insert(mir::Variable { value });
            let node = it.variable().unwrap().unmanaged();
            assert!(c.variables.insert(node, [variable].into()).is_none());
            let Ok(times) = lower_value_expression(it.times().unwrap(), Some(basic_block), c)
            else {
                return;
            };
            let times = one(times);
            let body = lower_block(it.body().unwrap(), c);
            let op = c.program.ops.insert(mir::Op::For {
                variable,
                times,
                body,
            });
            c.program.basic_blocks[basic_block].0.push(op);
        }
        ast::Statement::Return(it) => {
            let Ok(values) = lower_value_expression(it.expression().unwrap(), Some(basic_block), c)
            else {
                return;
            };
            let op = c.program.ops.insert(mir::Op::Return { values });
            c.program.basic_blocks[basic_block].0.push(op);
        }
        ast::Statement::Expression(it) => {
            let Ok(values) = lower_value_expression(it, Some(basic_block), c) else {
                return;
            };
            assert!(values.is_empty());
        }
    }
}

fn lower_let(it: ast::Let, basic_block: Option<Id<mir::BasicBlock>>, c: &mut Context) {
    let node = it.variable().unwrap().unmanaged();
    let initializer = it.initializer().unwrap();
    match c.typing.expression_types[&initializer.unmanaged()].shape {
        ty::Shape::Flat => {
            let Ok(values) = lower_value_expression(it.initializer().unwrap(), basic_block, c)
            else {
                return;
            };
            let variables = if let Some(basic_block) = basic_block {
                let variables = Vec::from_fn(values.len(), |_| {
                    let value = mir::Constant::PLACEHOLDER;
                    c.program.variables.insert(mir::Variable { value })
                });
                let stores = std::iter::zip(&variables, values).map(|(&mir_variable, value)| {
                    c.program.ops.insert(mir::Op::Store {
                        target: mir::Ref::Variable(mir_variable),
                        value,
                    })
                });
                c.program.basic_blocks[basic_block].0.extend(stores);
                variables
            } else {
                values
                    .iter()
                    .map(|&value| {
                        let mir::Value::Constant(value) = value else {
                            unreachable!();
                        };
                        c.program.variables.insert(mir::Variable { value })
                    })
                    .collect()
            };
            assert!(c.variables.insert(node, variables).is_none());
        }
        ty::Shape::List => {
            let Ok(list) = lower_list_expression(initializer, basic_block, c) else {
                return;
            };
            assert!(c.list_constants.insert(node, list).is_none());
        }
        ty::Shape::Ref => {
            let Ok(r#ref) = lower_ref_expression(initializer, basic_block, c) else {
                return;
            };
            assert!(c.ref_constants.insert(node, r#ref).is_none());
        }
    }
}

#[derive(Clone, Copy)]
enum LoopKind {
    While,
    Until,
}

fn lower_while(
    condition: ast::Expression<'_>,
    body: ast::Block<'_>,
    kind: LoopKind,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context<'_, '_>,
) {
    let variable = c.program.variables.insert(mir::Variable {
        value: mir::Constant::PLACEHOLDER,
    });
    let condition_block = c.program.basic_blocks.insert(mir::BasicBlock(Vec::new()));
    let Ok(condition) = lower_value_expression(condition, Some(condition_block), c) else {
        return;
    };
    let mut condition = one(condition);
    match kind {
        LoopKind::While => {}
        LoopKind::Until => {
            let not = c.program.ops.insert(mir::Op::Not(condition));
            c.program.basic_blocks[condition_block].0.push(not);
            condition = mir::Value::Op(not);
        }
    }
    let target = mir::Ref::Variable(variable);
    let store = c.program.ops.insert(mir::Op::Store {
        target,
        value: condition,
    });
    c.program.basic_blocks[condition_block].0.push(store);
    let body = lower_block(body, c);
    let op = c.program.ops.insert(mir::Op::While {
        variable,
        condition: condition_block,
        body,
    });
    c.program.basic_blocks[basic_block].0.push(op);
}

fn lower_value_expression(
    expression: ast::Expression,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<mir::Value>, ()> {
    match expression {
        ast::Expression::Lvalue(_) | ast::Expression::ListConstructor(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => {
            lower_value_expression(it.inner().unwrap(), basic_block, c)
        }
        ast::Expression::Variable(it) => {
            let basic_block = basic_block.ok_or_else(|| {
                c.diagnostics.error(
                    "non-constant variable cannot be used in constant",
                    [primary(expression.syntax().span(), "")],
                );
            })?;
            Ok(lower_variable(it, basic_block, c))
        }
        ast::Expression::FunctionCall(it) => lower_call(it, basic_block, c),
        ast::Expression::Index(it) => {
            let basic_block = basic_block.ok_or_else(|| {
                c.diagnostics.error(
                    "indexing is not supported in constants",
                    [primary(expression.syntax().span(), "")],
                );
            })?;
            let sources = lower_index(it, basic_block, c)?;
            Ok(load(sources, basic_block, c))
        }
        ast::Expression::NamedArgument(it) => {
            lower_value_expression(it.value().unwrap(), basic_block, c)
        }
        ast::Expression::Literal(it) => {
            Ok([mir::Value::Constant(eval_literal(it, c.code_map))].into())
        }
        ast::Expression::TypeAscription(it) => {
            lower_value_expression(it.inner().unwrap(), basic_block, c)
        }
        ast::Expression::FieldAccess(it) => lower_field_access(it, basic_block, c),
    }
}

fn lower_list_expression(
    expression: ast::Expression,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<Id<mir::List>>, ()> {
    match expression {
        ast::Expression::FunctionCall(_)
        | ast::Expression::Index(_)
        | ast::Expression::Literal(_)
        | ast::Expression::Lvalue(_)
        | ast::Expression::FieldAccess(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => {
            lower_list_expression(it.inner().unwrap(), basic_block, c)
        }
        ast::Expression::Variable(it) => {
            Ok(c.list_constants[c.resolved_variables.get(&it.unmanaged()).unwrap()].clone())
        }
        ast::Expression::NamedArgument(it) => {
            lower_list_expression(it.value().unwrap(), basic_block, c)
        }
        ast::Expression::ListConstructor(it) => {
            lower_list_constructor(it, expression.unmanaged(), basic_block, c)
        }
        ast::Expression::TypeAscription(it) => {
            lower_list_expression(it.inner().unwrap(), basic_block, c)
        }
    }
}

fn lower_list_constructor(
    it: ast::ListConstructor,
    unmanaged: ast::ExpressionUnmanaged,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<Id<mir::List>>, ()> {
    let base = c.typing.expression_types[&unmanaged].base;
    let size = ty::layout::size(base, c.layouts);

    if let Some(basic_block) = basic_block {
        let lists = Vec::from_fn(size, |_| c.program.lists.insert(mir::List::default()));
        c.program.basic_blocks[basic_block].0.extend(
            lists
                .iter()
                .map(|&list| c.program.ops.insert(mir::Op::DeleteAll(list))),
        );
        for item in it.iter() {
            let values = lower_value_expression(item, Some(basic_block), c)?;
            c.program.basic_blocks[basic_block].0.extend(
                std::iter::zip(&lists, values)
                    .map(|(&list, value)| c.program.ops.insert(mir::Op::Push { list, value })),
            );
        }
        Ok(lists)
    } else {
        let mut initializers = Vec::from_fn(size, |_| Vec::new());
        for item in it.iter() {
            let item = lower_value_expression(item, None, c)?;
            for (initializer, value) in std::iter::zip(&mut initializers, item) {
                let mir::Value::Constant(value) = value else {
                    unreachable!()
                };
                initializer.push(value);
            }
        }
        Ok(initializers
            .into_iter()
            .map(|initializer| c.program.lists.insert(mir::List { items: initializer }))
            .collect())
    }
}

fn lower_ref_expression(
    expression: ast::Expression,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<mir::Ref>, ()> {
    match expression {
        ast::Expression::FunctionCall(_)
        | ast::Expression::Index(_)
        | ast::Expression::Literal(_)
        | ast::Expression::ListConstructor(_)
        | ast::Expression::FieldAccess(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => {
            lower_ref_expression(it.inner().unwrap(), basic_block, c)
        }
        ast::Expression::Variable(it) => {
            Ok(c.ref_constants[c.resolved_variables.get(&it.unmanaged()).unwrap()].clone())
        }
        ast::Expression::NamedArgument(it) => {
            lower_ref_expression(it.value().unwrap(), basic_block, c)
        }
        ast::Expression::Lvalue(it) => lower_lvalue(it.inner().unwrap(), basic_block, c),
        ast::Expression::TypeAscription(it) => {
            lower_ref_expression(it.inner().unwrap(), basic_block, c)
        }
    }
}

fn lower_variable(
    it: ast::Variable,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Value> {
    let definition = c.resolved_variables[&it.unmanaged()];
    if let Some(variables) = c.variables.get(&definition) {
        let basic_block = &mut c.program.basic_blocks[basic_block].0;
        let start = basic_block.len();
        let variables = variables.iter().copied().map(mir::Ref::Variable);
        basic_block.extend(variables.map(|source| c.program.ops.insert(mir::Op::Load { source })));
        let ops = basic_block[start..].iter().map(|&op| mir::Value::Op(op));
        ops.collect()
    } else {
        let function = c.current_function.unwrap();
        let parameter = function
            .parameters()
            .position(|parameter| {
                parameter
                    .internal_name()
                    .is_some_and(|name| name.unmanaged() == definition)
            })
            .unwrap();
        let mut range = 0..0;
        for ty in function
            .parameters()
            .map(|p| c.typing.type_expressions[&p.ty().unwrap().unmanaged()])
            .take(parameter + 1)
        {
            range = range.end..range.end + ty::layout::size(ty.base, c.layouts);
        }
        range
            .map(|index| mir::Value::FunctionParameter { index })
            .collect()
    }
}

fn lower_field_access(
    access: ast::FieldAccess,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<mir::Value>, ()> {
    let mut values = lower_value_expression(access.aggregate(), basic_block, c)?;
    let ty = c.typing.expression_types[&access.aggregate().unmanaged()];
    assert_eq!(ty::Shape::Flat, ty.shape);
    let ty::Base::Struct(ty) = ty.base else {
        unreachable!();
    };
    let field_name = {
        let span = access.field().unwrap().span();
        c.code_map.find_file(span.low()).source_slice(span)
    };
    let file = c.code_map.find_file(ty.syntax().span().low());
    let field_index: usize = ty
        .parameters()
        .position(|field| {
            field
                .internal_name()
                .is_some_and(|it| file.source_slice(it.syntax().span()) == field_name)
        })
        .unwrap();
    let range = c.layouts[&ty.unmanaged()][field_index];
    Ok(values.drain(range).collect())
}

fn lower_lvalue(
    expression: ast::Expression,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<mir::Ref>, ()> {
    match expression {
        ast::Expression::Parenthesized(_)
        | ast::Expression::FunctionCall(_)
        | ast::Expression::NamedArgument(_)
        | ast::Expression::Literal(_)
        | ast::Expression::Lvalue(_)
        | ast::Expression::ListConstructor(_)
        | ast::Expression::TypeAscription(_) => unreachable!(),

        ast::Expression::Variable(it) => Ok(c.variables[&c.resolved_variables[&it.unmanaged()]]
            .iter()
            .map(|&it| mir::Ref::Variable(it))
            .collect()),
        ast::Expression::Index(it) => {
            let basic_block = basic_block.ok_or_else(|| {
                c.diagnostics.error(
                    "indexing is not supported in constants",
                    [primary(expression.syntax().span(), "")],
                );
            })?;
            Ok(lower_index(it, basic_block, c)?.collect())
        }
        ast::Expression::FieldAccess(access) => lower_lvalue_field_access(access, basic_block, c),
    }
}

fn lower_index<'src>(
    it: ast::Index<'src>,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Result<impl Iterator<Item = mir::Ref> + 'src, ()> {
    let lists = lower_list_expression(it.lhs().unwrap(), Some(basic_block), c)?;
    let index = one(lower_value_expression(
        it.rhs().unwrap(),
        Some(basic_block),
        c,
    )?);
    Ok(lists
        .into_iter()
        .map(move |list| mir::Ref::List { list, index }))
}

fn lower_lvalue_field_access(
    access: ast::FieldAccess,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<mir::Ref>, ()> {
    let mut refs = lower_lvalue(access.aggregate(), basic_block, c)?;
    let ty = c.typing.expression_types[&access.aggregate().unmanaged()];
    assert_eq!(ty::Shape::Flat, ty.shape);
    let ty::Base::Struct(ty) = ty.base else {
        unreachable!();
    };
    let name = {
        let span = access.field().unwrap().span();
        c.code_map.find_file(span.low()).source_slice(span)
    };
    let file = c.code_map.find_file(ty.syntax().span().low());
    let field_index: usize = ty
        .parameters()
        .position(|field| {
            field
                .internal_name()
                .is_some_and(|it| file.source_slice(it.syntax().span()) == name)
        })
        .unwrap();
    let range = c.layouts[&ty.unmanaged()][field_index];
    Ok(refs.drain(range).collect())
}

fn lower_call(
    call: ast::FunctionCall,
    basic_block: Option<Id<mir::BasicBlock>>,
    c: &mut Context,
) -> Result<Vec<mir::Value>, ()> {
    let mut values = Vec::<Vec<mir::Value>>::new();
    let mut lists = None;
    let mut refs = None;

    for argument in call.arguments() {
        match c.typing.expression_types[&argument.unmanaged()].shape {
            ty::Shape::Flat => values.push(lower_value_expression(argument, basic_block, c)?),
            ty::Shape::List => {
                assert!(lists.is_none());
                lists = Some(lower_list_expression(argument, basic_block, c)?);
            }
            ty::Shape::Ref => {
                assert!(refs.is_none());
                refs = Some(lower_ref_expression(argument, basic_block, c)?);
            }
        }
    }

    let function_like = c.typing.resolved_calls[&call.unmanaged()];
    let Some(function) = ast::Function::cast(function_like.syntax()) else {
        assert!(ast::Struct::cast(function_like.syntax()).is_some());
        return Ok(values.into_iter().flatten().collect());
    };

    assert!(
        function.kw_inline().is_none(),
        "inline functions emit diagnostics during type checking"
    );

    let basic_block = basic_block.ok_or_else(|| {
        c.diagnostics.error(
            "non-constructor function calls are not supported in constants",
            [primary(call.syntax().span(), "")],
        );
    })?;

    if function.body().is_none() {
        let lists = lists.as_deref().unwrap_or_default();
        let refs = refs.as_deref().unwrap_or_default();
        let result = lower_intrinsic_call(function, &values, lists, refs, basic_block, c);
        return Ok(result);
    }

    let function = c.function_bodies[&function.unmanaged()];
    let call_op = c.program.ops.insert(mir::Op::Call {
        function,
        arguments: values.into_iter().flatten().collect(),
    });
    c.program.basic_blocks[basic_block].0.push(call_op);

    let return_value_count = c.program.function_signatures[&function]
        .return_value_count()
        .unwrap_or_default();
    Ok(Vec::from_fn(return_value_count, |index| {
        mir::Value::Returned {
            callee: function,
            index,
        }
    }))
}

fn lower_intrinsic_call(
    function: ast::Function,
    values: &[Vec<mir::Value>],
    lists: &[Id<mir::List>],
    refs: &[mir::Ref],
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Value> {
    let name = function.name().unwrap().span();
    match c.code_map.find_file(name.low()).source_slice(name) {
        "get" => load(refs.iter().copied(), basic_block, c),
        "=" => {
            let [values] = values else { unreachable!() };
            let ops = std::iter::zip(refs, values)
                .map(|(&target, &value)| c.program.ops.insert(mir::Op::Store { target, value }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "push" => {
            let [values] = values else { unreachable!() };
            let ops = std::iter::zip(lists, values)
                .map(|(&list, &value)| c.program.ops.insert(mir::Op::Push { list, value }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "delete" => {
            let [values] = values else { unreachable!() };
            let [index] = **values else { unreachable!() };
            let lists = lists.iter();
            let ops = lists.map(|&list| c.program.ops.insert(mir::Op::Delete { list, index }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "pop" => {
            let lists = lists.iter();
            let ops = lists.map(|&list| c.program.ops.insert(mir::Op::DeleteLast(list)));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "delete-all" => {
            let lists = lists.iter();
            let ops = lists.map(|&list| c.program.ops.insert(mir::Op::DeleteAll(list)));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "insert" => {
            let [values, index] = values else {
                unreachable!();
            };
            let [index] = **index else { unreachable!() };
            let ops = std::iter::zip(lists.iter().copied(), values)
                .map(|(list, &value)| c.program.ops.insert(mir::Op::Insert { list, value, index }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "replace-last" => {
            let lists = lists.iter();
            let [values] = values else { unreachable!() };
            let ops = std::iter::zip(lists.map(|&list| mir::Ref::Last { list }), values)
                .map(|(target, &value)| c.program.ops.insert(mir::Op::Store { target, value }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "last" => {
            let lists = lists.iter();
            load(lists.map(|&list| mir::Ref::Last { list }), basic_block, c)
        }
        "index" => {
            let &[list] = lists else { unreachable!() };
            let [values] = values else { unreachable!() };
            let [value] = **values else { unreachable!() };
            let op = c.program.ops.insert(mir::Op::Index { list, value });
            [mir::Value::Op(op)].into()
        }
        "length" if values.is_empty() => {
            let &[list] = lists else {
                todo!("lower length([]ZST)");
            };
            let op = c.program.ops.insert(mir::Op::Length(list));
            [mir::Value::Op(op)].into()
        }
        "contains" if let &[list] = lists => {
            let [values] = values else { unreachable!() };
            let [value] = **values else { unreachable!() };
            let op = c.program.ops.insert(mir::Op::Contains { list, value });
            [mir::Value::Op(op)].into()
        }
        "not" => {
            let [values] = values else { unreachable!() };
            let [value] = **values else { unreachable!() };
            [mir::Value::Op(c.program.ops.insert(mir::Op::Not(value)))].into()
        }
        _ => {
            let arguments = values.iter().flatten().copied().collect();
            let op = c.program.ops.insert(mir::Op::Intrinsic { name, arguments });
            c.program.basic_blocks[basic_block].0.push(op);
            let return_ty = ty::returned_by(function.into(), &c.typing.type_expressions).unwrap();
            (return_ty != ty::Base::Unit)
                .then_some(mir::Value::Op(op))
                .into_iter()
                .collect()
        }
    }
}

fn load(
    sources: impl Iterator<Item = mir::Ref>,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Value> {
    let basic_block = &mut c.program.basic_blocks[basic_block].0;
    let start = basic_block.len();
    basic_block.extend(sources.map(|source| c.program.ops.insert(mir::Op::Load { source })));
    basic_block[start..]
        .iter()
        .map(|&it| mir::Value::Op(it))
        .collect()
}

pub fn eval_literal(literal: ast::Literal, code_map: &codemap::CodeMap) -> mir::Constant {
    match literal {
        ast::Literal::DecimalNumber(it) => {
            let span = it.syntax().span();
            let file = code_map.find_file(span.low());
            let number = file.source_slice(span).parse().unwrap();
            mir::Constant::Num(number)
        }
        ast::Literal::String(it) => mir::Constant::String(it.syntax().span().low()),
        ast::Literal::BinaryNumber(it) => float(2, it.syntax(), code_map),
        ast::Literal::OctalNumber(it) => float(8, it.syntax(), code_map),
        ast::Literal::HexadecimalNumber(it) => float(16, it.syntax(), code_map),
        ast::Literal::KwFalse(_) => mir::Constant::Bool(false),
        ast::Literal::KwTrue(_) => mir::Constant::Bool(true),
    }
}

fn float(radix: u32, node: cst::Node<K>, code_map: &codemap::CodeMap) -> mir::Constant {
    let span = node.span();
    let text = code_map.find_file(span.low()).source_slice(span);
    let sign = if text.starts_with('-') { -1.0 } else { 1.0 };
    let text = &text.strip_prefix(['+', '-']).unwrap_or(text)[2..];
    #[expect(
        clippy::cast_precision_loss,
        reason = "These are float literals. `u64` is only used as an implementation detail."
    )]
    let number = u64::from_str_radix(text, radix).unwrap() as f64 * sign;
    mir::Constant::Num(number)
}

fn one<T>(values: Vec<T>) -> T {
    <(_,)>::from(<[_; 1]>::try_from(values).unwrap_or_else(|_| unreachable!())).0
}
