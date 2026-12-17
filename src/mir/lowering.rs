use crate::ast::{self, Node};
use crate::{constant, mir, name, ty};
use map::Id;
use std::collections::HashMap;

pub fn lower<'src>(
    ast: ast::Program<'src>,
    code_map: &'src codemap::CodeMap,
    resolved_variables: &name::S,
    typing: &ty::Ping<'src>,
    layouts: &ty::layout::S,
    constants: &constant::S,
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
    let functions: HashMap<_, _> = function_asts()
        .map(|(it, _)| it.unmanaged())
        .zip(std::iter::repeat_with(|| {
            program.basic_blocks.insert(mir::BasicBlock(Vec::new()))
        }))
        .collect();

    let variables = constants
        .global_variables
        .iter()
        .map(|(source_variable, values)| {
            let mir_variables = values
                .iter()
                .map(|&value| program.variables.insert(mir::Variable { value }));
            (*source_variable, mir_variables.collect())
        })
        .collect();

    program.functions = function_asts()
        .map(|(function, _)| {
            let pos = function.syntax().span().low();
            let basic_block = functions[&function.unmanaged()];
            let file = code_map.find_file(pos);
            let name = file.source_slice(function.name().unwrap().span());
            let function = match name {
                "when-flag-clicked" => mir::Function::WhenFlagClicked,
                "when-key-pressed" => mir::Function::WhenKeyPressed {
                    key: function.tag().unwrap().span().low(),
                },
                "when-cloned" => mir::Function::WhenCloned,
                "when-received" => mir::Function::WhenReceived {
                    message: function.tag().unwrap().span().low(),
                },
                _ => mir::Function::Normal {
                    name,
                    parameter_count: ty::parameters_of(function, &typing.type_expressions)
                        .map(|it| ty::layout::size(it.base, layouts))
                        .sum(),
                    return_value_count: ty::layout::size(
                        ty::returned_by(function.into(), &typing.type_expressions)
                            .unwrap()
                            .base,
                        layouts,
                    ),
                },
            };
            (basic_block, function)
        })
        .collect();

    let mut context = Context {
        program,
        code_map,
        resolved_variables,
        typing,
        layouts,
        functions,
        variables,
        current_function: None,
    };

    for (function, body) in function_asts() {
        let basic_block = context.functions[&function.unmanaged()];
        context.current_function = Some(function);
        for statement in body.statements() {
            lower_statement(statement, basic_block, &mut context);
        }
    }

    context.program
}

struct Context<'src, 'lower> {
    program: mir::Program<'src>,
    code_map: &'lower codemap::CodeMap,
    resolved_variables: &'lower name::S,
    typing: &'lower ty::Ping<'src>,
    layouts: &'lower ty::layout::S,
    functions: HashMap<ast::FunctionUnmanaged, Id<mir::BasicBlock>>,
    variables: HashMap<ast::VariableDefinitionUnmanaged, Vec<Id<mir::Variable>>>,
    current_function: Option<ast::Function<'src>>,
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
        ast::Statement::Let(it) => {
            let values = lower_value_expression(it.value().unwrap(), basic_block, c);
            let variables = Vec::from_fn(values.len(), |_| {
                let value = mir::Constant::PLACEHOLDER;
                c.program.variables.insert(mir::Variable { value })
            });
            let stores = std::iter::zip(&variables, values).map(|(&variable, value)| {
                c.program.ops.insert(mir::Op::Store {
                    target: mir::Ref::Variable(variable),
                    value,
                })
            });
            c.program.basic_blocks[basic_block].0.extend(stores);
            let node = it.variable().unwrap().unmanaged();
            assert!(c.variables.insert(node, variables).is_none());
        }
        ast::Statement::If(it) => {
            let condition = one(lower_value_expression(
                it.condition().unwrap(),
                basic_block,
                c,
            ));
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
            let times = one(lower_value_expression(it.times().unwrap(), basic_block, c));
            let body = lower_block(it.body().unwrap(), c);
            let op = c.program.ops.insert(mir::Op::For {
                variable,
                times,
                body,
            });
            c.program.basic_blocks[basic_block].0.push(op);
        }
        ast::Statement::Return(it) => {
            let values = lower_value_expression(it.expression().unwrap(), basic_block, c);
            let op = c.program.ops.insert(mir::Op::Return { values });
            c.program.basic_blocks[basic_block].0.push(op);
        }
        ast::Statement::Expression(it) => {
            assert!(lower_value_expression(it, basic_block, c).is_empty());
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
    let mut value = one(lower_value_expression(condition, condition_block, c));
    match kind {
        LoopKind::While => {}
        LoopKind::Until => {
            let not = c.program.ops.insert(mir::Op::Not(value));
            c.program.basic_blocks[condition_block].0.push(not);
            value = mir::Value::Op(not);
        }
    }
    let target = mir::Ref::Variable(variable);
    let store = c.program.ops.insert(mir::Op::Store { target, value });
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
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Value> {
    match expression {
        ast::Expression::Lvalue(_) | ast::Expression::ListConstructor(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => {
            lower_value_expression(it.inner().unwrap(), basic_block, c)
        }
        ast::Expression::Variable(it) => lower_variable(it, basic_block, c),
        ast::Expression::FunctionCall(it) => lower_call(it, basic_block, c),
        ast::Expression::Index(it) => {
            let lists = lower_list_expression(it.lhs().unwrap(), basic_block, c);
            let index = one(lower_value_expression(it.rhs().unwrap(), basic_block, c));
            let basic_block = &mut c.program.basic_blocks[basic_block].0;
            let start = basic_block.len();
            basic_block.extend(lists.iter().map(|&list| {
                let source = mir::Ref::List { list, index };
                c.program.ops.insert(mir::Op::Load { source })
            }));
            let ops = basic_block[start..].iter().map(|&op| mir::Value::Op(op));
            ops.collect()
        }
        ast::Expression::NamedArgument(it) => {
            lower_value_expression(it.value().unwrap(), basic_block, c)
        }
        ast::Expression::DecimalNumber(_)
        | ast::Expression::BinaryNumber(_)
        | ast::Expression::OctalNumber(_)
        | ast::Expression::HexadecimalNumber(_)
        | ast::Expression::String(_)
        | ast::Expression::KwFalse(_)
        | ast::Expression::KwTrue(_) => constant::eval_literal(expression, c.code_map)
            .into_iter()
            .map(mir::Value::Constant)
            .collect(),
        ast::Expression::TypeAscription(it) => {
            lower_value_expression(it.inner().unwrap(), basic_block, c)
        }
        ast::Expression::FieldAccess(it) => lower_field_access(it, basic_block, c),
    }
}

fn lower_list_expression(
    expression: ast::Expression,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<Id<mir::List>> {
    match expression {
        ast::Expression::Variable(_)
        | ast::Expression::FunctionCall(_)
        | ast::Expression::Index(_)
        | ast::Expression::DecimalNumber(_)
        | ast::Expression::BinaryNumber(_)
        | ast::Expression::OctalNumber(_)
        | ast::Expression::HexadecimalNumber(_)
        | ast::Expression::String(_)
        | ast::Expression::KwFalse(_)
        | ast::Expression::KwTrue(_)
        | ast::Expression::Lvalue(_)
        | ast::Expression::FieldAccess(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => {
            lower_list_expression(it.inner().unwrap(), basic_block, c)
        }
        ast::Expression::NamedArgument(it) => {
            lower_list_expression(it.value().unwrap(), basic_block, c)
        }
        ast::Expression::ListConstructor(it) => {
            let base = c.typing.expression_types[&expression.unmanaged()].base;
            let size = ty::layout::size(base, c.layouts);

            let lists = Vec::from_fn(size, |_| c.program.lists.insert(mir::List::default()));
            c.program.basic_blocks[basic_block].0.extend(
                lists
                    .iter()
                    .map(|&list| c.program.ops.insert(mir::Op::DeleteAll(list))),
            );
            for item in it.iter() {
                let values = lower_value_expression(item, basic_block, c);
                c.program.basic_blocks[basic_block].0.extend(
                    std::iter::zip(&lists, values)
                        .map(|(&list, value)| c.program.ops.insert(mir::Op::Push { list, value })),
                );
            }

            lists
        }
        ast::Expression::TypeAscription(it) => {
            lower_list_expression(it.inner().unwrap(), basic_block, c)
        }
    }
}

fn lower_ref_expression(
    expression: ast::Expression,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Ref> {
    match expression {
        ast::Expression::Variable(_)
        | ast::Expression::FunctionCall(_)
        | ast::Expression::Index(_)
        | ast::Expression::DecimalNumber(_)
        | ast::Expression::BinaryNumber(_)
        | ast::Expression::OctalNumber(_)
        | ast::Expression::HexadecimalNumber(_)
        | ast::Expression::String(_)
        | ast::Expression::KwFalse(_)
        | ast::Expression::KwTrue(_)
        | ast::Expression::ListConstructor(_)
        | ast::Expression::FieldAccess(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => {
            lower_ref_expression(it.inner().unwrap(), basic_block, c)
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
        for ty in ty::parameters_of(function, &c.typing.type_expressions).take(parameter + 1) {
            range = range.end..range.end + ty::layout::size(ty.base, c.layouts);
        }
        range
            .map(|index| mir::Value::FunctionParameter { index })
            .collect()
    }
}

fn lower_field_access(
    access: ast::FieldAccess,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Value> {
    let mut values = lower_value_expression(access.aggregate(), basic_block, c);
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
    values.drain(range).collect()
}

fn lower_lvalue(
    expression: ast::Expression,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Ref> {
    match expression {
        ast::Expression::Parenthesized(_)
        | ast::Expression::FunctionCall(_)
        | ast::Expression::NamedArgument(_)
        | ast::Expression::DecimalNumber(_)
        | ast::Expression::BinaryNumber(_)
        | ast::Expression::OctalNumber(_)
        | ast::Expression::HexadecimalNumber(_)
        | ast::Expression::String(_)
        | ast::Expression::KwFalse(_)
        | ast::Expression::KwTrue(_)
        | ast::Expression::Lvalue(_)
        | ast::Expression::ListConstructor(_)
        | ast::Expression::TypeAscription(_) => unreachable!(),

        ast::Expression::Variable(it) => c.variables[&c.resolved_variables[&it.unmanaged()]]
            .iter()
            .map(|&it| mir::Ref::Variable(it))
            .collect(),
        ast::Expression::Index(it) => {
            let lists = lower_list_expression(it.lhs().unwrap(), basic_block, c);
            let index = one(lower_value_expression(it.rhs().unwrap(), basic_block, c));
            let refs = lists.iter().map(|&list| mir::Ref::List { list, index });
            refs.collect()
        }
        ast::Expression::FieldAccess(access) => {
            let mut refs = lower_lvalue(access.aggregate(), basic_block, c);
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
            refs.drain(range).collect()
        }
    }
}

fn lower_call(
    call: ast::FunctionCall,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Value> {
    let mut values = Vec::<Vec<mir::Value>>::new();
    let mut lists = Vec::<Vec<Id<mir::List>>>::new();
    let mut refs = Vec::<Vec<mir::Ref>>::new();

    for argument in call.arguments() {
        match c.typing.expression_types[&argument.unmanaged()].shape {
            ty::Shape::Flat => values.push(lower_value_expression(argument, basic_block, c)),
            ty::Shape::List => lists.push(lower_list_expression(argument, basic_block, c)),
            ty::Shape::Ref => refs.push(lower_ref_expression(argument, basic_block, c)),
        }
    }

    let function_like = c.typing.resolved_calls[&call.unmanaged()];
    let Some(function) = ast::Function::cast(function_like.syntax()) else {
        assert!(ast::Struct::cast(function_like.syntax()).is_some());
        return values.into_iter().flatten().collect();
    };

    assert!(
        function.kw_inline().is_none(),
        "inline functions emit diagnostics during type checking"
    );

    if function.body().is_none() {
        return lower_intrinsic_call(function, values, lists, refs, basic_block, c);
    }

    let function = c.functions[&function.unmanaged()];
    let call_op = c.program.ops.insert(mir::Op::Call {
        function,
        arguments: values.into_iter().flatten().collect(),
    });
    c.program.basic_blocks[basic_block].0.push(call_op);

    let return_value_count = c.program.functions[&function]
        .return_value_count()
        .unwrap_or_default();
    Vec::from_fn(return_value_count, |index| mir::Value::Returned {
        callee: function,
        index,
    })
}

fn lower_intrinsic_call(
    function: ast::Function,
    values: Vec<Vec<mir::Value>>,
    lists: Vec<Vec<Id<mir::List>>>,
    refs: Vec<Vec<mir::Ref>>,
    basic_block: Id<mir::BasicBlock>,
    c: &mut Context,
) -> Vec<mir::Value> {
    let name = function.name().unwrap().span();
    match c.code_map.find_file(name.low()).source_slice(name) {
        "get" => load(one(refs).into_iter(), basic_block, c),
        "=" => {
            let ops = std::iter::zip(one(refs), one(values))
                .map(|(target, value)| c.program.ops.insert(mir::Op::Store { target, value }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "push" => {
            let ops = std::iter::zip(one(lists), one(values))
                .map(|(list, value)| c.program.ops.insert(mir::Op::Push { list, value }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "delete" => {
            let index = one(one(values));
            let lists = one(lists).into_iter();
            let ops = lists.map(|list| c.program.ops.insert(mir::Op::Delete { list, index }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "pop" => {
            let lists = one(lists).into_iter();
            let ops = lists.map(|list| c.program.ops.insert(mir::Op::DeleteLast(list)));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "delete-all" => {
            let lists = one(lists).into_iter();
            let ops = lists.map(|list| c.program.ops.insert(mir::Op::DeleteAll(list)));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "insert" => {
            let [values, index] = values.try_into().ok().unwrap();
            let index = one(index);
            let ops = std::iter::zip(one(lists), values)
                .map(|(list, value)| c.program.ops.insert(mir::Op::Insert { list, value, index }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "replace-last" => {
            let lists = one(lists).into_iter();
            let ops = std::iter::zip(lists.map(|list| mir::Ref::Last { list }), one(values))
                .map(|(target, value)| c.program.ops.insert(mir::Op::Store { target, value }));
            c.program.basic_blocks[basic_block].0.extend(ops);
            Vec::new()
        }
        "last" => {
            let lists = one(lists).into_iter();
            load(lists.map(|list| mir::Ref::Last { list }), basic_block, c)
        }
        "index" => {
            let list = one(one(lists));
            let value = one(one(values));
            let op = c.program.ops.insert(mir::Op::Index { list, value });
            [mir::Value::Op(op)].into()
        }
        "length" if let [lists] = &*lists => {
            let [list, ..] = **lists else {
                todo!("lower length([]ZST)");
            };
            let op = c.program.ops.insert(mir::Op::Length(list));
            [mir::Value::Op(op)].into()
        }
        "contains" if lists.len() == 1 => {
            let list = one(one(lists));
            let value = one(one(values));
            let op = c.program.ops.insert(mir::Op::Contains { list, value });
            [mir::Value::Op(op)].into()
        }
        "not" => {
            let value = one(one(values));
            [mir::Value::Op(c.program.ops.insert(mir::Op::Not(value)))].into()
        }
        _ => {
            let arguments = values.into_iter().flatten().collect();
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

fn one<T>(values: Vec<T>) -> T {
    <(_,)>::from(<[_; 1]>::try_from(values).unwrap_or_else(|_| unreachable!())).0
}
