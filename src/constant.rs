use crate::ast::{self, Node};
use crate::{Diagnostics, diagnostics::primary, mir, name, parser::K, ty};
use std::collections::HashMap;

pub struct S {
    pub global_variables: Vec<GlobalVariable>,
    pub global_lists: Vec<GlobalList>,
    pub list_constants: HashMap<ast::VariableDefinitionUnmanaged, Vec<map::Id<mir::List>>>,
    pub ref_constants: HashMap<ast::VariableDefinitionUnmanaged, Vec<mir::Ref>>,
}

pub fn s(
    ast: ast::Program,
    code_map: &codemap::CodeMap,
    resolved_variables: &name::S,
    typing: &ty::Ping,
    diagnostics: &mut Diagnostics,
) -> S {
    let mut e = Evaluator {
        code_map,
        resolved_variables,
        typing,
        diagnostics,
        global_lists: Vec::new(),
        list_constants: HashMap::new(),
        ref_constants: HashMap::new(),
    };

    let global_variables = ast
        .documents()
        .flat_map(|it| it.lets().chain(it.sprites().flat_map(ast::Sprite::lets)))
        .filter_map(|it| {
            let initializer = it.initializer().unwrap();
            let ty::Shape::Flat = typing.expression_types[&initializer.unmanaged()].shape else {
                return None;
            };
            Some(GlobalVariable {
                source: it.variable().unwrap().unmanaged(),
                initial_value: eval_value_expression(&mut e, initializer).ok()?,
            })
        })
        .collect();

    for it in ast.syntax().pre_order().filter_map(ast::Let::cast) {
        let variable = it.variable().unwrap().unmanaged();
        let initializer = it.initializer().unwrap();

        match typing.expression_types[&initializer.unmanaged()].shape {
            ty::Shape::Flat => {}
            ty::Shape::List => {
                if let Ok(list) = eval_list_expression(&mut e, initializer) {
                    assert!(e.list_constants.insert(variable, list).is_none());
                }
            }
            ty::Shape::Ref => {
                if let Ok(r#ref) = eval_ref_expression(&mut e, initializer) {
                    assert!(e.ref_constants.insert(variable, r#ref).is_none());
                }
            }
        }
    }

    S {
        global_variables,
        global_lists: e.global_lists,
        list_constants: e.list_constants,
        ref_constants: e.ref_constants,
    }
}

pub struct GlobalVariable {
    pub source: ast::VariableDefinitionUnmanaged,
    pub initial_value: Vec<mir::Constant>,
}

pub struct GlobalList {
    source: ast::ListConstructorUnmanaged,
    initial_items: Vec<mir::Constant>,
}

struct Evaluator<'a> {
    code_map: &'a codemap::CodeMap,
    resolved_variables: &'a name::S,
    typing: &'a ty::Ping<'a>,
    diagnostics: &'a mut Diagnostics,
    global_lists: Vec<GlobalList>,
    list_constants: HashMap<ast::VariableDefinitionUnmanaged, Vec<map::Id<mir::List>>>,
    ref_constants: HashMap<ast::VariableDefinitionUnmanaged, Vec<mir::Ref>>,
}

fn eval_value_expression(
    e: &mut Evaluator,
    expression: ast::Expression,
) -> Result<Vec<mir::Constant>, ()> {
    Ok(match expression {
        ast::Expression::Lvalue(_) | ast::Expression::ListConstructor(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => eval_value_expression(e, it.inner().unwrap())?,
        ast::Expression::FunctionCall(it) => eval_call(e, it)?,
        ast::Expression::TypeAscription(it) => eval_value_expression(e, it.inner().unwrap())?,
        ast::Expression::NamedArgument(it) => eval_value_expression(e, it.value().unwrap())?,
        ast::Expression::Literal(it) => [eval_literal(it, e.code_map)].into(),
        ast::Expression::Variable(_) => {
            e.diagnostics.error(
                "non-constant variable cannot be read at compile time",
                [primary(expression.syntax().span(), "")],
            );
            return Err(());
        }
        ast::Expression::Index(_) => {
            e.diagnostics.error(
                "indexing is not yet supported at compile time",
                [primary(expression.syntax().span(), "")],
            );
            return Err(());
        }
        ast::Expression::FieldAccess(_) => {
            e.diagnostics.error(
                "field access is not yet supported at compile time",
                [primary(expression.syntax().span(), "")],
            );
            return Err(());
        }
    })
}

fn eval_list_expression(
    e: &mut Evaluator,
    expression: ast::Expression,
) -> Result<Vec<map::Id<mir::List>>, ()> {
    Ok(match expression {
        ast::Expression::FunctionCall(_)
        | ast::Expression::Index(_)
        | ast::Expression::Literal(_)
        | ast::Expression::Lvalue(_)
        | ast::Expression::FieldAccess(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => eval_list_expression(e, it.inner().unwrap())?,
        ast::Expression::TypeAscription(it) => eval_list_expression(e, it.inner().unwrap())?,
        ast::Expression::NamedArgument(it) => eval_list_expression(e, it.value().unwrap())?,
        ast::Expression::Variable(it) => {
            e.list_constants[e.resolved_variables.get(&it.unmanaged()).ok_or(())?].clone()
        }
        ast::Expression::ListConstructor(it) => {
            let mut res = Ok(Vec::new());
            for item in it.iter() {
                if let Ok(constants) = eval_value_expression(e, item)
                    && let Ok(res) = &mut res
                {
                    res.extend(constants);
                } else {
                    res = Err(());
                }
            }
            e.global_lists.push(GlobalList {
                source: it.unmanaged(),
                initial_items: res?,
            });

            todo!()
        }
    })
}

fn eval_ref_expression(
    e: &mut Evaluator,
    expression: ast::Expression,
) -> Result<Vec<mir::Ref>, ()> {
    Ok(match expression {
        ast::Expression::FunctionCall(_)
        | ast::Expression::Index(_)
        | ast::Expression::Literal(_)
        | ast::Expression::ListConstructor(_)
        | ast::Expression::FieldAccess(_) => unreachable!(),

        ast::Expression::Parenthesized(it) => eval_ref_expression(e, it.inner().unwrap())?,
        ast::Expression::TypeAscription(it) => eval_ref_expression(e, it.inner().unwrap())?,
        ast::Expression::NamedArgument(it) => eval_ref_expression(e, it.value().unwrap())?,
        ast::Expression::Variable(it) => {
            e.ref_constants[e.resolved_variables.get(&it.unmanaged()).ok_or(())?].clone()
        }
        ast::Expression::Lvalue(_) => todo!(),
    })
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

fn eval_call(e: &mut Evaluator, call: ast::FunctionCall) -> Result<Vec<mir::Constant>, ()> {
    let function_like = e.typing.resolved_calls[&call.unmanaged()];
    if ast::Struct::cast(function_like.syntax()).is_none() {
        e.diagnostics.error(
            "non-constructor function cannot be called at compile time",
            [primary(call.syntax().span(), "")],
        );
        return Err(());
    }

    let mut res = Ok(Vec::new());
    for it in call.arguments() {
        if let Ok(constants) = eval_value_expression(e, it)
            && let Ok(res) = &mut res
        {
            res.extend(constants);
        } else {
            res = Err(());
        }
    }
    res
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
