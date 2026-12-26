use crate::api::PhoxEngine;
use crate::syntax::ast::*;
use crate::typesys::*;
use crate::module::*;

/// Match impls in isolated contexts. Requirements are solved only after
/// selecting an impl, as in the existing application path.
pub(crate) fn matching_impls(
    phox: &mut PhoxEngine,
    candidates: impl IntoIterator<Item = ImplTemplate>,
    matches: impl Fn(&mut UnifiedContext, &TypedImpl) -> bool,
) -> Vec<ImplTemplate> {
    candidates.into_iter().filter(|template| {
        let mut trial = phox.ctx.clone();
        let scheme = template.fresh_copy(&mut trial);
        let (_, implementation) = scheme.instantiate(&mut trial);
        matches(&mut trial, &implementation)
    }).collect()
}

pub(crate) fn impl_record_type(implementation: &TypedImpl) -> Type {
    Type::Record(implementation.members.iter()
        .map(|(name, _, ty)| (name.to_string(), ty.clone())).collect())
}

/// Instantiate the chosen impl once and solve its requirements together
/// with the equalities supplied by the application site.
pub(crate) fn specialize_impl(
    phox: &mut PhoxEngine,
    template: &ImplTemplate,
    equalities: impl FnOnce(&TypedImpl) -> Vec<Constraint>,
) -> Result<TypedImpl, Error> {
    let scheme = template.fresh_copy(&mut phox.ctx);
    let (constraints, implementation) = scheme.instantiate(&mut phox.ctx);
    let mut constraints = constraints.into_vec();
    constraints.extend(equalities(&implementation));
    solve(phox, constraints)?;
    Ok(implementation)
}

pub fn apply_trait_impls_item(
    phox: &mut PhoxEngine,
    module: &RefModule,
    item: &mut Item,
) -> Result<(), Error> {
    match &mut item.body {
        ItemBody::Decl(_) => Ok(()), // no need to apply trait impls
        ItemBody::Stmt(stmt) => apply_trait_impls_stmt(phox, module, stmt),
        ItemBody::Expr(expr) => apply_trait_impls_expr(phox, module, expr),
    }
}

pub fn apply_trait_impls_stmt(
    phox: &mut PhoxEngine,
    module: &RefModule,
    stmt: &mut Stmt,
) -> Result<(), Error> {
    match stmt {
        Stmt::Let(_pat, expr)    => apply_trait_impls_expr(phox, module, expr),
        Stmt::LetRec(_pat, expr) => apply_trait_impls_expr(phox, module, expr),
    }
}

pub fn apply_trait_impls_expr(
    phox: &mut PhoxEngine,
    module: &RefModule,
    expr: &mut Expr,
) -> Result<(), Error> {
    let ty = {
        let t = expr.ty.as_ref().ok_or_else(|| Error::MissingType(Symbol::Local(expr.to_string())))?;
        &t.repr(&mut phox.ctx)
    };
    expr.ty = Some(ty.clone());
    // {
    //     eprintln!("[apply] {}: {}", expr, ty.repr(&mut phox.ctx));
    // }

    // 再帰的に子ノードを処理
    match &mut expr.body {
        ExprBody::App(f, a) => {
            apply_trait_impls_expr(phox, module, f)?;
            apply_trait_impls_expr(phox, module, a)?;
        }
        ExprBody::Abs(_, body) => {
            apply_trait_impls_expr(phox, module, body)?;
        }
        ExprBody::If(cond, then_, else_) => {
            apply_trait_impls_expr(phox, module, cond)?;
            apply_trait_impls_expr(phox, module, then_)?;
            apply_trait_impls_expr(phox, module, else_)?;
        }
        ExprBody::Match(scrutinee, arms) => {
            apply_trait_impls_expr(phox, module, scrutinee)?;
            for (_, arm_expr) in arms.iter_mut() {
                apply_trait_impls_expr(phox, module, arm_expr)?;
            }
        }
        ExprBody::Builtin(_) => {
        }
        ExprBody::Con(_, es) => {
            for e in es.iter_mut() {
                apply_trait_impls_expr(phox, module, e)?;
            }
        }
        ExprBody::Array(es) => {
            for e in es.iter_mut() {
                apply_trait_impls_expr(phox, module, e)?;
            }
        }
        ExprBody::Tuple(es) => {
            for e in es.iter_mut() {
                apply_trait_impls_expr(phox, module, e)?;
            }
        }
        ExprBody::Record(fields) => {
            for (_, e) in fields.iter_mut() {
                apply_trait_impls_expr(phox, module, e)?;
            }
        }
        ExprBody::IndexAccess(e, i) => {
            apply_trait_impls_expr(phox, module, e)?;
            apply_trait_impls_expr(phox, module, i)?;
        }
        ExprBody::TupleAccess(e, _) | ExprBody::FieldAccess(e, _) => {
            apply_trait_impls_expr(phox, module, e)?;
        }
        ExprBody::Block(items) => {
            for item in items.iter_mut() {
                apply_trait_impls_item(phox, module, item)?;
            }
        }
        ExprBody::Var(Symbol::WithCandidates { .. }) => {
            return apply_indexed_or_marked_expr(phox, module, expr);
        }
        ExprBody::Var(_) => {}
        ExprBody::RawTraitRecord(_) => {
            unreachable!()
        }
        ExprBody::TraitRecord(_) => {
            return apply_indexed_or_marked_expr(phox, module, expr);
        }
        ExprBody::Lit(_) => {}
    }
    // eprintln!("apply_trait_impls_expr (done)");

    Ok(())
}

#[inline(never)]
fn apply_indexed_or_marked_expr(
    phox: &mut PhoxEngine,
    module: &RefModule,
    expr: &mut Expr,
) -> Result<(), Error> {
    match &expr.overload {
        Some(OverloadState::Pending(_)) => panic!("pending overload after type checking"),
        Some(OverloadState::MethodHead(_)) | None
            if matches!(expr.body, ExprBody::Var(Symbol::WithCandidates { .. })) => {
            let ExprBody::Var(Symbol::WithCandidates { declarations, .. }) = &expr.body else { unreachable!() };
            let head = match &expr.overload {
                Some(OverloadState::MethodHead(head)) => Some(head.repr(&mut phox.ctx)),
                _ => None,
            };
            let ty = expr.ty.as_ref().expect("typed indexed reference").repr(&mut phox.ctx);
            let mut body = phox.apply_indexed_reference(declarations, head.as_ref(), &ty)
                .map_err(|error| match error {
                    crate::api::CandidateApplicationError::Type(error) => error,
                    other => Error::Message(format!("indexed reference application: {other:?}")),
                })?;
            apply_trait_impls_expr(phox, module, &mut body)?;
            expr.body = body.body;
            expr.overload = None;
            return Ok(());
        }
        Some(OverloadState::TraitRecord) => {
            let ExprBody::TraitRecord(head) = &expr.body else {
                panic!("trait record selection on a non-record expression");
            };
            let ty = expr.ty.as_ref().expect("typed trait record").repr(&mut phox.ctx);
            expr.body = phox.apply_trait_record(head, &ty).map_err(|error| match error {
                crate::api::CandidateApplicationError::Type(error) => error,
                other => Error::Message(format!("trait record application: {other:?}")),
            })?;
            expr.overload = None;
            apply_trait_impls_expr(phox, module, expr)?;
            return Ok(());
        }
        Some(OverloadState::MethodHead(_)) => panic!("method head on non-reference expression"),
        None => {}
    }
    unreachable!("indexed dispatch requires an overload");
}
