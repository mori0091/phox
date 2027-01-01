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
        .map(|member| (member.name.to_string(), member.ty.clone())).collect())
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

fn with_specialization_cache<T>(
    phox: &mut PhoxEngine,
    apply: impl FnOnce(&mut PhoxEngine, &mut SpecializationCache) -> Result<T, Error>,
) -> Result<T, Error> {
    #[cfg(any(test, feature = "performance-tools"))]
    let mode = crate::typesys::specialization_cache::cache_mode();
    #[cfg(not(any(test, feature = "performance-tools")))]
    let use_engine = true;
    #[cfg(any(test, feature = "performance-tools"))]
    let use_engine = mode == crate::typesys::CacheMode::Engine;
    let retain = use_engine && phox.specialization_cache.is_some();
    let mut cache = if use_engine {
        phox.specialization_cache.take().unwrap_or_else(SpecializationCache::new)
    } else {
        #[cfg(any(test, feature = "performance-tools"))]
        if mode == crate::typesys::CacheMode::Off { SpecializationCache::disabled() }
        else { SpecializationCache::new() }
        #[cfg(not(any(test, feature = "performance-tools")))]
        unreachable!()
    };
    // No declarations are registered during application.
    let result = apply(phox, &mut cache);
    if use_engine {
        // A declaration-bearing submission has no retained cache.
        if retain {
            phox.specialization_cache = Some(cache);
        }
    }
    result
}

pub(crate) fn apply_items_cached(phox: &mut PhoxEngine, module: &RefModule, items: &mut [Item]) -> Result<(), Error> {
    with_specialization_cache(phox, |phox, cache|
        items.iter_mut().try_for_each(|item| apply_item_cached(phox, module, cache, item)))
}

fn apply_item_cached(
    phox: &mut PhoxEngine,
    module: &RefModule,
    cache: &mut SpecializationCache,
    item: &mut Item,
) -> Result<(), Error> {
    match &mut item.body {
        ItemBody::Decl(_) => Ok(()), // no need to apply trait impls
        ItemBody::Stmt(stmt) => apply_stmt_cached(phox, module, cache, stmt),
        ItemBody::Expr(expr) => apply_expr_cached(phox, module, cache, expr),
    }
}

fn apply_stmt_cached(
    phox: &mut PhoxEngine,
    module: &RefModule,
    cache: &mut SpecializationCache,
    stmt: &mut Stmt,
) -> Result<(), Error> {
    match stmt {
        Stmt::Let(_pat, expr)    => apply_expr_cached(phox, module, cache, expr),
        Stmt::LetRec(_pat, expr) => apply_expr_cached(phox, module, cache, expr),
    }
}

fn apply_expr_cached(
    phox: &mut PhoxEngine,
    module: &RefModule,
    cache: &mut SpecializationCache,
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
        ExprBody::ProcCall(callee, args) => {
            apply_expr_cached(phox, module, cache, callee)?;
            for arg in args {
                apply_expr_cached(phox, module, cache, arg)?;
            }
        }
        ExprBody::App(f, a) => {
            apply_expr_cached(phox, module, cache, f)?;
            apply_expr_cached(phox, module, cache, a)?;
        }
        ExprBody::Abs(_, body) | ExprBody::Proc(_, body) => {
            apply_expr_cached(phox, module, cache, body)?;
        }
        ExprBody::If(cond, then_, else_) => {
            apply_expr_cached(phox, module, cache, cond)?;
            apply_expr_cached(phox, module, cache, then_)?;
            apply_expr_cached(phox, module, cache, else_)?;
        }
        ExprBody::Match(scrutinee, arms) => {
            apply_expr_cached(phox, module, cache, scrutinee)?;
            for arm in arms {
                apply_expr_cached(phox, module, cache, &mut arm.expr)?;
            }
        }
        ExprBody::Builtin(_) => {
        }
        ExprBody::Con(_, es) => {
            for e in es.iter_mut() {
                apply_expr_cached(phox, module, cache, e)?;
            }
        }
        ExprBody::Array(es) => {
            for e in es.iter_mut() {
                apply_expr_cached(phox, module, cache, e)?;
            }
        }
        ExprBody::Tuple(es) => {
            for e in es.iter_mut() {
                apply_expr_cached(phox, module, cache, e)?;
            }
        }
        ExprBody::Record(fields) => {
            for field in fields {
                apply_expr_cached(phox, module, cache, &mut field.value)?;
            }
        }
        ExprBody::IndexAccess(e, i) => {
            apply_expr_cached(phox, module, cache, e)?;
            apply_expr_cached(phox, module, cache, i)?;
        }
        ExprBody::TupleAccess(e, _) | ExprBody::FieldAccess(e, _) => {
            apply_expr_cached(phox, module, cache, e)?;
        }
        ExprBody::Block(items) => {
            for item in items.iter_mut() {
                apply_item_cached(phox, module, cache, item)?;
            }
        }
        ExprBody::Var(NameOccurrence { value: Symbol::WithCandidates { .. }, .. }) => {
            return apply_overloaded_expr(phox, module, cache, expr);
        }
        ExprBody::Var(_) => {}
        ExprBody::RawTraitRecord(_) => {
            unreachable!()
        }
        ExprBody::TraitRecord(_) => {
            return apply_overloaded_expr(phox, module, cache, expr);
        }
        ExprBody::Lit(_) => {}
    }
    // eprintln!("apply_expr_cached (done)");

    Ok(())
}

#[inline(never)]
fn apply_overloaded_expr(
    phox: &mut PhoxEngine,
    module: &RefModule,
    cache: &mut SpecializationCache,
    expr: &mut Expr,
) -> Result<(), Error> {
    let ty = expr.ty.as_ref().expect("typed overload reference").repr(&mut phox.ctx);
    let (key, prepared, record) = match &expr.overload {
        Some(OverloadState::Pending(_)) => panic!("pending overload after type checking"),
        Some(OverloadState::MethodHead(_)) | None
            if matches!(expr.body, ExprBody::Var(NameOccurrence { value: Symbol::WithCandidates { .. }, .. })) => {
            let ExprBody::Var(NameOccurrence { value: Symbol::WithCandidates { declarations, .. }, .. }) = &expr.body else { unreachable!() };
            let head = match &expr.overload {
                Some(OverloadState::MethodHead(head)) => Some(head.repr(&mut phox.ctx)),
                _ => None,
            };
            let (id, prepared) = phox.prepare_reference(declarations, head.as_ref(), &ty)
                .map_err(application_error)?;
            let ty = ty.repr(&mut phox.ctx);
            let key = match head {
                Some(head) => CacheKey::Method(id, head.repr(&mut phox.ctx), ty),
                None => CacheKey::Starlet(id, ty),
            };
            (key, prepared, false)
        }
        Some(OverloadState::TraitRecord) => {
            let ExprBody::TraitRecord(head) = &expr.body else {
                panic!("trait record selection on a non-record expression");
            };
            let head = head.head.repr(&mut phox.ctx);
            let prepared = phox.prepare_record(&head, &ty).map_err(application_error)?;
            (CacheKey::Record(head.repr(&mut phox.ctx), ty.repr(&mut phox.ctx)), prepared, true)
        }
        Some(OverloadState::MethodHead(_)) => panic!("method head on non-reference expression"),
        None => unreachable!("overload application requires an overload"),
    };
    if let Some(cached) = cache.get(&key) {
        prepared.validate(phox).map_err(application_error)?;
        expr.purity = Purity::after_replacement(expr.purity, cached.purity);
        expr.body = cached.body;
        expr.overload = None;
        return Ok(());
    }
    let closed = cache.can_store(&key) && prepared.closed(&mut phox.ctx);
    let mut body = prepared.specialize(phox).map_err(application_error)?;
    if record { body.ty = Some(ty); }
    apply_expr_cached(phox, module, cache, &mut body)?;
    if record {
        let ExprBody::Record(fields) = &body.body else { unreachable!() };
        body.purity = fields.iter().fold(Some(Purity::Pure), |purity, field| {
            Purity::combine(purity, field.value.purity)
        });
    }
    let payload = crate::typesys::specialization_cache::CachedSpecialization {
        body: body.repr(&mut phox.ctx).body,
        purity: body.purity,
    };
    cache.insert(key, &payload, &mut phox.ctx, closed);
    expr.body = payload.body;
    expr.overload = None;
    expr.purity = Purity::after_replacement(expr.purity, payload.purity);
    Ok(())
}

fn application_error(error: crate::api::CandidateApplicationError) -> Error {
    match error {
        crate::api::CandidateApplicationError::Type(error) => error,
        other => Error::Message(format!("resolved application: {other:?}")),
    }
}
