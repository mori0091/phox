//! Specialized expressions owned by one engine, cleared when declarations change.
use std::collections::{HashMap, HashSet};
use crate::module::Symbol;
use crate::syntax::ast::{Expr, ExprBody, ItemBody, Pat, Stmt, TypeAnnotationBody, Purity};
use crate::typesys::{FreeVars, TraitHead, Type, UnifiedContext};

#[cfg(any(test, feature = "performance-tools"))]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum CacheKind { Starlet, Method, Record }

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) enum CacheKey {
    Starlet(crate::module::DeclarationId, Type),
    Method(crate::module::DeclarationId, TraitHead, Type),
    Record(TraitHead, Type),
}

impl CacheKey {
    #[cfg(any(test, feature = "performance-tools"))]
    fn kind(&self) -> CacheKind {
        match self {
            Self::Starlet(..) => CacheKind::Starlet,
            Self::Method(..) => CacheKind::Method,
            Self::Record(..) => CacheKind::Record,
        }
    }

    fn ground(&self) -> bool {
        match self {
            Self::Starlet(_, ty) => !ty.contains_type_var(),
            Self::Method(_, head, ty) | Self::Record(head, ty) =>
                !ty.contains_type_var() && head.params.iter().all(|t| !t.contains_type_var()),
        }
    }
}

#[cfg(any(test, feature = "performance-tools"))]
#[derive(Clone, Debug, Default)]
pub struct CacheCounters {
    pub searches: u64,
    pub hits: u64,
    pub misses: u64,
    pub open_key: u64,
    pub open_template: u64,
    pub open_result: u64,
    pub lexical: u64,
    pub peak: usize,
}

#[cfg(any(test, feature = "performance-tools"))]
#[derive(Clone, Debug, Default)]
pub struct SpecializationStats {
    pub starlet: CacheCounters,
    pub method: CacheCounters,
    pub record: CacheCounters,
}

#[cfg(any(test, feature = "performance-tools"))]
impl SpecializationStats {
    fn counters(&mut self, kind: CacheKind) -> &mut CacheCounters {
        match kind {
            CacheKind::Starlet => &mut self.starlet,
            CacheKind::Method => &mut self.method,
            CacheKind::Record => &mut self.record,
        }
    }


}

#[cfg(any(test, feature = "performance-tools"))]
thread_local! {
    static MEASUREMENT: std::cell::RefCell<Option<(CacheMode, bool, SpecializationStats)>> =
        const { std::cell::RefCell::new(None) };
}

/// Development-only cache modes for independent timing and statistics runs.
#[cfg(any(test, feature = "performance-tools"))]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CacheMode { Off, Items, Engine }

#[cfg(any(test, feature = "performance-tools"))]
pub fn measure_specializations<R>(
    enabled: bool, collect: bool, run: impl FnOnce() -> R,
) -> (R, SpecializationStats) {
    measure_specializations_mode(if enabled { CacheMode::Engine } else { CacheMode::Off }, collect, run)
}

#[cfg(any(test, feature = "performance-tools"))]
pub fn measure_specializations_mode<R>(
    mode: CacheMode, collect: bool, run: impl FnOnce() -> R,
) -> (R, SpecializationStats) {
    struct Restore(Option<(CacheMode, bool, SpecializationStats)>);
    impl Drop for Restore {
        fn drop(&mut self) { MEASUREMENT.with(|m| { m.replace(self.0.take()); }); }
    }
    let guard = Restore(MEASUREMENT.with(|m| m.replace(Some((mode, collect, Default::default())))));
    let result = run();
    let stats = MEASUREMENT.with(|m| m.borrow_mut().as_mut().unwrap().2.clone());
    drop(guard);
    (result, stats)
}

#[derive(Clone)]
pub(crate) struct CachedSpecialization {
    pub(crate) body: ExprBody,
    pub(crate) purity: Option<Purity>,
}

#[derive(Clone, Default)]
pub(crate) struct SpecializationCache {
    entries: HashMap<CacheKey, CachedSpecialization>,
    disabled: bool,
}

impl SpecializationCache {
    pub(crate) fn new() -> Self { Self::default() }

    pub(crate) fn clear(&mut self) { self.entries.clear(); }

    #[cfg(any(test, feature = "performance-tools"))]
    pub(crate) fn disabled() -> Self { Self { disabled: true, ..Self::default() } }

    #[cfg(any(test, feature = "performance-tools"))]
    pub(crate) fn len(&self) -> usize { self.entries.len() }

    pub(crate) fn can_store(&self, key: &CacheKey) -> bool { !self.disabled && key.ground() }

    pub(crate) fn get(&mut self, key: &CacheKey) -> Option<CachedSpecialization> {
        if self.disabled { return None; }
        if !key.ground() {
            self.count(key, |s| s.open_key += 1);
            return None;
        }
        let result = self.entries.get(key).cloned();
        self.count(key, |s| {
            s.searches += 1;
            if result.is_some() { s.hits += 1; } else { s.misses += 1; }
        });
        result
    }

    fn count(&mut self, _key: &CacheKey, _update: impl FnOnce(&mut CounterShim)) {
        #[cfg(any(test, feature = "performance-tools"))]
        MEASUREMENT.with(|m| {
            if let Some((_, true, stats)) = m.borrow_mut().as_mut() {
                _update(stats.counters(_key.kind()));
            }
        });
    }

    pub(crate) fn insert(
        &mut self, key: CacheKey, payload: &CachedSpecialization,
        ctx: &mut UnifiedContext, template_closed: bool,
    ) {
        if self.disabled || !key.ground() { return; }
        if !template_closed {
            self.count(&key, |s| s.open_template += 1);
            return;
        }
        let mut vars = indexmap::IndexSet::new();
        payload.body.free_vars(ctx, &mut vars);
        if !vars.is_empty() {
            self.count(&key, |s| s.open_result += 1);
            return;
        }
        let mut open_metadata = false;
        if !closed_body(&payload.body, &HashSet::new(), &mut open_metadata) {
            if open_metadata { self.count(&key, |s| s.open_result += 1); }
            else { self.count(&key, |s| s.lexical += 1); }
            return;
        }
        self.entries.insert(key.clone(), payload.clone());
        #[cfg(any(test, feature = "performance-tools"))]
        if MEASUREMENT.with(|m| m.borrow().as_ref().is_some_and(|(_, collect, _)| *collect)) {
            let peak = self.entries.keys().filter(|entry| entry.kind() == key.kind()).count();
            self.count(&key, |s| s.peak = s.peak.max(peak));
        }
    }
}

// The counter type is only used in callbacks compiled out of normal builds.
#[cfg(any(test, feature = "performance-tools"))]
type CounterShim = CacheCounters;
#[cfg(not(any(test, feature = "performance-tools")))]
#[derive(Default)]
#[allow(dead_code)]
struct CounterShim {
    searches: u64, hits: u64, misses: u64, open_key: u64, open_template: u64,
    open_result: u64, lexical: u64, peak: usize,
}

#[cfg(any(test, feature = "performance-tools"))]
pub(crate) fn cache_mode() -> CacheMode {
    MEASUREMENT.with(|m| m.borrow().as_ref().map(|(mode, _, _)| *mode).unwrap_or(CacheMode::Engine))
}

// A cached expression can be inserted under any caller's lexical scope.
// Only references bound within the expression or canonical globals are safe.
fn closed_expr(expr: &Expr, bound: &HashSet<Symbol>, open_metadata: &mut bool) -> bool {
    // FreeVars follows inferred types, while Expr::repr preserves annotations.
    // Never retain an annotation with unnormalized type variables.
    if match expr.ty_annotated.as_ref().map(|annotation| &annotation.body) {
        Some(TypeAnnotationBody::Named(ty)) => ty.contains_type_var(),
        Some(TypeAnnotationBody::Raw(_)) => true,
        None => false,
    } {
        *open_metadata = true;
        return false;
    }
    closed_body(&expr.body, bound, open_metadata)
}

fn closed_body(body: &ExprBody, bound: &HashSet<Symbol>, open_metadata: &mut bool) -> bool {
    fn bind(pat: &Pat, bound: &mut HashSet<Symbol>) {
        pat.visit_bindings(&mut |s| { bound.insert(s.clone()); });
    }
    match body {
        ExprBody::Var(s) => match &s.value {
            Symbol::Unique(_) => true,
            Symbol::Local(_) => bound.contains(&s.value),
            _ => false,
        },
        ExprBody::Abs(p, body) => {
            let mut inner = bound.clone();
            bind(p, &mut inner);
            closed_expr(body, &inner, open_metadata)
        }
        ExprBody::Proc(params, body) => {
            let mut inner = bound.clone();
            for param in params {
                bind(param, &mut inner);
            }
            closed_expr(body, &inner, open_metadata)
        }
        ExprBody::ProcCall(callee, args) => closed_expr(callee, bound, open_metadata)
            && args.iter().all(|arg| closed_expr(arg, bound, open_metadata)),
        ExprBody::Block(items) => {
            let mut inner = bound.clone();
            for item in items {
                // Resolved-overload constraints retain candidate templates,
                // which can still contain inference-local variable IDs.
                if item.constraints.iter().any(|c| matches!(c,
                    crate::typesys::Constraint::Ty(crate::typesys::TypeConstraint::ResolvedOverloaded(..))
                )) {
                    *open_metadata = true;
                    return false;
                }
                match &item.body {
                    ItemBody::Stmt(Stmt::Let(p, e)) => {
                        if !closed_expr(e, &inner, open_metadata) { return false; }
                        bind(p, &mut inner);
                    }
                    ItemBody::Stmt(Stmt::LetRec(p, e)) => {
                        bind(p, &mut inner);
                        if !closed_expr(e, &inner, open_metadata) { return false; }
                    }
                    ItemBody::Expr(e) if closed_expr(e, &inner, open_metadata) => {}
                    _ => return false,
                }
            }
            true
        }
        ExprBody::Match(e, arms) => closed_expr(e, bound, open_metadata) && arms.iter().all(|arm| {
            let mut inner = bound.clone();
            bind(&arm.pat, &mut inner);
            closed_expr(&arm.expr, &inner, open_metadata)
        }),
        ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) =>
            closed_expr(a, bound, open_metadata) && closed_expr(b, bound, open_metadata),
        ExprBody::If(a, b, c) => closed_expr(a, bound, open_metadata) && closed_expr(b, bound, open_metadata) && closed_expr(c, bound, open_metadata),
        ExprBody::Con(s, es) => matches!(s.value, Symbol::Unique(_)) && es.iter().all(|e| closed_expr(e, bound, open_metadata)),
        ExprBody::Array(es) | ExprBody::Tuple(es) => es.iter().all(|e| closed_expr(e, bound, open_metadata)),
        ExprBody::Record(fields) => fields.iter().all(|field| closed_expr(&field.value, bound, open_metadata)),
        ExprBody::TupleAccess(e, _) | ExprBody::FieldAccess(e, _) => closed_expr(e, bound, open_metadata),
        ExprBody::Lit(_) | ExprBody::Builtin(_) => true,
        ExprBody::RawTraitRecord(_) | ExprBody::TraitRecord(_) => false,
    }
}

#[cfg(all(test, feature = "test-fixtures"))]
mod tests {
    use super::*;
    use crate::syntax::ast::NameOccurrence;
    use crate::api::PhoxEngine;
    use crate::syntax::ast::PatBody;
    #[test]
    fn procedure_cache_closure_checks_parameters_and_call_arguments() {
        let parameter = Symbol::local("parameter");
        let captured = Symbol::local("captured");
        let procedure = |symbol| Expr::proc(
            vec![Pat::pat(PatBody::Var(NameOccurrence::new(parameter.clone())))],
            Expr::expr(ExprBody::Var(NameOccurrence::new(symbol))),
        );
        let closed = procedure(parameter.clone());
        let open = procedure(captured.clone());
        let call = Expr::proc_call(
            closed.clone(),
            vec![Expr::expr(ExprBody::Var(NameOccurrence::new(captured)))],
        );

        assert!(closed_expr(&closed, &HashSet::new(), &mut false));
        assert!(!closed_expr(&open, &HashSet::new(), &mut false));
        assert!(!closed_expr(&call, &HashSet::new(), &mut false));
    }


    #[test]
    fn cache_retains_definition_purity() {
        let mut cache = SpecializationCache::new();
        let mut ctx = UnifiedContext::new();
        let key = CacheKey::Starlet(crate::module::DeclarationId {
            module: crate::module::Path::absolute(vec!["m"]),
            occurrence: 0,
        }, Type::int());
        let payload = CachedSpecialization {
            body: Expr::int(1).body,
            purity: Some(Purity::Pure),
        };
        cache.insert(key.clone(), &payload, &mut ctx, true);
        assert_eq!(cache.get(&key).unwrap().purity, Some(Purity::Pure));
    }

    #[test]
    fn cache_rejects_open_keys_templates_and_payload_metadata() {
        use crate::syntax::ast::TypeAnnotation;

        let mut cache = SpecializationCache::new();
        let mut ctx = UnifiedContext::new();
        let id = crate::module::DeclarationId {
            module: crate::module::Path::absolute(vec!["m"]),
            occurrence: 0,
        };
        let ground = CacheKey::Starlet(id.clone(), Type::int());
        let open_ty = Type::Var(ctx.ty.fresh_var_id());
        let open = CacheKey::Starlet(id, open_ty.clone());
        let mut payload = CachedSpecialization {
            body: Expr::int(1).body,
            purity: Some(Purity::Pure),
        };
        cache.insert(open, &payload, &mut ctx, true);
        cache.insert(ground.clone(), &payload, &mut ctx, false);
        assert_eq!(cache.len(), 0);

        let mut child = Expr::int(1);
        child.ty = Some(open_ty.clone());
        payload.body = ExprBody::Tuple(vec![child.clone()]);
        cache.insert(ground.clone(), &payload, &mut ctx, true);
        assert_eq!(cache.len(), 0);

        child.ty = Some(Type::int());
        child.ty_annotated = Some(TypeAnnotation::new(TypeAnnotationBody::Named(open_ty)));
        payload.body = ExprBody::Tuple(vec![child.clone()]);
        cache.insert(ground.clone(), &payload, &mut ctx, true);
        assert_eq!(cache.len(), 0);

        child.ty_annotated = Some(TypeAnnotation::new(TypeAnnotationBody::Named(Type::int())));
        payload.body = ExprBody::Tuple(vec![child]);
        cache.insert(ground.clone(), &payload, &mut ctx, true);
        assert_eq!(cache.get(&ground).unwrap().body, payload.body);
    }

    #[test]
    fn record_replacement_preserves_purity_without_caching_the_use_site() {
        use crate::api::DEFAULT_USER_ROOT_MODULE_NAME;
        use crate::syntax::ast::{Decl, Item, OverloadState, TypedImpl, TypedImplMember};
        use crate::typesys::{apply_items_cached, register_decl, Scheme};

        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r"
            trait PurityReview a { purity_member: a; };
            impl PurityReview Bool { purity_member = true; };
        ").unwrap();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let head = TraitHead {
            name: Symbol::Unique(root.borrow().path().concat_str(&["PurityReview"])),
            params: vec![Type::int()],
        };

        // An implementation registered through the low-level API may carry an
        // unanalysed field. It contributes no purity information at the use site.
        let mut field = Expr::int(5);
        field.ty = Some(Type::int());
        let implementation = TypedImpl {
            head: crate::syntax::ast::ResolvedTraitHead::new(head.clone()),
            members: vec![TypedImplMember::new(Symbol::local("purity_member"), field, Type::int())],
        };
        register_decl(&mut engine, &root, &mut Decl::SchImpl(Scheme::mono(implementation))).unwrap();

        let (_, stats) = measure_specializations(true, true, || {
            for first in [Purity::Impure, Purity::Pure] {
                engine.clear_specialization_cache();
                for use_site in [first, Purity::Pure] {
                    let mut expression = Expr::expr(ExprBody::TraitRecord(crate::syntax::ast::ResolvedTraitHead::new(head.clone())));
                    // This call-site annotation is not applied to a later caller.
                    let annotation = crate::syntax::ast::TypeAnnotation::new(
                        TypeAnnotationBody::Named(Type::Var(engine.ctx.ty.fresh_var_id())),
                    );
                    expression.ty_annotated = Some(annotation.clone());
                    expression.ty = Some(Type::Record(vec![("purity_member".into(), Type::int())]));
                    expression.overload = Some(OverloadState::TraitRecord);
                    expression.purity = Some(use_site);
                    let mut items = [Item::expr(expression)];
                    apply_items_cached(&mut engine, &root, &mut items).unwrap();
                    let ItemBody::Expr(expr) = &items[0].body else { panic!("expected expression") };
                    let ExprBody::Record(fields) = &expr.body else { panic!("expected record") };
                    assert_eq!(expr.purity, Some(use_site));
                    assert_eq!(expr.ty_annotated.as_ref(), Some(&annotation));
                    assert_eq!(fields[0].value.purity, None);
                }
            }
            for _ in 0..2 {
                let mut items = crate::api::parse_test::parse_in(&mut engine, "@{PurityReview Bool}").unwrap();
                engine.run_items(&root, &mut items).unwrap();
                let ItemBody::Expr(expr) = &items[0].body else { panic!("expected expression") };
                let ExprBody::Record(fields) = &expr.body else { panic!("expected record") };
                assert_eq!(expr.purity, Some(Purity::Pure));
                assert_eq!(fields[0].value.purity, Some(Purity::Pure));
            }
        });
        assert_eq!(stats.record.misses, 3);
        assert_eq!(stats.record.hits, 3);
    }

    #[test]
    fn cache_hits_preserve_selected_types_and_owners() {
        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r#"
            trait CachePair a b { cache_first : a -> Int; cache_second : b -> Int; };
            impl CachePair Int Bool { cache_first = \x. 11; cache_second = \x. 12; };
            impl CachePair Bool Int { cache_first = \x. 21; cache_second = \x. 22; };
            *let cache_id = \x. x;
            *let cache_outer = \x. cache_id x;
            0
        "#).unwrap();
        let source = r#"
            (cache_outer 1, cache_outer 2, cache_outer true, cache_outer false,
             cache_first 1, cache_first 2, cache_first true, cache_first false,
             (@{CachePair Int Bool}).cache_second true,
             (@{CachePair Int Bool}).cache_second false,
             (@{CachePair Bool Int}).cache_second 0,
             (@{CachePair Bool Int}).cache_second 1)
        "#;
        let (on, stats) = measure_specializations(true, true, || engine.run(source));
        let (off, off_stats) = measure_specializations(false, true, || engine.run(source));
        let (on_value, on_type) = on.unwrap();
        let (off_value, off_type) = off.unwrap();
        assert_eq!(on_value.to_string(), "(1, 2, true, false, 11, 11, 21, 21, 12, 12, 22, 22)");
        assert_eq!(on_value.to_string(), off_value.to_string());
        assert_eq!(on_type.to_string(), off_type.to_string());
        assert!(stats.starlet.hits > 0, "{stats:?}");
        assert!(stats.method.hits > 0, "{stats:?}");
        assert!(stats.record.hits > 0, "{stats:?}");
        assert_eq!(off_stats.starlet.hits + off_stats.method.hits + off_stats.record.hits, 0);
    }

    #[test]
    fn specialization_cache_preserves_spans_at_distinct_use_sites() {
        use crate::api::DEFAULT_USER_ROOT_MODULE_NAME;
        use crate::syntax::ast::{Decl, MatchArm, PatRestBody};

        fn record_field(expr: &Expr) -> (&crate::syntax::ast::ExprField, &crate::syntax::ast::FieldSelector) {
            let ExprBody::Abs(_, body) = &expr.body else { panic!("expected lambda") };
            let ExprBody::Match(scrutinee, _) = &body.body else { panic!("expected match") };
            let ExprBody::FieldAccess(record, selector) = &scrutinee.body else { panic!("expected access") };
            let ExprBody::Record(fields) = &record.body else { panic!("expected record") };
            let [field] = fields.as_slice() else { panic!("expected a single field") };
            (field, selector)
        }

        fn match_parts(expr: &Expr) -> (&Pat, &MatchArm, &Pat, &crate::syntax::ast::PatRest) {
            let ExprBody::Abs(param, body) = &expr.body else { panic!("expected lambda") };
            let ExprBody::Match(_, arms) = &body.body else { panic!("expected match") };
            let [arm] = arms.as_slice() else { panic!("expected one arm") };
            let PatBody::Array(elements, Some(rest)) = &arm.pat.body else {
                panic!("expected array pattern with rest");
            };
            let [element] = elements.as_slice() else { panic!("expected one element") };
            (param, arm, element, rest)
        }

        let mut engine = PhoxEngine::with_boot_fixture();
        let definitions = r"
            trait SpanTrait a { span_member : a -> Int; };
            impl SpanTrait Int { span_member = \x. match (@{ values = @[x, 42] }.values) { @[head, tail..] => (head : Int) }; };
            *let span_star = \x. match (@{ values = @[x, 42] }.values) { @[head, tail..] => (head : Int) };
        ";
        let parsed = crate::api::parse_test::parse_in(&mut engine, definitions).unwrap();
        let ItemBody::Decl(Decl::RawImpl(implementation)) = &parsed[1].body else {
            panic!("expected impl declaration");
        };
        let ItemBody::Decl(Decl::RawStarlet(starlet)) = &parsed[2].body else {
            panic!("expected starlet declaration");
        };
        let starlet_definition = starlet.expr.as_ref();
        let mut compiled = parsed.clone();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        engine.run_items(&root, &mut compiled).unwrap();
        let (_, stats) = measure_specializations(true, true, || {
            for (prefix, mode) in [
                ("", CacheMode::Engine),
                (" /* second use */ ", CacheMode::Engine),
                ("", CacheMode::Engine),
                ("", CacheMode::Off),
            ] {
                let source = format!("{prefix}(span_star 1, span_member 2, @{{SpanTrait Int}})");
                let mut items = crate::api::parse_test::parse_in(&mut engine, &source).unwrap();
                let use_id = items[0].span.unwrap().source();
                for specialized in [false, true] {
                    if specialized {
                        let (value, _) = if mode == CacheMode::Off {
                            let (output, off_stats) = measure_specializations_mode(mode, true, ||
                                engine.run_items(&root, &mut items));
                            assert_eq!(off_stats.starlet.hits + off_stats.method.hits + off_stats.record.hits, 0);
                            output.unwrap()
                        } else {
                            engine.run_items(&root, &mut items).unwrap()
                        };
                        assert!(value.to_string().starts_with("(1, 2, "));
                    }
                    let ItemBody::Expr(expr) = &items[0].body else {
                        panic!("expected expression item");
                    };
                    let ExprBody::Tuple(parts) = &expr.body else {
                        panic!("expected tuple");
                    };
                    let ExprBody::App(starlet, _) = &parts[0].body else {
                        panic!("expected starlet application");
                    };
                    let ExprBody::App(method, _) = &parts[1].body else {
                        panic!("expected method application");
                    };
                    let record = &parts[2];
                    for (expr, start, end, text) in [
                        (starlet.as_ref(), 1, 10, "span_star"),
                        (method.as_ref(), 14, 25, "span_member"),
                        (record, 29, 45, "@{SpanTrait Int}"),
                    ] {
                        assert_eq!(crate::api::parse_test::offsets(expr.span), (prefix.len() + start, prefix.len() + end));
                        let span = expr.span.unwrap();
                        assert_eq!(span.source(), use_id);
                        assert_eq!(engine.source_map().slice(span), Some(text));
                    }
                    if specialized {
                        let ExprBody::Record(fields) = &record.body else {
                            panic!("expected specialized trait record");
                        };
                        let [field] = fields.as_slice() else {
                            panic!("expected one trait record member");
                        };
                        assert_eq!((field.span, field.name_span), (None, None));
                        let record_member = &field.value;
                        for (actual, original) in [
                            (starlet.as_ref(), starlet_definition),
                            (method.as_ref(), implementation.members[0].expr.as_ref()),
                            (record_member, implementation.members[0].expr.as_ref()),
                        ] {
                            let (field, selector) = record_field(actual);
                            let (original_field, original_selector) = record_field(original);
                            assert_eq!(field.span, original_field.span);
                            assert_eq!(field.name_span, original_field.name_span);
                            assert_eq!(field.value.span, original_field.value.span);
                            assert_eq!(selector, original_selector);
                            assert_eq!(&definitions[field.span.unwrap().range().start()..field.span.unwrap().range().end()], "values = @[x, 42]");
                            assert_eq!(&definitions[selector.span.unwrap().range().start()..selector.span.unwrap().range().end()], "values");
                            let (param, arm, child, rest) = match_parts(actual);
                            let (original_param, original_arm, original_child, original_rest) =
                                match_parts(original);
                            for (span, expected, text) in [
                                (param.span, original_param.span, "x"),
                                (arm.span, original_arm.span, "@[head, tail..] => (head : Int)"),
                                (arm.pat.span, original_arm.pat.span, "@[head, tail..]"),
                                (arm.expr.span, original_arm.expr.span, "(head : Int)"),
                                (child.span, original_child.span, "head"),
                                (rest.span, original_rest.span, "tail.."),
                            ] {
                                assert_eq!(span, expected);
                                assert_eq!(&definitions[span.unwrap().range().start()..span.unwrap().range().end()], text);
                            }
                            let (PatBody::Var(head), PatBody::Var(original_head)) = (&child.body, &original_child.body)
                            else { panic!("expected head binder") };
                            let (PatRestBody::Named(tail), PatRestBody::Named(original_tail)) = (&rest.body, &original_rest.body)
                            else { panic!("expected named rest") };
                            let (ExprBody::Var(reference), ExprBody::Var(original_reference)) = (&arm.expr.body, &original_arm.expr.body)
                            else { panic!("expected reference to head") };
                            for (name, original, spelling) in [
                                (head, original_head, "head"),
                                (tail, original_tail, "tail"),
                                (reference, original_reference, "head"),
                            ] {
                                assert_eq!(name.value, Symbol::local(spelling));
                                assert_eq!(name.span, original.span);
                                assert_eq!(&definitions[name.span.unwrap().range().start()..name.span.unwrap().range().end()], spelling);
                            }
                            assert_eq!(arm.expr.ty, Some(Type::int()));
                            let annotation = arm.expr.ty_annotated.as_ref().unwrap();
                            let original_annotation = original_arm.expr.ty_annotated.as_ref().unwrap();
                            assert!(matches!(original_annotation.body, TypeAnnotationBody::Raw(_)));
                            assert_eq!(annotation.body, TypeAnnotationBody::Named(Type::int()));
                            assert_eq!(annotation.span, original_annotation.span);
                            assert_eq!(&definitions[annotation.span.unwrap().range().start()..annotation.span.unwrap().range().end()], ": Int");
                        }
                    } else {
                        for (expr, spelling) in [(starlet, "span_star"), (method, "span_member")] {
                            let ExprBody::Var(name) = &expr.body else { panic!("expected original reference") };
                            assert_eq!(name.span, expr.span);
                            assert_eq!(&source[name.span.unwrap().range().start()..name.span.unwrap().range().end()], spelling);
                        }
                        assert!(matches!(record.body, ExprBody::RawTraitRecord(_)));
                    }
                }
            }
        });
        for counters in [stats.starlet, stats.method, stats.record] {
            assert_eq!(counters.misses, 1, "{counters:?}");
            assert_eq!(counters.hits, 2, "{counters:?}");
        }
    }

    #[test]
    fn nested_payload_positions_match_on_miss_hit_and_with_cache_disabled() {
        use crate::api::DEFAULT_USER_ROOT_MODULE_NAME;
        use crate::source::SourceSpan;

        let mut engine = PhoxEngine::with_boot_fixture();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let inner = r"/* é */ *let span_inner = \x. (x : Int);";
        let outer = r"/* β */ *let span_outer = \x. span_inner x;";
        let mut definition_ids = Vec::new();
        for definition in [inner, outer] {
            let mut items = crate::api::parse_test::parse_in(&mut engine, definition).unwrap();
            definition_ids.push(items[0].span.unwrap().source());
            engine.run_items(&root, &mut items).unwrap();
        }
        let mut expected_callee = None;
        let mut previous_use_id = None;
        for (mode, expected_hit, unlocated) in [
            (CacheMode::Engine, false, false),
            (CacheMode::Engine, true, false),
            (CacheMode::Engine, true, true),
            (CacheMode::Off, false, false),
            (CacheMode::Off, false, true),
        ] {
            let mut items = crate::api::parse_test::parse_in(&mut engine, "/* λ */ span_outer 42").unwrap();
            let ItemBody::Expr(expr) = &mut items[0].body else { panic!("expected expression") };
            let ExprBody::App(callee, _) = &mut expr.body else { panic!("expected application") };
            let use_span = callee.span.unwrap();
            assert_ne!(previous_use_id, Some(use_span.source()));
            previous_use_id = Some(use_span.source());
            assert_eq!(engine.source_map().slice(use_span), Some("span_outer"));
            if unlocated { callee.span = None; }
            let expected_use_span = callee.span;
            let ((value, scheme), stats) = measure_specializations_mode(mode, true, || {
                engine.run_items(&root, &mut items).unwrap()
            });
            assert_eq!(value.to_string(), "42");
            assert_eq!(scheme.target, Type::int());
            assert_eq!(stats.starlet.hits > 0, expected_hit);
            if mode == CacheMode::Engine && !expected_hit {
                assert_eq!(stats.starlet.misses, 2);
            }

            let ItemBody::Expr(expr) = &items[0].body else { panic!("expected expression") };
            let ExprBody::App(callee, _) = &expr.body else { panic!("expected application") };
            assert_eq!(callee.span, expected_use_span);
            let ExprBody::Abs(_, body) = &callee.body else { panic!("expected outer body") };
            let ExprBody::App(nested, _) = &body.body else { panic!("expected nested application") };
            let nested_span = nested.span.unwrap();
            assert_eq!(nested_span.source(), definition_ids[1]);
            assert_eq!(engine.source_map().slice(nested_span), Some("span_inner"));
            let ExprBody::Abs(_, inner_body) = &nested.body else { panic!("expected inner body") };
            let inner_span = inner_body.span.unwrap();
            assert_eq!(inner_span.source(), definition_ids[0]);
            assert_eq!(engine.source_map().slice(inner_span), Some("(x : Int)"));

            let mut actual = callee.as_ref().clone();
            actual.span = None;
            if let Some(expected) = &expected_callee {
                assert_eq!(&actual, expected);
            } else {
                expected_callee = Some(actual);
            }

            let mut seen = HashSet::new();
            let mut scan = crate::api::source_positions::Positions(|span: SourceSpan| {
                assert!(definition_ids.contains(&span.source()));
                seen.insert(span.source());
                engine.source_map().slice(span).map(|_| ()).ok_or(span)
            });
            for payload in engine.specialization_cache.as_ref().unwrap().entries.values() {
                scan.expr_body(&payload.body).unwrap();
            }
            assert_eq!(seen, definition_ids.iter().copied().collect());
        }
    }

    #[test]
    fn cached_starlet_reference_keeps_definition_name_span() {
        use crate::api::DEFAULT_USER_ROOT_MODULE_NAME;

        let mut engine = PhoxEngine::with_boot_fixture();
        let definitions = "let cache_global = 7; *let cache_read = cache_global; 0";
        let name_start = definitions.rfind("cache_global").unwrap();
        engine.run(definitions).unwrap();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let (_, stats) = measure_specializations(true, true, || {
            for prefix in ["", "/* 日本語 */ "] {
                let source = format!("{prefix}(cache_read)");
                let mut items = crate::api::parse_test::parse_in(&mut engine, &source).unwrap();
                let (value, ty) = engine.run_items(&root, &mut items).unwrap();
                assert_eq!(value.to_string(), "7");
                assert_eq!(ty.target, Type::int());
                let ItemBody::Expr(expr) = &items[0].body else {
                    panic!("expected expression item");
                };
                let ExprBody::Var(name) = &expr.body else {
                    panic!("expected specialized reference to a global");
                };
                assert!(matches!(name.value, Symbol::Unique(_)));
                assert_eq!(crate::api::parse_test::offsets(name.span), (name_start, name_start + "cache_global".len()));
                assert_eq!(&definitions[name.span.unwrap().range().start()..name.span.unwrap().range().end()], "cache_global");
                assert_eq!(crate::api::parse_test::offsets(expr.span), (prefix.len(), source.len()));
                assert_eq!(&source[expr.span.unwrap().range().start()..expr.span.unwrap().range().end()], "(cache_read)");
            }
        });
        assert_eq!(stats.starlet.misses, 1, "{stats:?}");
        assert_eq!(stats.starlet.hits, 1, "{stats:?}");
    }

    #[test]
    fn cache_preserves_candidate_restrictions_and_errors() {
        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r#"
            mod cache_left {
                trait A a { shared_cache : a -> Int; };
                impl A Int { shared_cache = \x. 1; };
                *let left_star = \x. { let y = (x) : Int; 31 };
            };
            mod cache_right {
                trait B a { shared_cache : a -> Int; };
                impl B Int { shared_cache = \x. 2; };
                *let right_star = \x. { let y = (x) : Int; 42 };
            };
            0
        "#).unwrap();
        let mut errors = Vec::new();
        for enabled in [true, false] {
            let (result, _) = measure_specializations(enabled, true, || engine.run(
                "(cache_left::shared_cache 1, cache_right::shared_cache 1, cache_left::left_star 1, cache_right::right_star 1, cache_left::left_star 2, cache_right::right_star 2)"
            ));
            assert_eq!(result.unwrap().0.to_string(), "(1, 2, 31, 42, 31, 42)");
            let (bad, _) = measure_specializations(enabled, true, || engine.run("@{cache_left::A Bool}"));
            assert!(matches!(bad.as_ref().map_err(crate::api::SubmissionError::kind), Err(crate::api::SubmissionErrorKind::Compile(crate::error::Error::MissingImpl(_)))), "{bad:?}");
            errors.push(bad.unwrap_err());
            let (good, _) = measure_specializations(enabled, true, || engine.run("cache_left::shared_cache 1"));
            assert_eq!(good.unwrap().0.to_string(), "1");
        }
        assert_eq!(errors[0].kind(), errors[1].kind());
    }

    #[test]
    fn engine_cache_lifetime_and_invalidation() {
        let mut engine = PhoxEngine::with_boot_fixture();
        let other = PhoxEngine::with_boot_fixture();
        assert_eq!(other.specialization_cache_entries(), 0);
        engine.run(r"*let lifetime_id = \x. x; 0").unwrap();
        engine.clear_specialization_cache();
        let (_, first) = measure_specializations_mode(CacheMode::Engine, true, ||
            engine.run("lifetime_id 1").unwrap());
        let (_, second) = measure_specializations_mode(CacheMode::Engine, true, ||
            engine.run("lifetime_id 2").unwrap());
        assert!(first.starlet.misses > 0 && second.starlet.hits > 0, "{first:?} {second:?}");
        let count = engine.specialization_cache_entries();
        engine.run("let lifetime_value = 1; lifetime_value").unwrap();
        engine.run(r"let rec lifetime_rec = \x. x; lifetime_rec 1").unwrap();
        engine.run("use ::core::fmt::*; 0").unwrap();
        assert!(engine.specialization_cache_entries() >= count);
        for source in [
            "type LifetimeType = LifetimeCtor; 0",
            "trait LifetimeTrait a { lifetime_member : a -> Int; }; 0",
            r"impl LifetimeTrait Int { lifetime_member = \x. 1; }; 0",
            r"*let lifetime_other = \x. x; 0",
            "mod lifetime_module { let lifetime_inner = 1; }; 0",
        ] {
            engine.run(source).unwrap();
            assert_eq!(engine.specialization_cache_entries(), 0, "{source}");
            engine.run("lifetime_id 1").unwrap();
            assert!(engine.specialization_cache_entries() > 0);
        }
        let retained = engine.specialization_cache_entries();
        assert!(engine.run("let lifetime_value = true; 0").is_err());
        assert_eq!(engine.specialization_cache_entries(), retained);
        assert!(engine.run("(").is_err());
        assert_eq!(engine.specialization_cache_entries(), retained);
        let (_, after_preflight) = measure_specializations_mode(CacheMode::Engine, true, ||
            engine.run("lifetime_id 3").unwrap());
        assert!(after_preflight.starlet.hits > 0, "{after_preflight:?}");
        // Resolution fails after indexing, so this exercises cache rollback.
        let error = engine.run("let failed_lifetime = unknown_lifetime; 0").unwrap_err();
        let mut retained_positions = crate::api::source_positions::Positions(|span: crate::source::SourceSpan| {
            assert!(error.source_map().get(span.source()).is_none());
            engine.source_map().slice(span).map(|_| ()).ok_or(span)
        });
        for payload in engine.specialization_cache.as_ref().unwrap().entries.values() {
            retained_positions.expr_body(&payload.body).unwrap();
        }
        for template in engine.starlet_env.iter() {
            retained_positions.typed_starlet(&template.scheme_ref().target).unwrap();
        }
        for template in engine.impl_env.iter() {
            retained_positions.typed_impl(&template.scheme_ref().target).unwrap();
        }
        assert!(engine.discovered_module_items.is_empty());
        assert_eq!(engine.specialization_cache_entries(), retained);
        assert_eq!(other.specialization_cache_entries(), 0);
        let (_, after_rollback) = measure_specializations_mode(CacheMode::Engine, true, ||
            engine.run("lifetime_id 4").unwrap());
        assert!(after_rollback.starlet.hits > 0, "{after_rollback:?}");
    }

    #[test]
    fn conflicting_submissions_preserve_cache_before_mutation() {
        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r"*let conflict_id = \x. x; let preserved = 41; 0").unwrap();
        engine.run("conflict_id 1").unwrap();
        let entries = engine.specialization_cache_entries();
        assert!(entries > 0);
        for source in [
            "let x = 1; let x = true; 0",
            "type T = A; type T = B; 0",
            "trait T a { f : a; }; trait T a { g : a; }; 0",
            "mod repeated; mod repeated; 0",
            "mod outer { mod inner { let x = 1; let x = 2; }; }; 0",
        ] {
            assert!(engine.run(source).is_err(), "{source}");
            assert_eq!(engine.specialization_cache_entries(), entries, "{source}");
            let ((value, _), stats) = measure_specializations_mode(CacheMode::Engine, true, ||
                engine.run("conflict_id preserved").unwrap());
            assert_eq!(value.to_string(), "41");
            assert!(stats.starlet.hits > 0, "{source}: {stats:?}");
        }
    }

    #[test]
    fn file_backed_nested_conflicts_leave_submission_state_untouched() {
        use crate::module::{Module, ModuleExt};
        struct Fixture(std::path::PathBuf);
        impl Drop for Fixture {
            fn drop(&mut self) {
                let _ = std::fs::remove_dir_all(&self.0);
            }
        }

        let name = format!("e6e5_conflict_fixture_{}", std::process::id());
        let dir = std::path::PathBuf::from(&name);
        std::fs::create_dir(&dir).unwrap();
        let _fixture = Fixture(dir.clone());
        std::fs::write(
            dir.join("outer.phx"),
            "mod inner { type First = Shared; type Second = Shared; }; 0",
        ).unwrap();

        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r"*let file_conflict_id = \x. x; let before_file_conflict = 7; 0").unwrap();
        engine.run("file_conflict_id 1").unwrap();
        let module = Module::new_root(&name);
        engine.roots.add(module.clone());
        let error = engine.run_mod(&module, "mod outer; 0").unwrap_err().to_string();
        assert!(error.contains("duplicate Declaration(ValueConstructor)") && error.contains("inner"), "{error}");
        assert!(module.get_submod("outer").is_none());
        let nested = module.borrow().path().concat_str(&["outer", "inner"]);
        assert!(engine.declaration_index().declarations_in(&nested).is_empty());
        let ((value, _), stats) = measure_specializations_mode(CacheMode::Engine, true, ||
            engine.run("file_conflict_id before_file_conflict").unwrap());
        assert_eq!(value.to_string(), "7");
        assert!(stats.starlet.hits > 0, "{stats:?}");
    }

    #[test]
    fn nested_registration_clears_after_child_application() {
        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r"*let nested_id = \x. x; 0").unwrap();
        engine.clear_specialization_cache();
        engine.run(r#"
            mod nested_cache_child { let value = ::__main__::nested_id 1; };
            *let nested_after = \x. x;
            0
        "#).unwrap();
        assert_eq!(engine.specialization_cache_entries(), 0);
        assert_eq!(engine.run("nested_cache_child::value").unwrap().0.to_string(), "1");
    }

    #[test]
    fn prior_globals_and_cache_modes_remain_independent() {
        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r"let cache_global = 7; *let cache_read = \x. cache_global; 0").unwrap();
        let mut results = Vec::new();
        for mode in [CacheMode::Off, CacheMode::Items, CacheMode::Engine] {
            let ((value, ty), _) = measure_specializations_mode(mode, true, ||
                engine.run("cache_read 1").unwrap());
            results.push((value.to_string(), ty.to_string()));
        }
        assert!(results.iter().all(|result| result == &results[0]));
        assert!(engine.run("let cache_global = true; 0").is_err());
        assert_eq!(engine.run("cache_read 2").unwrap().0.to_string(), "7");
    }

    #[test]
    fn identical_member_types_do_not_conflate_mptc_heads() {
        let mut engine = PhoxEngine::with_boot_fixture();
        engine.run(r#"
            trait CacheMptc a b { same_first : a -> Int; same_second : b -> Int; };
            impl CacheMptc Int Bool { same_first = \x. 51; same_second = \x. 52; };
            impl CacheMptc Int Int { same_first = \x. 61; same_second = \x. 62; };
            0
        "#).unwrap();
        let source = r#"
            ((@{CacheMptc Int Bool}).same_first 1,
             (@{CacheMptc Int Int}).same_first 1,
             (@{CacheMptc Int Bool}).same_first 2,
             (@{CacheMptc Int Int}).same_first 2)
        "#;
        for enabled in [true, false] {
            let (result, stats) = measure_specializations(enabled, true, || engine.run(source));
            let (value, ty) = result.unwrap();
            assert_eq!(value.to_string(), "(51, 61, 51, 61)");
            assert_eq!(ty.to_string(), "(Int, Int, Int, Int)");
            if enabled { assert!(stats.record.hits >= 2, "{stats:?}"); }
        }
    }

    #[test]
    fn lexical_check_rejects_free_locals() {
        let free = Expr::local_var("x");
        let closed = Expr::abs(Pat::local_var("x"), free.clone());
        assert!(!closed_expr(&free, &HashSet::new(), &mut false));
        assert!(closed_expr(&closed, &HashSet::new(), &mut false));
    }
}
