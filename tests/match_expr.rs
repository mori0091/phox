use phox::api::*;
use phox::module::Symbol;
use phox::syntax::ast::{Decl, Expr, ExprBody, ItemBody, MatchArm, PatBody};
use phox::typesys::{ApplySubst, RenameForPretty, Repr, Subst, Type, Var, VarNameMap};

fn assert_span(source: &str, span: Option<phox::source::SourceSpan>, start: usize, text: &str) {
    let span = test_support::offsets(span);
    assert_eq!(span, (start, start + text.len()));
    assert_eq!(&source[span.0..span.1], text);
}

fn lambda_arm(expr: &Expr) -> &MatchArm {
    let ExprBody::Abs(_, body) = &expr.body else {
        panic!("expected lambda");
    };
    let ExprBody::Match(_, arms) = &body.body else {
        panic!("expected match");
    };
    let [arm] = arms.as_slice() else {
        panic!("expected one arm");
    };
    arm
}

#[test]
fn match_arm_spans_exclude_surrounding_trivia_and_commas() {
    let source = "match (x) { /* lead */ (Some (a, b)) /* gap */ => /* body */ { match (a) { 'é' => (b) /* tail */ } } /* end */, None => (0), }";
    let matched = test_support::parse_expr(source).unwrap();
    let ExprBody::Match(_, arms) = &matched.body else {
        panic!("expected outer match");
    };
    let [some, none] = arms.as_slice() else {
        panic!("expected two arms");
    };
    assert_span(source, matched.span, 0, source);
    assert_span(source, some.span, 23, "(Some (a, b)) /* gap */ => /* body */ { match (a) { 'é' => (b) /* tail */ } }");
    assert_span(source, some.pat.span, 23, "(Some (a, b))");
    assert_span(source, some.expr.span, 61, "{ match (a) { 'é' => (b) /* tail */ } }");
    assert_span(source, none.span, 113, "None => (0)");
    assert_span(source, none.pat.span, 113, "None");
    assert_span(source, none.expr.span, 121, "(0)");

    let ExprBody::Block(items) = &some.expr.body else {
        panic!("expected block");
    };
    let ItemBody::Expr(nested) = &items[0].body else {
        panic!("expected trailing match expression");
    };
    let ExprBody::Match(_, inner_arms) = &nested.body else {
        panic!("expected nested match");
    };
    let [inner] = inner_arms.as_slice() else {
        panic!("expected one nested arm");
    };
    assert_span(source, nested.span, 63, "match (a) { 'é' => (b) /* tail */ }");
    assert_span(source, inner.span, 75, "'é' => (b)");
    assert_span(source, inner.pat.span, 75, "'é'");
    assert_span(source, inner.expr.span, 83, "(b)");
}

#[test]
fn arm_spans_survive_resolution_and_type_reconstruction() {
    let source = "λx. match (x) { y => y }";
    let mut engine = test_support::engine();
    let mut items = test_support::parse_in(&mut engine, source).unwrap();
    let ItemBody::Expr(parsed) = &items[0].body else {
        panic!("expected expression item");
    };
    let parsed_arm = lambda_arm(parsed).clone();
    assert!(matches!(&parsed_arm.pat.body, PatBody::Var(name) if name.value == Symbol::unresolved("y")));
    assert!(parsed_arm.expr.ty.is_none());

    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine.run_items(&root, &mut items).unwrap();
    let ItemBody::Expr(compiled) = &items[0].body else {
        panic!("expected compiled expression item");
    };
    let check_arm = |arm: &MatchArm| {
        assert_eq!(arm.span, parsed_arm.span);
        assert_eq!(arm.pat.span, parsed_arm.pat.span);
        assert_eq!(arm.expr.span, parsed_arm.expr.span);
        assert_span(source, arm.span, 17, "y => y");
        assert!(matches!(&arm.pat.body, PatBody::Var(name) if name.value == Symbol::local("y")));
        assert!(matches!(&arm.expr.body, ExprBody::Var(symbol) if symbol.value == Symbol::local("y")));
    };
    let arm = lambda_arm(compiled);
    check_arm(arm);
    let Some(Type::Var(var)) = arm.expr.ty else {
        panic!("expected inferred type variable");
    };

    let substituted = compiled.apply_subst(&Subst::from([(Var::Ty(var), Type::int())]));
    check_arm(lambda_arm(&substituted));
    assert_eq!(lambda_arm(&substituted).expr.ty, Some(Type::int()));
    let renamed = compiled.rename_var(&mut VarNameMap::new());
    check_arm(lambda_arm(&renamed));
    assert!(matches!(lambda_arm(&renamed).expr.ty, Some(Type::Con(_))));
    engine.ctx.ty.unify(&Type::Var(var), &Type::int()).unwrap();
    let normalized = compiled.repr(&mut engine.ctx);
    check_arm(lambda_arm(&normalized));
    assert_eq!(lambda_arm(&normalized).expr.ty, Some(Type::int()));
}

#[test]
fn specialized_arm_keeps_its_span_without_changing_display_or_evaluation() {
    let source = "*let span_choose = λx. match (x) { y => y }; span_choose 42";
    let mut located_engine = test_support::engine();
    let mut unlocated_engine = test_support::engine();
    let mut located = test_support::parse_in(&mut located_engine, source).unwrap();
    let mut unlocated = test_support::parse_in(&mut unlocated_engine, source).unwrap();
    let original_arm = {
        let ItemBody::Decl(Decl::RawStarlet(decl)) = &located[0].body else { panic!("expected starlet") };
        lambda_arm(&decl.expr).clone()
    };
    let unmodified = unlocated.clone();
    let ItemBody::Decl(Decl::RawStarlet(decl)) = &mut unlocated[0].body else {
        panic!("expected starlet declaration");
    };
    let ExprBody::Abs(_, body) = &mut decl.expr.body else {
        panic!("expected lambda");
    };
    let ExprBody::Match(_, arms) = &mut body.body else {
        panic!("expected match");
    };
    let parsed_arm = arms[0].clone();
    arms[0] = MatchArm::new(parsed_arm.pat.clone(), parsed_arm.expr.clone());
    assert_eq!(arms[0].span, None);
    assert_ne!(unmodified, unlocated);
    assert_eq!(format!("{unmodified:?}"), format!("{unlocated:?}"));
    assert_eq!(unmodified[0].to_string(), unlocated[0].to_string());

    let run = |engine: &mut phox::api::PhoxEngine, items: &mut Vec<_>| {
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        engine.run_items(&root, items).unwrap()
    };
    let (plain_value, plain_type) = run(&mut unlocated_engine, &mut unlocated);
    let (value, ty) = run(&mut located_engine, &mut located);
    assert_eq!(value.to_string(), "42");
    assert_eq!(value.to_string(), plain_value.to_string());
    assert_eq!(ty, plain_type);
    let ItemBody::Expr(call) = &located[1].body else {
        panic!("expected call expression");
    };
    let ExprBody::App(specialized, _) = &call.body else {
        panic!("expected application");
    };
    let arm = lambda_arm(specialized);
    assert_eq!(arm.span, original_arm.span);
    assert_eq!(arm.pat.span, original_arm.pat.span);
    assert_eq!(arm.expr.span, original_arm.expr.span);
    assert_span(source, arm.span, 36, "y => y");
    assert!(matches!(&arm.pat.body, PatBody::Var(name) if name.value == Symbol::local("y")));
    assert_eq!(arm.expr.ty, Some(Type::int()));
}

#[test]
fn test_match_bool() {
    let (val, sch) = test_support::eval("match(true) { true => 1 }").unwrap();
    assert_eq!(format!("{}", val), "1");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_match_tuple() {
    let (val, sch) = test_support::eval("match((1, 2)) { (x, y) => x + y }").unwrap();
    assert_eq!(format!("{}", val), "3");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_match_option_some() {
    let (val, sch) = test_support::eval("match(Some 1) { Some x => x, None => 0 }").unwrap();
    assert_eq!(format!("{}", val), "1");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_record_value() {
    let (val, sch) = test_support::eval("@{ x = 1, y = 2 }").unwrap();
    assert_eq!(format!("{}", val), "@{ x = 1, y = 2 }");
    assert_eq!(format!("{}", sch.pretty()), "@{ x: Int, y: Int }");
}

#[test]
fn test_record_match() {
    let (val, sch) = test_support::eval(
        "match(@{ x = 1, y = 2 }) { @{ x = x, y = y } => x + y }"
    ).unwrap();
    assert_eq!(format!("{}", val), "3");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_record_match_ignore_field() {
    let (val, sch) = test_support::eval(
        "match(@{ x = 10, y = 20 }) { @{ x = x, y = _ } => x }"
    ).unwrap();
    assert_eq!(format!("{}", val), "10");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_match_scrutinee_scope() {
    for source in [
        "{ let x = 42; match ({ let y = 1; y }) { _ => x } }",
        "{ let x = 7; let z = 42; match ({ let y = 1; y }) { _ => z } }",
        "{ let x = 42; match (match ({ let y = 1; y }) { a => a }) { _ => x } }",
        "{ let x = 42; match ({ let rec f = λn. x; f 0 }) { y => y } }",
        "{ let x = 42; match ({ let rec f = λn. n; 0 }) { _ => x } }",
        "{ let x = 42; match (λy. x) { _ => x } }",
        "{ let x = 42; match (λ(a, b). (a, b, x)) { _ => x } }",
        "{ let x = 42; match ((λa. a) { let y = 1; y }) { _ => x } }",
        "{ let x = 42; match ((@[1])[{ let y = 0; y }]) { _ => x } }",
        "{ let x = 42; match (({ let y = 1; (y, 0) }).0) { _ => x } }",
        "{ let x = 42; match (({ let y = 1; @{a = y} }).a) { _ => x } }",
    ] {
        let (value, _) = test_support::eval(source)
            .unwrap_or_else(|error| panic!("{source}: {error}"));
        assert_eq!(value.to_string(), "42", "{source}");
    }
}

#[test]
fn test_match_arm_scope_after_failed_pattern() {
    let (value, _) = test_support::eval(
        "{ let x = 42;
           match ({ let y = 1; (y, false) }) {
               (a, true) => a,
               (b, _) => x + b
           }
         }"
    ).unwrap();
    assert_eq!(value.to_string(), "43");
}

#[test]
fn test_if_condition_scope() {
    for source in [
        "{ let x = 42; if ({ let y = true; y }) x else 0 }",
        "{ let x = 42; if ({ let y = false; y }) 0 else x }",
    ] {
        let (value, _) = test_support::eval(source)
            .unwrap_or_else(|error| panic!("{source}: {error}"));
        assert_eq!(value.to_string(), "42", "{source}");
    }
}

#[test]
fn test_match_pattern_binding_order() {
    let (value, _) = test_support::eval(
        "{ let x = 42;
           match ({ let y = 0; (Some (1, 2), @{a = 3, b = 4}, @[5, 6, 7]) }) {
               (Some (a, b), @{b = d, a = c}, @[e, tail..]) =>
                   (a, b, c, d, e, tail[0], tail[1], x),
               _ => (0, 0, 0, 0, 0, 0, 0, 0)
           }
         }"
    ).unwrap();
    assert_eq!(value.to_string(), "(1, 2, 3, 4, 5, 6, 7, 42)");
}

#[test]
fn test_lambda_and_letrec_body_scope() {
    let (value, _) = test_support::eval(
        "{ let x = 42;
           let rec f = λ(n, a). if (n == 0) (a, x) else f (n - 1, a);
           (λb. f (1, b)) 3
         }"
    ).unwrap();
    assert_eq!(value.to_string(), "(3, 42)");
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
