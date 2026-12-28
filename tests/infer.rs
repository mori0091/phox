use phox::api::*;
use phox::syntax::ast::{Expr, ExprBody, ItemBody, Lit};
use phox::typesys::Type;

fn assert_span(source: &str, expr: &Expr, range: (usize, usize), text: &str) {
    assert_eq!(expr.span, range);
    assert_eq!(&source[expr.span.0..expr.span.1], text);
}

#[test]
fn application_spans_cover_each_left_associative_step() {
    let source = "f x y";
    let outer = parse_expr(source).unwrap();
    let ExprBody::App(inner, y) = &outer.body else {
        panic!("expected outer application");
    };
    let ExprBody::App(f, x) = &inner.body else {
        panic!("expected inner application");
    };
    for (expr, range, text) in [
        (f.as_ref(), (0, 1), "f"),
        (x.as_ref(), (2, 3), "x"),
        (y.as_ref(), (4, 5), "y"),
        (inner.as_ref(), (0, 3), "f x"),
        (&outer, (0, 5), "f x y"),
    ] {
        assert_span(source, expr, range, text);
    }
}

#[test]
fn nested_direct_expression_spans_use_utf8_byte_offsets() {
    let source = " /* lead */ λx. if (x) { f x y } else match (x) { _ => (x : Int) } // tail";
    let lambda = parse_expr(source).unwrap();
    let ExprBody::Abs(_, branch) = &lambda.body else {
        panic!("expected lambda");
    };
    let ExprBody::If(cond, block, matching) = &branch.body else {
        panic!("expected conditional");
    };
    let ExprBody::Block(items) = &block.body else {
        panic!("expected block");
    };
    let ItemBody::Expr(call) = &items[0].body else {
        panic!("expected block tail expression");
    };
    let ExprBody::App(inner, _) = &call.body else {
        panic!("expected application");
    };
    let ExprBody::Match(scrutinee, arms) = &matching.body else {
        panic!("expected match");
    };
    let annotated = &arms[0].1;
    assert!(annotated.ty_annotated.is_some());
    assert_span(source, &lambda, (12, 67), "λx. if (x) { f x y } else match (x) { _ => (x : Int) }");
    assert_span(source, branch, (17, 67), "if (x) { f x y } else match (x) { _ => (x : Int) }");
    assert_span(source, cond, (21, 22), "x");
    assert_span(source, block, (24, 33), "{ f x y }");
    assert_span(source, call, (26, 31), "f x y");
    assert_span(source, inner, (26, 29), "f x");
    assert_span(source, matching, (39, 67), "match (x) { _ => (x : Int) }");
    assert_span(source, scrutinee, (46, 47), "x");
    assert_span(source, annotated, (56, 65), "(x : Int)");
}

#[test]
fn block_spans_exclude_trivia_and_implicit_units_have_no_span() {
    for (source, end, text) in [
        (" {} ", 3, "{}"),
        (" { f x; } ", 9, "{ f x; }"),
    ] {
        let block = parse_expr(source).unwrap();
        assert_span(source, &block, (1, end), text);
        let ExprBody::Block(items) = &block.body else {
            panic!("expected block");
        };
        let ItemBody::Expr(unit) = &items.last().unwrap().body else {
            panic!("expected implicit unit expression");
        };
        assert!(matches!(unit.body, ExprBody::Lit(Lit::Unit)));
        assert_span(source, unit, (0, 0), "");
    }
}

#[test]
fn test_lit_unit() {
    assert_eq!(test_support::check_expr_type("()"), Ok(Type::unit()));
}

#[test]
fn test_lit_true() {
    assert_eq!(test_support::check_expr_type("true"), Ok(Type::bool_()));
}

#[test]
fn test_lit_false() {
    assert_eq!(test_support::check_expr_type("false"), Ok(Type::bool_()));
}

#[test]
fn test_lit_int() {
    assert_eq!(test_support::check_expr_type("123"), Ok(Type::int()));
}

#[test]
fn test_simple_let() {
    assert_eq!(test_support::check_expr_type("{ let x = 5 ; x + 1 }"), Ok(Type::int()));
}

#[test]
fn test_var() {
    let err = test_support::check_expr_type("foo").unwrap_err();
    assert!(matches!(err, phox::error::Error::UnboundVariable(_)), "{err}");
}

#[test]
fn test_id() {
    let sch = test_support::check_expr_scheme("\\x. x").unwrap();
    assert_eq!(sch.pretty(), "∀ a. a -> a");
}

#[test]
fn test_const() {
    let sch = test_support::check_expr_scheme("\\x. \\y. x").unwrap();
    assert_eq!(sch.pretty(), "∀ a b. a -> b -> a");
}

#[test]
fn test_compose() {
    let sch = test_support::check_expr_scheme("\\f. \\g. \\x. f (g x)").unwrap();
    assert_eq!(sch.pretty(), "∀ a b c. (b -> c) -> (a -> b) -> a -> c");
}

#[test]
fn test_fun() {
    let sch = test_support::check_expr_scheme("\\f. \\x. f x").unwrap();
    assert_eq!(sch.pretty(), "∀ a b. (a -> b) -> a -> b");
}

#[test]
fn test_list_id() {
    let sch = test_support::check_expr_scheme("\\x. Cons x Nil").unwrap();
    assert_eq!(sch.pretty(), "∀ a. a -> List a");
}

#[test]
fn test_option() {
    let sch = test_support::check_expr_scheme("\\x. Some x").unwrap();
    assert_eq!(sch.pretty(), "∀ a. a -> Option a");
}

#[test]
fn test_if() {
    let sch = test_support::check_expr_scheme("if (true) 1 else 2").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn test_tuple() {
    let sch = test_support::check_expr_scheme("((), true, 1)").unwrap();
    assert_eq!(sch.pretty(), "((), Bool, Int)");
}

#[test]
fn test_singleton_tuple() {
    let sch = test_support::check_expr_scheme("(1,)").unwrap();
    assert_eq!(sch.pretty(), "(Int,)");
}

#[test]
fn test_nested_tuple() {
    let sch = test_support::check_expr_scheme("((true, 1), ())").unwrap();
    assert_eq!(sch.pretty(), "((Bool, Int), ())");
}

#[test]
fn test_lambda_returns_tuple() {
    let sch = test_support::check_expr_scheme("\\x. (x, x)").unwrap();
    assert_eq!(sch.pretty(), "∀ a. a -> (a, a)");
}

#[test]
fn test_tuple_argument_function() {
    let sch = test_support::check_expr_scheme("\\t. { let (x, y) = t ; x }").unwrap();
    assert_eq!(sch.pretty(), "∀ a b. (a, b) -> a");
}

#[test]
fn test_tuple_mismatch_length() {
    let err = test_support::check_expr_scheme("if (true) (1,) else (1, 2)").unwrap_err();
    assert!(err.contains("tuple length mismatch"));
}

#[test]
fn test_tuple_mismatch_type() {
    let err = test_support::check_expr_scheme("if (true) (1, true) else (1, 1)").unwrap_err();
    assert!(err.contains("type mismatch"));
}

#[test]
fn test_empty_tuple() {
    let sch = test_support::check_expr_scheme("()").unwrap();
    assert_eq!(sch.pretty(), "()");
}

#[test]
fn test_tuple_pattern() {
    let sch = test_support::check_expr_scheme("{ let (x, y) = (1, true) ; x }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn test_wildcard_pattern() {
    let sch = test_support::check_expr_scheme("{ let (_, y) = (1, true) ; y }").unwrap();
    assert_eq!(sch.pretty(), "Bool");
}

#[test]
fn test_literal_pattern() {
    let sch = test_support::check_expr_scheme("{ let true = true ; 1 }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn test_option_pattern() {
    let sch = test_support::check_expr_scheme("{ let Some x = Some 1 ; x }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn test_none_pattern() {
    let sch = test_support::check_expr_scheme("{ let None = None ; 42 }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn test_nil_pattern() {
    let sch = test_support::check_expr_scheme("{ let Nil = Nil ; 0 }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

// --------------

#[test]
fn test_cons_pattern_single() {
    let sch = test_support::check_expr_scheme("{ let Cons x xs = Cons 1 Nil ; x }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn test_cons_pattern_tail() {
    let sch = test_support::check_expr_scheme("{ let Cons x xs = Cons 1 Nil ; xs }").unwrap();
    assert_eq!(sch.pretty(), "List Int");
}

#[test]
fn test_nested_cons_pattern_mismatch() {
    let err = test_support::check_expr_scheme("{ let Cons x (Cons y ys) = Cons 1 (Cons true Nil) ; y }").unwrap_err();
    assert!(err.contains("type mismatch"));
}

#[test]
fn test_nested_cons_pattern() {
    let sch = test_support::check_expr_scheme("{ let Cons x (Cons y ys) = Cons 1 (Cons 2 Nil) ; y }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn test_list_identity_function() {
    let sch = test_support::check_expr_scheme("\\t. { let Cons x xs = t ; Cons x xs }").unwrap();
    assert_eq!(sch.pretty(), "∀ a. List a -> List a");
}

#[test]
fn test_seq() {
    let sch = test_support::check_expr_scheme("{ let x = 1; let y = 2; x+y }").unwrap();
    assert_eq!(sch.pretty(), "Int");
}

#[test]
fn expression_annotations_survive_grouping() {
    let mut engine = test_support::engine();
    for depth in 0..=4 {
        let group = |source| format!("{}{source}{}", "(".repeat(depth), ")".repeat(depth));
        let valid = group("1 : Int");
        let expr = parse_expr(&valid).unwrap();
        assert_eq!(expr.ty_annotated, parse_expr("1 : Int").unwrap().ty_annotated);
        assert_eq!(expr.span, (0, valid.len()));
        assert_eq!(engine.run(&valid).unwrap().0.to_string(), "1");

        let invalid = group("1 : Bool");
        let expr = parse_expr(&invalid).unwrap();
        assert_eq!(expr.ty_annotated, parse_expr("1 : Bool").unwrap().ty_annotated);
        let error = engine.run(&invalid).unwrap_err().to_string();
        assert!(error.contains("type mismatch"), "{invalid}: {error}");
    }
}

#[test]
fn duplicate_expression_annotations_are_parse_errors() {
    for source in ["(1 : Int) : Int", "(1 : Bool) : Int", "(((1 : Int))) : Bool"] {
        let start = source.rfind(':').unwrap();
        let expected = format!(
            "parse error: DuplicateTypeAnnotation {{ span: ({start}, {}) }}",
            source.len()
        );
        assert_eq!(parse_expr(source).unwrap_err().to_string(), expected);
        assert_eq!(
            test_support::engine().run(source).unwrap_err().to_string(),
            expected
        );
    }
}

#[test]
fn distinct_expressions_can_each_have_an_annotation() {
    let mut engine = test_support::engine();
    for (source, expected) in [
        ("((1 : Int), (true : Bool)) : (Int, Bool)", "(1, true)"),
        (r"((\x. x) (1 : Int)) : Int", "1"),
    ] {
        assert_eq!(engine.run(source).unwrap().0.to_string(), expected, "{source}");
    }
}

#[test]
fn grouped_annotations_disambiguate_integer_addition() {
    let mut engine = test_support::engine();
    for (name, source) in [
        ("result_annotation", r"\x. ((x + x) : Int)"),
        ("operand_annotation", r"\x. (x : Int) + x"),
    ] {
        let expr = parse_expr(source).unwrap();
        assert_eq!(engine.infer_expr_scheme(&expr).unwrap().pretty(), "Int -> Int");
        let program = format!("let {name} = {source}; {name} 21");
        assert_eq!(engine.run(&program).unwrap().0.to_string(), "42");
    }
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
