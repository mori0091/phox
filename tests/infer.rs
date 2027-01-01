use phox::api::*;
use phox::syntax::ast::{Expr, ExprBody, ItemBody, Lit};
use phox::typesys::Type;

fn assert_span(source: &str, expr: &Expr, range: (usize, usize), text: &str) {
    if range == (0, 0) && text.is_empty() {
        assert_eq!(expr.span, None);
        return;
    }
    assert_eq!(test_support::offsets(expr.span), range);
    assert_eq!(&source[expr.span.unwrap().range().start()..expr.span.unwrap().range().end()], text);
}

#[test]
fn atom_spans_cover_literals_collections_calls_and_accesses() {
    for (form, end) in [
        ("42", 3),
        ("@[]", 4),
        ("@[x, y]", 8),
        ("(x, y)", 7),
        ("@{ field = x }", 15),
        ("@{ Eq Int }", 12),
        ("work!(x)", 9),
        ("xs[0]", 6),
        ("pair.0", 7),
        ("obj.field", 10),
    ] {
        let source = format!(" {form} /* tail */");
        let expr = test_support::parse_expr(&source).unwrap();
        assert_span(&source, &expr, (1, end), form);
    }
}

#[test]
fn unicode_literals_have_spans_but_their_internal_nodes_do_not() {
    let source = " ('é', \"é\") ";
    let expr = test_support::parse_expr(source).unwrap();
    let ExprBody::Tuple(parts) = &expr.body else {
        panic!("expected tuple");
    };
    assert_span(source, &expr, (1, 13), "('é', \"é\")");
    assert_span(source, &parts[0], (2, 6), "'é'");
    assert_span(source, &parts[1], (8, 12), "\"é\"");
    let ExprBody::Con(scalar_name, scalar) = &parts[0].body else {
        panic!("expected scalar constructor");
    };
    let ExprBody::Con(string_name, string) = &parts[1].body else {
        panic!("expected string constructor");
    };
    let ExprBody::Array(bytes) = &string[0].body else {
        panic!("expected UTF-8 byte array");
    };
    assert_eq!(scalar_name.span, None);
    assert_eq!(string_name.span, None);
    assert_span(source, &scalar[0], (0, 0), "");
    assert_span(source, &string[0], (0, 0), "");
    assert_eq!(bytes.len(), 2);
    for byte in bytes {
        assert_span(source, byte, (0, 0), "");
    }
}

#[test]
fn spans_survive_resolution_inference_and_type_reconstruction() {
    use phox::module::Path;
    use phox::reference_resolution::resolve_expression;
    use phox::typesys::{infer_expr, ApplySubst, InferCtx, Repr, Subst, Var};

    let source = " λx. x ";
    let parsed = test_support::parse_expr(source).unwrap();
    let mut resolved = resolve_expression(
        &DeclarationIndex::default(),
        &ImportIndex::default(),
        &Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]),
        &parsed,
    ).unwrap();
    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut context = InferCtx::new();
    let check_spans = |expr: &Expr| {
        assert_span(source, expr, (1, 7), "λx. x");
        let ExprBody::Abs(_, body) = &expr.body else {
            panic!("expected abstraction");
        };
        assert_span(source, body, (6, 7), "x");
        body.ty.clone()
    };

    assert_eq!(check_spans(&parsed), None);
    assert_eq!(check_spans(&resolved), None);
    infer_expr(&mut engine, &root, &mut context, &mut resolved).unwrap();
    let Some(Type::Var(var)) = check_spans(&resolved) else {
        panic!("expected inferred body type variable");
    };
    let substituted = resolved.apply_subst(&Subst::from([(Var::Ty(var), Type::int())]));
    assert_eq!(check_spans(&substituted), Some(Type::int()));
    engine.ctx.ty.unify(&Type::Var(var), &Type::int()).unwrap();
    assert_eq!(check_spans(&resolved.repr(&mut engine.ctx)), Some(Type::int()));
}

fn binary_operands<'a>(source: &str, expr: &'a Expr) -> (&'a Expr, &'a Expr, &'a Expr) {
    let ExprBody::App(partial, right) = &expr.body else {
        panic!("expected binary application in {source}");
    };
    let ExprBody::App(operator, left) = &partial.body else {
        panic!("expected partial application in {source}");
    };
    assert_span(source, partial, (0, 0), "");
    (operator, left, right)
}

#[test]
fn unary_operator_spans_cover_the_token_and_operand_separately() {
    for (source, token, operand) in [("-  x", "-", "x"), ("!  true", "!", "true")] {
        let expr = test_support::parse_expr(source).unwrap();
        let ExprBody::App(operator, argument) = &expr.body else {
            panic!("expected unary application in {source}");
        };
        assert!(matches!(&operator.body, ExprBody::Var(name) if test_support::offsets(name.span) == (0, 1)));
        assert_span(source, &expr, (0, source.len()), source);
        assert_span(source, operator, (0, 1), token);
        assert_span(source, argument, (3, source.len()), operand);
    }
}

#[test]
fn binary_operator_spans_cover_each_written_operator_form() {
    for (source, operator_text, range) in [
        ("x && y", "&&", (2, 4)),
        ("x <= y", "<=", (2, 4)),
        ("x + y", "+", (2, 3)),
        ("x - y", "-", (2, 3)),
        ("x * y", "*", (2, 3)),
        ("x / y", "/", (2, 3)),
        ("x `f` y", "f", (3, 4)),
        ("x `m::f` y", "m::f", (3, 7)),
        ("x %% y", "%%", (2, 4)),
        ("x <| y", "<|", (2, 4)),
        ("x |> y", "|>", (2, 4)),
        ("x >> y", ">>", (2, 4)),
        ("x << y", "<<", (2, 4)),
    ] {
        let expr = test_support::parse_expr(source).unwrap();
        let (operator, left, right) = binary_operands(source, &expr);
        assert_span(source, &expr, (0, source.len()), source);
        assert_span(source, left, (0, 1), "x");
        assert_span(source, operator, range, operator_text);
        assert!(matches!(&operator.body, ExprBody::Var(name) if test_support::offsets(name.span) == range));
        assert_span(source, right, (source.len() - 1, source.len()), "y");
    }
}

#[test]
fn nested_operator_spans_follow_associativity_and_precedence() {
    let source = "x + y - z * w";
    let expr = test_support::parse_expr(source).unwrap();
    let (minus, sum, product) = binary_operands(source, &expr);
    assert_span(source, &expr, (0, 13), source);
    assert_span(source, sum, (0, 5), "x + y");
    assert_span(source, minus, (6, 7), "-");
    assert_span(source, product, (8, 13), "z * w");

    let (plus, x, y) = binary_operands(source, sum);
    assert_span(source, x, (0, 1), "x");
    assert_span(source, plus, (2, 3), "+");
    assert_span(source, y, (4, 5), "y");

    let (times, z, w) = binary_operands(source, product);
    assert_span(source, z, (8, 9), "z");
    assert_span(source, times, (10, 11), "*");
    assert_span(source, w, (12, 13), "w");
}

#[test]
fn operator_spans_in_annotated_group_keep_application_and_utf8_offsets() {
    let source = "λz. ((f /* c */ z + y) : Int)";
    let lambda = test_support::parse_expr(source).unwrap();
    let ExprBody::Abs(_, binary) = &lambda.body else {
        panic!("expected lambda");
    };
    let (operator, left, right) = binary_operands(source, binary);
    let ExprBody::App(function, argument) = &left.body else {
        panic!("expected ordinary application");
    };
    assert!(binary.ty_annotated.is_some());
    assert_span(source, &lambda, (0, 30), source);
    assert_span(source, binary, (5, 30), "((f /* c */ z + y) : Int)");
    assert_span(source, left, (7, 18), "f /* c */ z");
    assert_span(source, function, (7, 8), "f");
    assert_span(source, argument, (17, 18), "z");
    assert_span(source, operator, (19, 20), "+");
    assert_span(source, right, (21, 22), "y");
}

#[test]
fn section_spans_cover_only_the_written_parts_and_the_whole_section() {
    for (source, operator_text, operator_span, operand_span, operand_on_left) in [
        ("|(x + _)", "+", (4, 5), (2, 3), true),
        ("|(_ + x)", "+", (4, 5), (6, 7), false),
        ("|(x `f`)", "f", (5, 6), (2, 3), true),
        ("|(`f` x)", "f", (3, 4), (6, 7), false),
        ("#(x +)", "+", (4, 5), (2, 3), true),
        ("#(+ x)", "+", (2, 3), (4, 5), false),
        ("#(x `f` _)", "f", (5, 6), (2, 3), true),
        ("#(_ `f` x)", "f", (5, 6), (8, 9), false),
    ] {
        let section = test_support::parse_expr(source).unwrap();
        let ExprBody::Abs(parameter, body) = &section.body else {
            panic!("expected section abstraction in {source}");
        };
        let (operator, left, right) = binary_operands(source, body);
        let (written, synthetic) = if operand_on_left { (left, right) } else { (right, left) };
        assert!(matches!(&synthetic.body, ExprBody::Var(name) if name.span == None));
        assert!(matches!(&parameter.body, phox::syntax::ast::PatBody::Var(name) if name.span == None));
        assert_span(source, &section, (0, source.len()), source);
        assert_span(source, body, (0, 0), "");
        assert_span(source, operator, operator_span, operator_text);
        assert_span(source, written, operand_span, "x");
        assert_span(source, synthetic, (0, 0), "");
    }
}

#[test]
fn application_spans_cover_each_left_associative_step() {
    let source = "f x y";
    let outer = test_support::parse_expr(source).unwrap();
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
    let lambda = test_support::parse_expr(source).unwrap();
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
    let annotated = &arms[0].expr;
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
        let block = test_support::parse_expr(source).unwrap();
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
    assert_eq!(test_support::check_expr_type("()").unwrap(), Type::unit());
}

#[test]
fn test_lit_true() {
    assert_eq!(test_support::check_expr_type("true").unwrap(), Type::bool_());
}

#[test]
fn test_lit_false() {
    assert_eq!(test_support::check_expr_type("false").unwrap(), Type::bool_());
}

#[test]
fn test_lit_int() {
    assert_eq!(test_support::check_expr_type("123").unwrap(), Type::int());
}

#[test]
fn test_simple_let() {
    assert_eq!(test_support::check_expr_type("{ let x = 5 ; x + 1 }").unwrap(), Type::int());
}

#[test]
fn test_var() {
    let err = test_support::check_expr_type("foo").unwrap_err();
    assert!(matches!(err.kind(), phox::api::SubmissionErrorKind::Compile(phox::error::Error::UnboundVariable(_))), "{err}");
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
    use phox::syntax::ast::{TypeAnnotation, TypeAnnotationBody};

    let mut engine = test_support::engine();
    for depth in 0..=4 {
        let group = |source| format!("{}{source}{}", "(".repeat(depth), ")".repeat(depth));
        let valid = group("1 : Int");
        let expr = test_support::parse_expr(&valid).unwrap();
        let Some(TypeAnnotation { body: TypeAnnotationBody::Raw(annotation), .. }) = expr.ty_annotated else {
            panic!("expected raw annotation");
        };
        let phox::syntax::ast::RawTypeBody::ConName(mut expected_name) = test_support::parse_type("Int").unwrap().body else {
            panic!("expected type constructor");
        };
        expected_name.span = annotation.span;
        assert_eq!(test_support::offsets(expected_name.span), (depth + 4, depth + 7));
        assert_eq!(annotation.body, phox::syntax::ast::RawTypeBody::ConName(expected_name));
        assert_eq!(test_support::offsets(annotation.span), (depth + 4, depth + 7));
        assert_eq!(test_support::offsets(expr.span), (0, valid.len()));
        assert_eq!(engine.run(&valid).unwrap().0.to_string(), "1");

        let invalid = group("1 : Bool");
        let expr = test_support::parse_expr(&invalid).unwrap();
        let Some(TypeAnnotation { body: TypeAnnotationBody::Raw(annotation), .. }) = expr.ty_annotated else {
            panic!("expected raw annotation");
        };
        let phox::syntax::ast::RawTypeBody::ConName(mut expected_name) = test_support::parse_type("Bool").unwrap().body else {
            panic!("expected type constructor");
        };
        expected_name.span = annotation.span;
        assert_eq!(test_support::offsets(expected_name.span), (depth + 4, depth + 8));
        assert_eq!(annotation.body, phox::syntax::ast::RawTypeBody::ConName(expected_name));
        assert_eq!(test_support::offsets(annotation.span), (depth + 4, depth + 8));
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
        assert_eq!(test_support::parse_expr(source).unwrap_err().to_string(), expected);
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
        let expr = test_support::parse_expr_in(&mut engine, source).unwrap();
        assert_eq!(engine.infer_expr_scheme(&expr).unwrap().pretty(), "Int -> Int");
        let program = format!("let {name} = {source}; {name} 21");
        assert_eq!(engine.run(&program).unwrap().0.to_string(), "42");
    }
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
