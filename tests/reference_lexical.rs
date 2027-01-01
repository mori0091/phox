use phox::api::{DeclarationIndex, DeclarationNamespace as Ns, ImportIndex};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{lookup, resolve_expression, ReferenceLookup, ResolutionError};
use phox::syntax::ast::{Expr, ExprBody, Item, ItemBody, MatchArm, NameOccurrence, Pat, PatBody, PatField, PatRest, PatRestBody, Stmt};

fn root() -> Path {
    Path::absolute(vec!["__main__"])
}

fn resolve_local(expr: &Expr) -> Expr {
    resolve_expression(
        &DeclarationIndex::default(),
        &ImportIndex::default(),
        &root(),
        expr,
    )
    .unwrap()
}

fn var(name: &str) -> Expr {
    Expr::unresolved_var(name)
}

// Inspect references in the resolved tree. Binding patterns are checked separately.
fn symbols(expr: &Expr) -> Vec<Symbol> {
    fn visit(expr: &Expr, out: &mut Vec<Symbol>) {
        match &expr.body {
            ExprBody::Var(s) => out.push(s.value.clone()),
            ExprBody::Abs(_, body) => visit(body, out),
            ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
                visit(a, out);
                visit(b, out);
            }
            ExprBody::If(a, b, c) => {
                visit(a, out);
                visit(b, out);
                visit(c, out);
            }
            ExprBody::Match(value, arms) => {
                visit(value, out);
                for arm in arms {
                    visit(&arm.expr, out);
                }
            }
            ExprBody::Block(items) => {
                for item in items {
                    match &item.body {
                        ItemBody::Stmt(Stmt::Let(_, e) | Stmt::LetRec(_, e)) => visit(e, out),
                        ItemBody::Expr(e) => visit(e, out),
                        ItemBody::Decl(_) => panic!("unexpected declaration"),
                    }
                }
            }
            ExprBody::Tuple(es) | ExprBody::Array(es) => {
                for e in es {
                    visit(e, out);
                }
            }
            ExprBody::Record(fields) => {
                for field in fields {
                    visit(&field.value, out);
                }
            }
            ExprBody::TupleAccess(e, _) | ExprBody::FieldAccess(e, _) => visit(e, out),
            _ => {}
        }
    }
    let mut out = Vec::new();
    visit(expr, &mut out);
    out
}

#[test]
fn shadowing_closures_and_nonrecursive_initializers() {
    let expr = Expr::abs(
        Pat::unresolved_var("x"),
        Expr::block(vec![
            Item::stmt(Stmt::Let(Pat::unresolved_var("x"), Box::new(var("x")))),
            Item::expr(Expr::abs(
                Pat::unresolved_var("y"),
                Expr::tuple(vec![var("x"), var("y")]),
            )),
        ]),
    );
    assert_eq!(
        symbols(&resolve_local(&expr)),
        vec![Symbol::local("x"), Symbol::local("x"), Symbol::local("y")]
    );
}

#[test]
fn recursive_binding_is_visible_in_initializer_and_afterward() {
    let expr = Expr::block(vec![
        Item::stmt(Stmt::LetRec(
            Pat::unresolved_var("f"),
            Box::new(Expr::abs(
                Pat::unresolved_var("x"),
                Expr::app(var("f"), var("x")),
            )),
        )),
        Item::expr(var("f")),
    ]);
    assert_eq!(
        symbols(&resolve_local(&expr)),
        vec![Symbol::local("f"), Symbol::local("x"), Symbol::local("f")]
    );
    let nonrecursive = Expr::block(vec![Item::stmt(Stmt::Let(
        Pat::unresolved_var("f"),
        Box::new(var("f")),
    ))]);
    assert!(matches!(
        resolve_expression(
            &DeclarationIndex::default(),
            &ImportIndex::default(),
            &root(),
            &nonrecursive
        ),
        Err(ResolutionError::Unknown(_))
    ));
}

#[test]
fn match_arms_and_nested_blocks_do_not_leak_bindings() {
    let expr = Expr::abs(
        Pat::unresolved_var("x"),
        Expr::match_(
            var("x"),
            vec![
                MatchArm::new(
                    Pat::unresolved_var("a"),
                    Expr::block(vec![
                        Item::stmt(Stmt::Let(Pat::unresolved_var("x"), Box::new(var("a")))),
                        Item::expr(var("x")),
                    ]),
                ),
                MatchArm::new(
                    Pat::unresolved_var("b"),
                    Expr::tuple(vec![var("x"), var("b")]),
                ),
            ],
        ),
    );
    assert_eq!(
        symbols(&resolve_local(&expr)),
        ["x", "a", "x", "x", "b"].map(Symbol::local)
    );
    let leaking = Expr::match_(
        Expr::unit(),
        vec![
            MatchArm::new(Pat::unresolved_var("a"), var("a")),
            MatchArm::new(Pat::pat(PatBody::Wildcard), var("a")),
        ],
    );
    assert!(matches!(
        resolve_expression(
            &DeclarationIndex::default(),
            &ImportIndex::default(),
            &root(),
            &leaking
        ),
        Err(ResolutionError::Unknown(_))
    ));
}

fn assert_pattern_span(source: &str, span: Option<phox::source::SourceSpan>, start: usize, text: &str) {
    let span = test_support::offsets(span);
    assert_eq!(span, (start, start + text.len()));
    assert_eq!(&source[span.0..span.1], text);
}

#[test]
fn atomic_and_array_pattern_spans_exclude_surrounding_trivia() {
    let prefix = "let /* lead */ ";
    for syntax in ["_", "()", "true", "false", "42", "1u8", "2u16", "3u32", "4u64",
                   "name", "Leaf", "::m::Leaf", "((name))", "@{}",
                   "@[]", "@[ ]", "@[x, y]", "@[x, y,]", "@[tail..]", "@[..]"] {
        let source = format!("{prefix}{syntax} /* tail */ = ();");
        let items = test_support::parse_items(&source).unwrap();
        let ItemBody::Stmt(Stmt::Let(pattern, _)) = &items[0].body else {
            panic!("expected let for {syntax}");
        };
        assert_pattern_span(&source, pattern.span, 15, syntax);
        if let PatBody::Array(elements, rest) = &pattern.body {
            if syntax.starts_with("@[x") {
                assert_eq!(elements.len(), 2);
                assert_pattern_span(&source, elements[0].span, 17, "x");
                assert_pattern_span(&source, elements[1].span, 20, "y");
                assert!(rest.is_none());
            } else {
                assert!(elements.is_empty());
                match (syntax, rest) {
                    ("@[tail..]", Some(rest)) => {
                        assert!(matches!(&rest.body, PatRestBody::Named(_)));
                        assert_pattern_span(&source, rest.span, 17, "tail..");
                    }
                    ("@[..]", Some(rest)) => {
                        assert_eq!(rest.body, PatRestBody::Any);
                        assert_pattern_span(&source, rest.span, 17, "..");
                    }
                    ("@[]" | "@[ ]", None) => {}
                    _ => panic!("unexpected rest in {syntax}"),
                }
            }
        }
    }
}

#[test]
fn nested_pattern_spans_include_delimiters_and_internal_comments() {
    let tuple = "(::m::Node /* gap */ Leaf (Leaf x), @{ field = (y), short }, @[z, tail /* rest */ ..], 'é')";
    let source = format!("let /* lead */ {tuple} /* tail */ = ();");
    let items = test_support::parse_items(&source).unwrap();
    let ItemBody::Stmt(Stmt::Let(pattern, _)) = &items[0].body else {
        panic!("expected let");
    };
    assert_pattern_span(&source, pattern.span, 15, tuple);
    let PatBody::Tuple(parts) = &pattern.body else {
        panic!("expected tuple");
    };
    let [constructor, record, array, unicode] = parts.as_slice() else {
        panic!("expected four elements");
    };
    assert_pattern_span(&source, constructor.span, 16, "::m::Node /* gap */ Leaf (Leaf x)");
    let PatBody::Con(name, arguments) = &constructor.body else {
        panic!("expected constructor");
    };
    assert_pattern_span(&source, name.span, 16, "::m::Node");
    let [leaf, grouped] = arguments.as_slice() else {
        panic!("expected both constructor arguments");
    };
    assert_pattern_span(&source, leaf.span, 36, "Leaf");
    assert_pattern_span(&source, grouped.span, 41, "(Leaf x)");
    let PatBody::Con(name, children) = &grouped.body else {
        panic!("expected grouped constructor");
    };
    assert_pattern_span(&source, name.span, 42, "Leaf");
    assert_pattern_span(&source, children[0].span, 47, "x");

    assert_pattern_span(&source, record.span, 51, "@{ field = (y), short }");
    let PatBody::Record(fields) = &record.body else {
        panic!("expected record");
    };
    assert_pattern_span(&source, fields[0].pat.span, 62, "(y)");
    assert_pattern_span(&source, fields[1].pat.span, 67, "short");
    assert!(matches!(&fields[1].pat.body, PatBody::Var(name) if name.value == Symbol::unresolved("short") && name.span == fields[1].name_span));

    assert_pattern_span(&source, array.span, 76, "@[z, tail /* rest */ ..]");
    let PatBody::Array(elements, Some(rest)) = &array.body else {
        panic!("expected array with named rest");
    };
    assert_pattern_span(&source, elements[0].span, 78, "z");
    assert_pattern_span(&source, rest.span, 81, "tail /* rest */ ..");
    let PatRestBody::Named(name) = &rest.body else { panic!("expected named rest") };
    assert_pattern_span(&source, name.span, 81, "tail");

    assert_pattern_span(&source, unicode.span, 102, "'é'");
    let PatBody::Con(name, children) = &unicode.body else {
        panic!("expected Unicode character expansion");
    };
    assert_eq!(name.span, None);
    assert_eq!(children.len(), 1);
    assert_eq!(children[0].span, None);
    assert!(matches!(children[0].body, PatBody::Lit(_)));
}

#[test]
fn spans_are_set_in_top_level_and_local_pattern_sites() {
    use phox::syntax::ast::Decl;

    let source = "let _ = (); let rec f = λx. x; *let p! = proc(a, _) { let v = a; let rec go = λn. n; match (v) { b => b, _ => () } };";
    let items = test_support::parse_items(source).unwrap();
    let ItemBody::Stmt(Stmt::Let(pattern, _)) = &items[0].body else {
        panic!("expected top-level let");
    };
    assert_eq!(items[0].span.unwrap().range().start(), 0);
    assert_pattern_span(source, pattern.span, 4, "_");
    let ItemBody::Stmt(Stmt::LetRec(pattern, expr)) = &items[1].body else {
        panic!("expected top-level let rec");
    };
    assert_pattern_span(source, pattern.span, 20, "f");
    let ExprBody::Abs(param, _) = &expr.body else {
        panic!("expected lambda");
    };
    assert_pattern_span(source, param.span, 26, "x");

    let ItemBody::Decl(Decl::RawStarlet(decl)) = &items[2].body else {
        panic!("expected procedure declaration");
    };
    let ExprBody::Proc(params, body) = &decl.expr.body else {
        panic!("expected procedure");
    };
    assert_pattern_span(source, params[0].span, 47, "a");
    assert_pattern_span(source, params[1].span, 50, "_");
    let ExprBody::Block(locals) = &body.body else {
        panic!("expected body block");
    };
    let ItemBody::Stmt(Stmt::Let(pattern, _)) = &locals[0].body else {
        panic!("expected local let");
    };
    assert_pattern_span(source, pattern.span, 59, "v");
    let ItemBody::Stmt(Stmt::LetRec(pattern, expr)) = &locals[1].body else {
        panic!("expected local let rec");
    };
    assert_pattern_span(source, pattern.span, 74, "go");
    let ExprBody::Abs(param, _) = &expr.body else {
        panic!("expected local lambda");
    };
    assert_pattern_span(source, param.span, 81, "n");
    let ItemBody::Expr(expr) = &locals[2].body else {
        panic!("expected trailing expression");
    };
    let ExprBody::Match(_, arms) = &expr.body else {
        panic!("expected match");
    };
    assert_eq!(arms.len(), 2);
    assert_pattern_span(source, arms[0].pat.span, 99, "b");
    assert_pattern_span(source, arms[1].pat.span, 107, "_");
}

#[test]
fn parsed_pattern_spans_survive_compilation_without_changing_results() {
    use phox::api::DEFAULT_USER_ROOT_MODULE_NAME;

    fn function_pattern(item: &mut Item) -> &mut Pat {
        let ItemBody::Expr(call) = &mut item.body else {
            panic!("expected expression");
        };
        let ExprBody::App(function, _) = &mut call.body else {
            panic!("expected application");
        };
        let ExprBody::Abs(pattern, _) = &mut function.body else {
            panic!("expected lambda");
        };
        pattern
    }

    let source = "(λ(a, @[b, tail..], @[..]). tail) (1, @[2, 3], @[4])";
    let mut engine = test_support::engine();
    let mut located = test_support::parse_in(&mut engine, source).unwrap();
    let mut unlocated = located.clone();
    let pattern = function_pattern(&mut unlocated[0]);
    pattern.span = None;
    let PatBody::Tuple(parts) = &mut pattern.body else {
        panic!("expected tuple pattern");
    };
    for part in parts {
        part.span = None;
        if let PatBody::Array(elements, Some(rest)) = &mut part.body {
            rest.span = None;
            for child in elements {
                child.span = None;
            }
        }
    }

    assert_eq!(Pat::local_var("generated").span, None);
    assert_eq!(Pat::pat(PatBody::Wildcard).span, None);
    assert_eq!(PatRest::rest(PatRestBody::Any).span, None);
    assert_ne!(located, unlocated);
    assert_eq!(format!("{located:?}"), format!("{unlocated:?}"));
    assert_eq!(located[0].to_string(), unlocated[0].to_string());

    let parsed = function_pattern(&mut located[0]).clone();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let (plain_value, plain_type) = engine.run_items(&root, &mut unlocated).unwrap();
    let (value, ty) = engine.run_items(&root, &mut located).unwrap();
    assert_eq!(value.to_string(), "@[3]");
    assert_eq!(value.to_string(), plain_value.to_string());
    assert_eq!(ty, plain_type);

    let pattern = function_pattern(&mut located[0]);
    assert_eq!(pattern.span, parsed.span);
    assert_pattern_span(source, pattern.span, 3, "(a, @[b, tail..], @[..])");
    let (PatBody::Tuple(parts), PatBody::Tuple(parsed_parts)) = (&pattern.body, &parsed.body) else {
        panic!("expected tuple patterns");
    };
    for (compiled, parsed) in parts.iter().zip(parsed_parts) {
        assert_eq!(compiled.span, parsed.span);
    }
    assert_pattern_span(source, parts[1].span, 7, "@[b, tail..]");
    let (PatBody::Array(children, Some(rest)), PatBody::Array(parsed_children, Some(parsed_rest))) =
        (&parts[1].body, &parsed_parts[1].body) else {
            panic!("expected named rest patterns");
        };
    assert_eq!(children[0].span, parsed_children[0].span);
    assert_pattern_span(source, children[0].span, 9, "b");
    assert!(matches!(&children[0].body, PatBody::Var(name) if name.value == Symbol::local("b")));
    assert_eq!(rest.span, parsed_rest.span);
    assert_pattern_span(source, rest.span, 12, "tail..");
    assert!(matches!(&rest.body, PatRestBody::Named(name) if name.value == Symbol::local("tail")));
}

#[test]
fn destructuring_and_repeated_pattern_names() {
    let pat = Pat::pat(PatBody::Tuple(vec![
        Pat::pat(PatBody::Record(vec![PatField::new("field".into(), Pat::unresolved_var("a"))])),
        Pat::pat(PatBody::Array(
            vec![Pat::unresolved_var("b")],
            Some(PatRest::rest(PatRestBody::Named(NameOccurrence::new(Symbol::unresolved("tail"))))),
        )),
    ]));
    let result = resolve_local(&Expr::abs(pat, Expr::tuple(vec![var("a"), var("tail")])));
    let ExprBody::Abs(Pat { body: PatBody::Tuple(parts), .. }, _) = &result.body else {
        panic!("expected tuple pattern")
    };
    assert_eq!(
        parts[0],
        Pat::pat(PatBody::Record(vec![PatField::new("field".into(), Pat::local_var("a"))]))
    );
    assert_eq!(
        parts[1],
        Pat::pat(PatBody::Array(
            vec![Pat::local_var("b")],
            Some(PatRest::rest(PatRestBody::Named(NameOccurrence::new(Symbol::local("tail")))))
        ))
    );
    assert_eq!(symbols(&result), ["a", "tail"].map(Symbol::local));
}

#[test]
fn rejects_repeated_bindings_per_pattern_but_allows_shadowing() {
    for source in [
        r"(\(x, x). x) (1, 2)",
        r"{ let (x, x) = (1, 2); x }",
        r"match ((1, 2)) { (x, x) => x }",
        r"\(x, (y, x)). x",
        r"{ let @[x, x..] = @[1, 2]; x }",
    ] {
        let expr = test_support::parse_expr(source).unwrap();
        assert_eq!(
            resolve_expression(&DeclarationIndex::default(), &ImportIndex::default(), &root(), &expr),
            Err(ResolutionError::DuplicateBinding("x".into())),
            "{source}"
        );
    }
    let expr = test_support::parse_expr(r"\x. { let (x, y) = (x, x); x }").unwrap();
    resolve_local(&expr);
}

#[test]
fn globals_constructors_methods_and_shadowing() {
    let mut engine = test_support::engine();
    let _ = engine.run(
        r#"
        type Boxed a = Boxed a;
        mod provider { type Wrap a = Wrap a; let exported = 1; };
        use provider as p;
        let value = 1;
        trait One a { shared : a -> a; };
        trait Two a { shared : a -> Bool; };
        let common = 2;
        trait Three a { common : a -> a; };
        mod distinct { *let choice = \x. x; };
        mod consumer { use ::__main__::distinct::choice as different; let different = 3; };
        *let choose = \x. x + 1;
        *let choose = \x. if (x) false else true;
        0
    "#,
    );
    let resolve = |expr: &Expr| {
        resolve_expression(
            engine.declaration_index(),
            engine.import_index(),
            &root(),
            expr,
        )
    };
    let pat = Pat::unresolved_con("Boxed", vec![Pat::unresolved_var("value")]);
    let result = resolve(&Expr::abs(
        pat,
        Expr::tuple(vec![var("value"), var("shared"), var("choose")]),
    ))
    .unwrap();
    let refs = symbols(&result);
    assert_eq!(refs[0], Symbol::local("value"));
    let Symbol::WithCandidates {
        symbol,
        declarations,
    } = &refs[1]
    else {
        panic!("expected method candidates")
    };
    assert_eq!(**symbol, Symbol::Method("shared".into()));
    assert_eq!(declarations.len(), 2);
    assert!(
        matches!(&refs[2], Symbol::WithCandidates { symbol, declarations }
        if matches!(**symbol, Symbol::Unique(_)) && declarations.len() == 2)
    );
    let result = resolve(&Expr::block(vec![
        Item::stmt(Stmt::Let(
            Pat::unresolved_var("value"),
            Box::new(var("value")),
        )),
        Item::expr(var("value")),
    ]))
    .unwrap();
    let refs = symbols(&result);
    assert!(matches!(refs[0], Symbol::Unique(_)));
    assert_eq!(refs[1], Symbol::local("value"));
    assert!(matches!(
        resolve(&Expr::abs(
            Pat::unresolved_con("Missing", vec![]),
            Expr::unit()
        )),
        Err(ResolutionError::Unknown(_))
    ));
    let qualified = Expr::abs(
        Pat::unresolved_qcon(
            Path::relative(vec!["p", "Wrap"]),
            vec![Pat::unresolved_var("x")],
        ),
        Expr::unresolved_qvar(Path::relative(vec!["p", "exported"])),
    );
    let result = resolve(&qualified).unwrap();
    let ExprBody::Abs(Pat { body: PatBody::Con(NameOccurrence { value: Symbol::Unique(_), .. }, _), .. }, _) = result.body else {
        panic!("expected resolved constructor")
    };
    assert!(matches!(symbols(&result)[0], Symbol::Unique(_)));
    let result = resolve(&var("common")).unwrap();
    assert!(matches!(symbols(&result)[0], Symbol::Unique(_)));
    assert!(matches!(
        resolve_expression(
            engine.declaration_index(),
            engine.import_index(),
            &Path::absolute(vec!["__main__", "consumer"]),
            &var("different"),
        ),
        Err(ResolutionError::NamespaceOverlap(_, ids)) if ids.len() == 2
    ));

    // A global value and a Starlet with the same canonical symbol use the
    // Starlet candidate under the established namespace rule.
    let _ = engine.run("let mixed = 1; *let mixed = \\x. x; 0");
    let result = resolve_expression(
        engine.declaration_index(),
        engine.import_index(),
        &root(),
        &var("mixed"),
    )
    .unwrap();
    let Symbol::WithCandidates { declarations, .. } = &symbols(&result)[0] else {
        panic!("expected Starlet")
    };
    assert!(declarations
        .iter()
        .all(|id| engine.declaration_index().get(id).unwrap().namespace == Ns::Starlet));
    assert!(matches!(
        lookup(
            engine.declaration_index(),
            engine.import_index(),
            &root(),
            "mixed",
            Ns::Value
        ),
        ReferenceLookup::Declaration(_)
    ));
}

#[test]
fn parsed_annotations_and_explicit_locals() {
    let expr = test_support::parse_expr(r"\x. { let y = (x : Int); \x. (y, x) }").unwrap();
    assert_eq!(
        symbols(&resolve_local(&expr)),
        ["x", "y", "x"].map(Symbol::local)
    );
    let expr = Expr::abs(Pat::local_var("x"), Expr::local_var("x"));
    assert_eq!(symbols(&resolve_local(&expr)), vec![Symbol::local("x")]);
    assert!(matches!(
        resolve_expression(
            &DeclarationIndex::default(),
            &ImportIndex::default(),
            &root(),
            &Expr::local_var("x")
        ),
        Err(ResolutionError::Unknown(_))
    ));
}

#[test]
fn public_expression_api_resolves_raw_names_types_and_patterns() {

    use phox::syntax::ast::{RawTraitHead, RawType, RawTypeBody, TypeAnnotation, TypeAnnotationBody};

    let mut annotation = Expr::int(1);
    annotation.ty_annotated = Some(TypeAnnotation::new(TypeAnnotationBody::Raw(RawType::new(RawTypeBody::ConName(NameOccurrence::new(
        Symbol::unresolved("MissingTypeE6d"),
    ))))));
    let mut engine = test_support::engine();
    let cases = [
        (Expr::unresolved_var("missing_e6d"), "missing_e6d"),
        (annotation, "MissingTypeE6d"),
        (Expr::raw_trait_record(RawTraitHead::new(Symbol::unresolved("MissingTraitE6d"), vec![])), "MissingTraitE6d"),
        (Expr::con(Symbol::unresolved("MissingConE6d"), vec![]), "MissingConE6d"),
        (Expr::match_(Expr::int(1), vec![MatchArm::new(
            Pat::unresolved_con("MissingConE6d", vec![]), Expr::int(2),
        )]), "MissingConE6d"),
        (Expr::expr(ExprBody::Block(test_support::parse_in(&mut engine, "type BadE6d = BadE6d;").unwrap())),
            "UnsupportedBlockDeclaration"),
    ];
    for (expr, expected) in cases {
        let error = engine.infer_expr_scheme(&expr).unwrap_err().to_string();
        assert!(error.contains(expected), "{expected}: {error}");
    }
}

#[test]
fn declaration_bodies_reject_unknown_references() {
    for source in [
        "*let bad_e6d = missing_e6d; 0",
        r"trait ScopeE6d a { member_e6d : a -> a; };
          impl ScopeE6d Int { member_e6d = \x. missing_e6d; }; 0",
    ] {
        let mut engine = test_support::engine();
        let error = engine.run(source).unwrap_err().to_string();
        assert!(error.contains("missing_e6d"), "{error}");
    }
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}

#[test]
fn expression_names_exclude_grouping_and_type_annotation() {
    for (source, expected, span, path) in [
        ("/* é */ (foo)", "foo", (10, 13), Path::relative(vec!["foo"])),
        ("/* é */ (::m::foo : Int)", "::m::foo", (10, 18), Path::absolute(vec!["m", "foo"])),
        ("/* é */ (m::(+))", "m::(+)", (10, 16), Path::relative(vec!["m", "+"])),
    ] {
        let expr = test_support::parse_expr(source).unwrap();
        let ExprBody::Var(name) = &expr.body else { panic!("expected name") };
        assert_eq!(test_support::offsets(expr.span), (9, source.len()));
        assert_eq!(test_support::offsets(name.span), span);
        assert_eq!(&source[span.0..span.1], expected);
        assert_eq!(name.value, Symbol::Unresolved(path));
        let mut relocated = expr.clone();
        let ExprBody::Var(relocated_name) = &mut relocated.body else { unreachable!() };
        relocated_name.span = None;
        assert_ne!(expr, relocated);
        assert_eq!(expr.to_string(), relocated.to_string());
        assert_eq!(format!("{expr:?}"), format!("{relocated:?}"));
    }
}
