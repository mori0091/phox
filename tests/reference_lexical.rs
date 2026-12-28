use phox::api::{
    parse_expr, DeclarationIndex, DeclarationNamespace as Ns, ImportIndex,
};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{lookup, resolve_expression, ReferenceLookup, ResolutionError};
use phox::syntax::ast::{Expr, ExprBody, Item, ItemBody, Pat, PatBody, PatRest, PatRestBody, Stmt};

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
            ExprBody::Var(s) => out.push(s.clone()),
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
                for (_, body) in arms {
                    visit(body, out);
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
                for (_, e) in fields {
                    visit(e, out);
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
                (
                    Pat::unresolved_var("a"),
                    Expr::block(vec![
                        Item::stmt(Stmt::Let(Pat::unresolved_var("x"), Box::new(var("a")))),
                        Item::expr(var("x")),
                    ]),
                ),
                (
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
            (Pat::unresolved_var("a"), var("a")),
            (Pat::pat(PatBody::Wildcard), var("a")),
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

#[test]
fn pattern_headers_start_unset_and_preserve_ranges_through_compilation() {
    use phox::api::{parse_items, DEFAULT_USER_ROOT_MODULE_NAME};

    let source = "(λ(a, @[b, tail..], @[..]). tail) (1, @[2, 3], @[4])";
    let mut located = parse_items(source).unwrap();
    let unlocated = located.clone();
    let ItemBody::Expr(call) = &mut located[0].body else {
        panic!("expected expression");
    };
    let ExprBody::App(function, _) = &mut call.body else {
        panic!("expected application");
    };
    let ExprBody::Abs(pattern, _) = &mut function.body else {
        panic!("expected lambda");
    };
    assert_eq!(pattern.span, (0, 0));
    let PatBody::Tuple(parts) = &mut pattern.body else {
        panic!("expected tuple pattern");
    };
    assert_eq!(parts.len(), 3);
    assert!(parts.iter().all(|part| part.span == (0, 0)));
    let PatBody::Array(children, Some(rest)) = &mut parts[1].body else {
        panic!("expected an array pattern with a named rest");
    };
    assert_eq!(children.len(), 1);
    assert_eq!(children[0].span, (0, 0));
    assert_eq!(rest.span, (0, 0));
    assert_eq!(rest.body, PatRestBody::Named(Symbol::unresolved("tail")));
    rest.span = (12, 18);
    children[0].span = (9, 10);
    parts[1].span = (7, 19);
    let PatBody::Array(_, Some(any)) = &parts[2].body else {
        panic!("expected an array pattern with an anonymous rest");
    };
    assert_eq!(any.body, PatRestBody::Any);
    assert_eq!(any.span, (0, 0));
    pattern.span = (3, 27);

    assert_eq!(Pat::local_var("generated").span, (0, 0));
    assert_eq!(Pat::pat(PatBody::Wildcard).span, (0, 0));
    assert_eq!(PatRest::rest(PatRestBody::Any).span, (0, 0));
    assert_ne!(located, unlocated);
    assert_eq!(format!("{located:?}"), format!("{unlocated:?}"));
    assert_eq!(located[0].to_string(), unlocated[0].to_string());

    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let (plain_value, plain_type) = engine.run_items(&root, &mut unlocated.clone()).unwrap();
    let (value, ty) = engine.run_items(&root, &mut located).unwrap();
    assert_eq!(value.to_string(), "@[3]");
    assert_eq!(value.to_string(), plain_value.to_string());
    assert_eq!(ty, plain_type);
    let ItemBody::Expr(call) = &located[0].body else {
        panic!("expected compiled expression");
    };
    let ExprBody::App(function, _) = &call.body else {
        panic!("expected compiled application");
    };
    let ExprBody::Abs(pattern, _) = &function.body else {
        panic!("expected compiled lambda");
    };
    assert_eq!(pattern.span, (3, 27));
    let PatBody::Tuple(parts) = &pattern.body else {
        panic!("expected compiled tuple pattern");
    };
    assert_eq!(parts[1].span, (7, 19));
    let PatBody::Array(children, Some(rest)) = &parts[1].body else {
        panic!("expected compiled array pattern with a named rest");
    };
    assert_eq!(children[0].span, (9, 10));
    assert_eq!(children[0].body, PatBody::Var(Symbol::local("b")));
    assert_eq!(rest.span, (12, 18));
    assert_eq!(rest.body, PatRestBody::Named(Symbol::local("tail")));
}

#[test]
fn destructuring_and_repeated_pattern_names() {
    let pat = Pat::pat(PatBody::Tuple(vec![
        Pat::pat(PatBody::Record(vec![("field".into(), Pat::unresolved_var("a"))])),
        Pat::pat(PatBody::Array(
            vec![Pat::unresolved_var("b")],
            Some(PatRest::rest(PatRestBody::Named(Symbol::unresolved("tail")))),
        )),
    ]));
    let result = resolve_local(&Expr::abs(pat, Expr::tuple(vec![var("a"), var("tail")])));
    let ExprBody::Abs(Pat { body: PatBody::Tuple(parts), .. }, _) = &result.body else {
        panic!("expected tuple pattern")
    };
    assert_eq!(
        parts[0],
        Pat::pat(PatBody::Record(vec![("field".into(), Pat::local_var("a"))]))
    );
    assert_eq!(
        parts[1],
        Pat::pat(PatBody::Array(
            vec![Pat::local_var("b")],
            Some(PatRest::rest(PatRestBody::Named(Symbol::local("tail"))))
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
        let expr = phox::api::parse_expr(source).unwrap();
        assert_eq!(
            resolve_expression(&DeclarationIndex::default(), &ImportIndex::default(), &root(), &expr),
            Err(ResolutionError::DuplicateBinding("x".into())),
            "{source}"
        );
    }
    let expr = phox::api::parse_expr(r"\x. { let (x, y) = (x, x); x }").unwrap();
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
    let ExprBody::Abs(Pat { body: PatBody::Con(Symbol::Unique(_), _), .. }, _) = result.body else {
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
    let expr = parse_expr(r"\x. { let y = (x : Int); \x. (y, x) }").unwrap();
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
    use phox::api::parse_items;
    use phox::syntax::ast::{RawTraitHead, RawType, TypeAnnotation};

    let mut annotation = Expr::int(1);
    annotation.ty_annotated = Some(TypeAnnotation::Raw(RawType::ConName(
        Symbol::unresolved("MissingTypeE6d"),
    )));
    let cases = [
        (Expr::unresolved_var("missing_e6d"), "missing_e6d"),
        (annotation, "MissingTypeE6d"),
        (Expr::raw_trait_record(RawTraitHead {
            name: Symbol::unresolved("MissingTraitE6d"),
            params: vec![],
        }), "MissingTraitE6d"),
        (Expr::con(Symbol::unresolved("MissingConE6d"), vec![]), "MissingConE6d"),
        (Expr::match_(Expr::int(1), vec![(
            Pat::unresolved_con("MissingConE6d", vec![]), Expr::int(2),
        )]), "MissingConE6d"),
        (Expr::expr(ExprBody::Block(parse_items("type BadE6d = BadE6d;").unwrap())),
            "UnsupportedBlockDeclaration"),
    ];
    for (mut expr, expected) in cases {
        let error = test_support::infer_expr_scheme(&mut expr).unwrap_err().to_string();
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
