use phox::api::{SubmissionError, SubmissionErrorKind};
use indexmap::IndexSet;
use phox::api::{DEFAULT_USER_ROOT_MODULE_NAME};
use phox::coreir::CoreIR;
use phox::error::Error;
use phox::module::{ImportAlias, ModuleExt, Path, PathGlob, PathGlobLeaf, PathGlobNode, PathGlobNodeBody, Symbol};
use phox::syntax::ast::{
    Decl, Expr, ExprBody, Item, ItemBody, ModuleDecl, NameOccurrence, OverloadState, Pat, PatBody, Purity, RawType, RawTypeBody, Stmt, TypeAnnotation, TypeAnnotationBody,
};
use phox::syntax::lexer::Lexer;
use phox::syntax::token::Token;
use phox::typesys::{
    generalize, infer_expr, infer_item, ApplySubst, FreeVars, InferCtx, OverloadSiteId, Pretty,
    RenameForPretty, Repr, Subst, Type, UnifiedContext, Var, VarNameMap,
};

#[test]
fn lexes_procedure_names_and_preserves_operator_boundaries() {
    let source = "proc proc-name ::m::work!() x!=y !x x!+y";
    let tokens: Vec<_> = Lexer::new(source).collect::<Result<_, _>>().unwrap();
    assert_eq!(
        tokens,
        vec![
            (0, Token::Proc, 4),
            (5, Token::Ident("proc-name".into()), 14),
            (15, Token::ColonColon, 17),
            (17, Token::ModIdent("m".into()), 20),
            (20, Token::ProcIdent("work!".into()), 25),
            (25, Token::Unit, 27),
            (28, Token::Ident("x".into()), 29),
            (29, Token::Neq, 31),
            (31, Token::Ident("y".into()), 32),
            (33, Token::ExclamationMark, 34),
            (34, Token::Ident("x".into()), 35),
            (36, Token::Ident("x".into()), 37),
            (37, Token::InfixOp("!+".into()), 39),
            (39, Token::Ident("y".into()), 40),
        ],
    );
}

#[test]
fn bang_prefixed_operator_runs_use_the_existing_lexer_rules() {
    for op in [
        "!+", "!!", "!-=", "!==", "!<", "!%", "!$", "!?", "!^", "!&&", "!/",
    ] {
        let source = format!("x{op}y");
        let tokens: Vec<_> = Lexer::new(&source).collect::<Result<_, _>>().unwrap();
        assert_eq!(tokens[1].1, Token::InfixOp(op.into()));
        assert!(test_support::parse_expr(&source).is_ok(), "{source}");
    }
    for source in [
        "!x",
        "(!) x",
        "f (!x)",
        "x + !y",
        "foo!()",
        "foo!(1, 2)",
        "::m::foo!()",
    ] {
        assert!(test_support::parse_expr(source).is_ok(), "{source}");
    }
    let tokens: Vec<_> = Lexer::new("x!y").collect::<Result<_, _>>().unwrap();
    assert_eq!(
        tokens,
        vec![
            (0, Token::ProcIdent("x!".into()), 2),
            (2, Token::Ident("y".into()), 3)
        ]
    );
    assert!(test_support::parse_expr("x!y").is_err());
}

#[test]
fn operators_ending_in_bang_can_be_defined_and_imported() {
    let mut engine = test_support::engine();
    let (value, _) = engine.run(r"*let (!!) = \x.\y. x; 1!!2").unwrap();
    assert_eq!(value.to_string(), "1");
    let (value, _) = engine
        .run(
            r"
        mod bang_ops { *let (+!) = \x.\y. y; };
        use ::__main__::bang_ops::(+!) as (-!);
        1-!2
    ",
        )
        .unwrap();
    assert_eq!(value.to_string(), "2");
    assert_eq!(engine.run("(!) false").unwrap().0.to_string(), "true");
}

#[test]
fn parses_procedure_definitions_with_existing_patterns_and_blocks() {
    let source = "*let pack! = proc((x, y), _) { (x, y) }; *let zero! = proc() {};";
    let items = test_support::parse(source).unwrap();
    for (item, name, arity, proc_span, body_span, proc_text, body_text) in [
        (&items[0], "pack!", 2, (13, 39), (29, 39), "proc((x, y), _) { (x, y) }", "{ (x, y) }"),
        (&items[1], "zero!", 0, (54, 63), (61, 63), "proc() {}", "{}"),
    ] {
        let ItemBody::Decl(Decl::RawStarlet(def)) = &item.body else {
            panic!("expected Starlet definition");
        };
        let ExprBody::Proc(params, body) = &def.expr.body else {
            panic!("expected a procedure");
        };
        assert_eq!(def.name, name);
        assert_eq!(params.len(), arity);
        assert!(matches!(body.body, ExprBody::Block(_)));
        assert_eq!(test_support::offsets(def.expr.span), proc_span);
        assert_eq!(test_support::offsets(body.span), body_span);
        assert_eq!(&source[def.expr.span.unwrap().range().start()..def.expr.span.unwrap().range().end()], proc_text);
        assert_eq!(&source[body.span.unwrap().range().start()..body.span.unwrap().range().end()], body_text);
        assert!(!def.expr.is_value());
        if arity > 0 {
            assert!(
                matches!(params.as_slice(), [Pat { body: PatBody::Tuple(parts), .. }, Pat { body: PatBody::Wildcard, .. }] if parts.len() == 2)
            );
            assert!(def
                .expr
                .to_string()
                .starts_with(&format!("proc({}, _) {{", params[0])));
        }
    }
    assert!(test_support::parse("*let zero! = proc( ) {};").is_ok());
}

#[test]
fn parses_calls_in_shared_expression_grammar_and_procedure_imports() {
    let call = test_support::parse_expr("::m::outer!(inner!(), m::zero!( ))").unwrap();
    let ExprBody::ProcCall(callee, args) = &call.body else {
        panic!("expected call")
    };
    let ExprBody::Var(name) = &callee.body else { panic!("expected callee name") };
    assert_eq!(name.value, Symbol::Unresolved(Path::absolute(vec!["m", "outer!"])));
    assert_eq!(test_support::offsets(name.span), (0, 11));
    assert_eq!(test_support::offsets(callee.span), (0, "::m::outer!".len()));
    assert_eq!(args.len(), 2);
    assert!(args
        .iter()
        .all(|arg| matches!(&arg.body, ExprBody::ProcCall(_, args) if args.is_empty())));
    assert_eq!(call.to_string(), "::m::outer!(inner!(), m::zero!())");

    let lambda = test_support::parse_expr(r"\x. (f!(x), @[g!(), h!(x)])").unwrap();
    assert!(matches!(lambda.body, ExprBody::Abs(_, body)
        if matches!(&body.body, ExprBody::Tuple(es)
            if matches!(es[0].body, ExprBody::ProcCall(..)) && matches!(es[1].body, ExprBody::Array(_)))));

    let items = test_support::parse("use ::m::{outer! as run!, zero!};").unwrap();
    let ItemBody::Decl(Decl::Use(glob)) = &items[0].body else {
        panic!("expected import")
    };
    assert_eq!(
        glob.flatten(),
        vec![
            ("run!".into(), Path::absolute(vec!["m", "outer!"])),
            ("zero!".into(), Path::absolute(vec!["m", "zero!"])),
        ],
    );
}

#[test]
fn procedure_syntax_excludes_first_class_values_and_type_annotations() {
    for source in [
        "*let foo = proc() {};",
        "*let foo! = 1;",
        "let foo! = proc() {};",
        "let x = foo!;",
        "m::foo!",
        "proc! {}",
        "trait T a { foo!: a; };",
        "impl T Int { foo! = proc() {}; };",
        "{ *let foo! = proc() {}; 1 }",
        "use ::m::foo! as foo;",
        "use ::m::foo as foo!;",
    ] {
        assert!(test_support::parse(source).is_err(), "parsed {source:?}");
    }
    for raw in [
        "proc() -> Int",
        "proc(Int, Bool) -> Int",
        "@[proc() -> Int]",
    ] {
        assert!(test_support::parse_type(raw).is_err(), "parsed {raw:?}");
    }
    assert!(test_support::parse_expr("(x: proc() -> Int)").is_err());
}

#[test]
fn procedure_types_display_and_unify_by_arity() {
    let mut ctx = UnifiedContext::new();
    let first = Type::var(ctx.ty.fresh_var_id());
    let second = Type::var(ctx.ty.fresh_var_id());
    let result = Type::var(ctx.ty.fresh_var_id());
    let poly = Type::proc(vec![first.clone(), second.clone()], result.clone());
    assert_eq!(poly.pretty(), "proc(a, b) -> c");
    assert_eq!(poly.qual(), "proc(a, b) -> c");

    let zero = Type::proc(vec![], Type::int());
    assert_eq!(zero.to_string(), "proc() -> Int");
    assert!(ctx
        .ty
        .unify(&zero, &Type::proc(vec![], Type::int()))
        .is_ok());
    assert!(matches!(
        ctx.ty.unify(&poly, &zero),
        Err(Error::TypeMismatch(..))
    ));
    assert!(matches!(
        ctx.ty
            .unify(&poly, &Type::fun(first.clone(), result.clone())),
        Err(Error::TypeMismatch(..))
    ));
    assert!(matches!(
        ctx.ty.unify(&first, &poly),
        Err(Error::RecursiveType)
    ));
    assert!(matches!(
        ctx.ty.unify(&result, &poly),
        Err(Error::RecursiveType)
    ));

    let concrete = Type::proc(vec![Type::bool_(), Type::int()], Type::unit());
    ctx.ty.unify(&poly, &concrete).unwrap();
    assert_eq!(poly.repr(&mut ctx), concrete);
    assert!(!poly.repr(&mut ctx).contains_type_var());
}

#[test]
fn procedure_types_and_ast_preserve_variables_and_metadata() {
    let mut ctx = UnifiedContext::new();
    let param = ctx.ty.fresh_var_id();
    let result = ctx.ty.fresh_var_id();
    let proc_ty = Type::proc(vec![Type::var(param)], Type::var(result));
    let scheme = generalize(&mut ctx, &InferCtx::new(), &proc_ty);
    assert_eq!(scheme.vars, vec![Var::Ty(param), Var::Ty(result)]);
    let (_, instantiated) = scheme.instantiate(&mut ctx);
    assert_ne!(instantiated, proc_ty);
    assert_eq!(instantiated.pretty(), "proc(a) -> b");

    let mut call = test_support::parse_expr("work!(1)").unwrap();
    let ExprBody::ProcCall(callee, _) = &mut call.body else {
        panic!("expected call")
    };
    callee.ty = Some(proc_ty);
    callee.overload = Some(OverloadState::Pending(OverloadSiteId(4)));
    call.ty = Some(Type::var(result));
    let mut definition = Expr::proc(vec![], Expr::block(vec![Item::expr(call.clone())]));
    definition.ty = Some(Type::proc(vec![], Type::var(result)));

    let mut free = IndexSet::new();
    definition.free_vars(&mut ctx, &mut free);
    assert_eq!(free, IndexSet::from([Var::Ty(result), Var::Ty(param)]));
    let subst = Subst::from([
        (Var::Ty(param), Type::int()),
        (Var::Ty(result), Type::bool_()),
    ]);
    assert_eq!(
        definition.apply_subst(&subst).ty,
        Some(Type::proc(vec![], Type::bool_()))
    );
    assert_eq!(
        definition.rename_var(&mut VarNameMap::new()).to_string(),
        definition.to_string()
    );
    assert_eq!(definition.repr(&mut ctx), definition);

    let normalized_call = call.apply_subst(&subst);
    assert_eq!(normalized_call.span, call.span);
    assert_eq!(normalized_call.ty, Some(Type::bool_()));
    let ExprBody::ProcCall(callee, _) = normalized_call.body else {
        panic!("expected call")
    };
    assert_eq!(
        callee.ty,
        Some(Type::proc(vec![Type::int()], Type::bool_()))
    );
    assert_eq!(
        callee.overload,
        Some(OverloadState::Pending(OverloadSiteId(4)))
    );
}

#[test]
fn public_submission_loads_procedures_and_rejects_ordinary_calls_atomically() {
    let mut engine = test_support::engine();
    engine.run(r#"
        *let work! = proc() {};
        *let outer! = proc() { work!() };
        mod m { *let imported! = proc() { 1 }; };
        use ::__main__::m::imported! as run!;
        *let alias_caller! = proc() { run!() };
    "#).unwrap();
    for source in [
        "work!()",
        r"*let ordinary = \x. (x, work!());",
        "let before_proc = 1; mod child_proc { let nested = work!(); }; 2",
        r"*let work! = proc(x) { \z. other!(x + z) };",
    ] {
        let error = engine.run(source).unwrap_err().to_string();
        assert!(
            error.contains("procedure calls are allowed only"),
            "{source}: {error}"
        );
    }
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    assert!(root.get_submod("child_proc").is_none());
    assert!(engine.run("before_proc").is_err());
    let call = Expr::proc_call(Expr::unresolved_var("work!"), vec![]);
    let mut items = vec![Item::expr(call.clone())];
    assert!(matches!(
        engine.run_items(&root, &mut items).as_ref().map_err(SubmissionError::kind),
        Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
    ));
    assert_eq!(items, vec![Item::expr(call)]);
    assert_eq!(engine.run("1!=2").unwrap().0.to_string(), "true");
    assert_eq!(engine.run("!false").unwrap().0.to_string(), "true");
    assert_eq!(engine.run("()").unwrap().0.to_string(), "()");
}

#[test]
fn direct_procedure_references_are_rejected_before_resolution() {
    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let unique = Symbol::Unique(Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME, "work!"]));
    for symbol in [
        Symbol::unresolved("work!"),
        Symbol::local("work!"),
        unique.clone(),
        Symbol::WithCandidates {
            symbol: Box::new(unique),
            declarations: vec![],
        },
    ] {
        let expr = Expr::expr(ExprBody::Var(NameOccurrence::new(symbol)));
        let mut items = vec![Item::expr(expr)];
        assert!(matches!(
            engine.run_items(&root, &mut items).as_ref().map_err(SubmissionError::kind),
            Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
        ));
    }
}

#[test]
fn pretyped_procedure_inputs_reuse_types_but_cannot_enter_execution() {
    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut context = InferCtx::new();

    let mut call = test_support::parse_expr_in(&mut engine, "work!()").unwrap();
    call.ty = Some(Type::int());
    let mut definition = Expr::proc(vec![], Expr::block(vec![Item::expr(Expr::unit())]));
    definition.ty = Some(Type::proc(vec![], Type::unit()));
    for mut expr in [call, definition] {
        let original = expr.clone();
        let (ty, constraints) = infer_expr(&mut engine, &root, &mut context, &mut expr).unwrap();
        assert_eq!(Some(ty), original.ty);
        assert!(constraints.is_empty());
        assert_eq!(expr, original);
        assert!(matches!(
            CoreIR::new().lower(&[Item::expr(expr.clone())]),
            Err(Error::InvalidAst(_))
        ));
        assert!(matches!(
            engine.run_items(&root, &mut vec![Item::expr(expr)]).as_ref().map_err(SubmissionError::kind),
            Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
        ));
    }

    let mut array = Expr::array(vec![]);
    array.ty = Some(Type::proc(vec![], Type::unit()));
    assert!(matches!(
        CoreIR::new().lower(&[Item::expr(array.clone())]),
        Err(Error::InvalidAst(_))
    ));
    assert!(matches!(
        engine.run_items(&root, &mut vec![Item::expr(array)]).as_ref().map_err(SubmissionError::kind),
        Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
    ));

    let mut items = test_support::parse_in(&mut engine, "*let work! = proc() {};").unwrap();
    assert!(matches!(
        infer_item(&mut engine, &root, &mut context, &mut items[0]),
        Err(Error::InvalidAst(_))
    ));
}

#[test]
fn raw_procedure_type_is_not_accepted_as_an_ast_annotation() {
    let mut engine = test_support::engine();
    let mut expr = Expr::unit();
    expr.ty_annotated = Some(TypeAnnotation::new(TypeAnnotationBody::Raw(RawType::new(RawTypeBody::Array(Box::new(
        RawType::new(RawTypeBody::Proc(vec![], Box::new(RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into())))))),
    ))))));
    assert!(matches!(
        engine.infer_expr_scheme(&expr).as_ref().map_err(SubmissionError::kind),
        Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
    ));
}

#[test]
fn direct_ast_cannot_use_procedures_as_values_or_in_ordinary_positions() {
    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let make_proc = || Expr::proc(vec![], Expr::block(vec![Item::expr(Expr::unit())]));
    let body = |expr| Expr::block(vec![Item::expr(expr)]);
    let starlet = |name: &str, expr| {
        Item::decl(Decl::RawStarlet(phox::syntax::ast::RawStarlet {
            name_span: None,
            name: name.into(),
            expr: Box::new(expr),
        }))
    };

    for item in [
        starlet("work!", Expr::int(1)),
        starlet("plain", make_proc()),
        starlet("work!", Expr::proc(vec![], Expr::int(1))),
        starlet("work!", Expr::proc(vec![], body(make_proc()))),
        starlet(
            "work!",
            Expr::proc(vec![Pat::unresolved_var("value!")], body(Expr::unit())),
        ),
        Item::expr(Expr::tuple(vec![make_proc(), Expr::unit()])),
        Item::expr(Expr::app(Expr::unresolved_var("f"), make_proc())),
        Item::stmt(Stmt::Let(
            Pat::unresolved_var("value!"),
            Box::new(Expr::unit()),
        )),
        Item::stmt(Stmt::Let(
            Pat::unresolved_var("value"),
            Box::new(make_proc()),
        )),
    ] {
        assert!(matches!(
            engine.run_items(&root, &mut vec![item]).as_ref().map_err(SubmissionError::kind),
            Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
        ));
    }

    for callee in [
        Expr::unresolved_var("ordinary"),
        Expr::int(1),
        Expr::abs(Pat::pat(PatBody::Wildcard), Expr::unit()),
        Expr::app(Expr::unresolved_var("f"), Expr::unit()),
        Expr::expr(ExprBody::Var(NameOccurrence::new(Symbol::Unique(Path::absolute(vec![
            "m", "q!",
        ]))))),
    ] {
        let call = Expr::proc_call(callee, vec![]);
        let item = starlet("work!", Expr::proc(vec![], body(call)));
        let error = engine.run_items(&root, &mut vec![item]).unwrap_err();
        assert!(
            error.contains("callee") || error.contains("procedure identifier"),
            "{error}"
        );
    }
}

#[test]
fn direct_ast_rejects_procedure_members_aliases_and_type_metadata() {
    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    for (source, replacement) in [
        ("trait T a { slot: a; };", "member!"),
        ("impl T Int { slot = 1; };", "member!"),
    ] {
        let mut items = test_support::parse_in(&mut engine, source).unwrap();
        match &mut items[0].body {
            ItemBody::Decl(Decl::Trait(raw)) => raw.members[0].name = replacement.into(),
            ItemBody::Decl(Decl::RawImpl(raw)) => raw.members[0].name = replacement.into(),
            _ => panic!("expected trait or impl"),
        }
        let error = engine.run_items(&root, &mut items).unwrap_err();
        assert!(error.contains("procedure name"), "{error}");
    }

    for (provider, alias) in [("work!", "ordinary"), ("ordinary", "work!")] {
        let glob = PathGlob::Relative(PathGlobNode::new(PathGlobNodeBody::List(
            vec!["m".into()],
            PathGlobLeaf::Elem {
                name: provider.into(),
                name_span: None,
                alias: Some(ImportAlias { name: alias.into(), name_span: None }),
            },
        )));
        let error = engine
            .run_items(&root, &mut vec![Item::decl(Decl::Use(glob))])
            .unwrap_err();
        assert!(error.contains("alias"), "{error}");
    }

    let proc_type = || RawType::new(RawTypeBody::Proc(vec![], Box::new(RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into()))))));
    for source in [
        "type Wrap a = Wrap a;",
        "trait T a { slot: a; };",
        "impl T Int { slot = 1; };",
        "@{T Int}",
    ] {
        let mut items = test_support::parse_in(&mut engine, source).unwrap();
        let nested = RawType::new(RawTypeBody::Array(Box::new(proc_type())));
        match &mut items[0].body {
            ItemBody::Decl(Decl::RawType(raw)) => {
                let phox::syntax::ast::RawVariantBody::Tuple(_, fields) = &mut raw.variants[0].body else {
                    panic!("expected a constructor with fields");
                };
                fields[0] = nested;
            }
            ItemBody::Decl(Decl::Trait(raw)) => raw.members[0].ty = Box::new(nested),
            ItemBody::Decl(Decl::RawImpl(raw)) => raw.head.params[0] = nested,
            ItemBody::Expr(Expr {
                body: ExprBody::RawTraitRecord(head),
                ..
            }) => head.params[0] = nested,
            _ => panic!("expected a type-bearing source item"),
        }
        let error = engine.run_items(&root, &mut items).unwrap_err();
        assert!(error.contains("internal procedure types"), "{error}");
    }

    let signature = Type::array(Type::proc(vec![], Type::unit()));
    let mut annotated = Expr::int(1);
    annotated.ty_annotated = Some(TypeAnnotation::new(TypeAnnotationBody::Named(signature.clone())));
    let mut typed = Expr::int(1);
    typed.ty = Some(signature);
    let mut overloaded = Expr::unresolved_var("ordinary");
    overloaded.overload = Some(OverloadState::Pending(OverloadSiteId(1)));
    for expr in [annotated, typed, overloaded] {
        assert!(matches!(
            engine.infer_expr_scheme(&expr).as_ref().map_err(SubmissionError::kind),
            Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
        ));
    }
}

#[test]
fn compiled_submissions_preserve_purity_of_adopted_inline_module_items() {
    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut items =
        test_support::parse_in(&mut engine, r"mod pure_child { *let stage2_pure_id = \x. x; stage2_pure_id 1 }; 2").unwrap();
    engine.run_items(&root, &mut items).unwrap();
    let ItemBody::Decl(Decl::Mod(ModuleDecl { items: Some(child), .. })) = &items[0].body else {
        panic!("expected a compiled inline module");
    };
    let ItemBody::Expr(expr) = &child[1].body else {
        panic!("expected body")
    };
    let ExprBody::App(function, argument) = &expr.body else {
        panic!("expected application")
    };
    assert_eq!(expr.purity, Some(Purity::Pure));
    assert_eq!(function.purity, Some(Purity::Pure));
    assert_eq!(argument.purity, Some(Purity::Pure));
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests-support/test_helpers.rs"
    ));
}

#[test]
fn specialized_calls_lower_to_scoped_strict_bindings() {
    use phox::coreir::CoreExpr;

    let call = |params, body, args| {
        let mut core = CoreIR::new();
        core.lower(&[Item::expr(Expr::proc_call(Expr::proc(params, body), args))])
            .unwrap();
        core.expressions.pop().unwrap()
    };
    let zero = call(vec![], Expr::int(42), vec![]);
    let CoreExpr::App(function, unit) = zero else {
        panic!("expected a Unit application")
    };
    assert!(matches!(*unit, CoreExpr::Lit(phox::vm::Lit::Unit)));
    assert!(matches!(*function, CoreExpr::Lam(Pat { body: PatBody::Wildcard, .. }, body)
        if matches!(*body, CoreExpr::Lit(phox::vm::Lit::Int(42)))));

    let multiple = call(vec![Pat::pat(PatBody::Wildcard), Pat::pat(PatBody::Wildcard)], Expr::unit(), vec![Expr::int(1), Expr::int(2)]);
    let CoreExpr::App(function, unit) = multiple else {
        panic!("expected the argument bindings inside a Unit application")
    };
    assert!(matches!(*unit, CoreExpr::Lit(phox::vm::Lit::Unit)));
    let CoreExpr::Lam(Pat { body: PatBody::Wildcard, .. }, mut body) = *function else {
        panic!("expected an isolated call body")
    };
    for (index, value) in [(0, 1), (1, 2)] {
        let CoreExpr::Let(Pat { body: PatBody::Var(name), .. }, argument, tail) = *body else {
            panic!("expected an argument binding")
        };
        assert_eq!(name.value, Symbol::local(format!("?proc_arg{index}")));
        assert_eq!(name.span, None);
        assert!(matches!(*argument, CoreExpr::Lit(phox::vm::Lit::Int(n)) if n == value));
        body = tail;
    }
    let CoreExpr::App(first, second_arg) = *body else {
        panic!("expected application to the bound arguments")
    };
    let CoreExpr::App(callee, first_arg) = *first else {
        panic!("expected curried procedure")
    };
    assert!(matches!(*callee, CoreExpr::Lam(Pat { body: PatBody::Wildcard, .. }, inner)
        if matches!(*inner, CoreExpr::Lam(Pat { body: PatBody::Wildcard, .. }, _))));
    assert!(matches!(*first_arg, CoreExpr::Var(name) if name == Symbol::local("?proc_arg0")));
    assert!(matches!(*second_arg, CoreExpr::Var(name) if name == Symbol::local("?proc_arg1")));
}

#[test]
fn repl_runs_procedure_bodies_and_recovers_after_errors() {
    use std::io::Write;
    use std::process::{Command, Stdio};

    let directory = std::env::temp_dir().join(format!("phox-stage5-repl-{}", std::process::id()));
    std::fs::create_dir(&directory).unwrap();
    struct Fixture(std::path::PathBuf);
    impl Drop for Fixture {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }
    let fixture = Fixture(directory);
    let library = fixture.0.join("procedures.phx");
    let expression_file = fixture.0.join("expression.phx");
    let command_file = fixture.0.join("command.phx");
    std::fs::write(
        &library,
        "mod provider5 { *let provided5! = proc() { 51 }; };",
    )
    .unwrap();
    std::fs::write(&expression_file, "54").unwrap();
    std::fs::write(&command_file, ":run 999").unwrap();

    let input = format!(
        r#":help
:modules
:load {}
:l {}
:l {}
*let identity! = proc(x) {{ x }};
*let zero! = proc() {{ 53 }};
*let pair! = proc(x, y) {{ (x, y) }};
*let only_zero! = proc(0) {{ 0 }};
use ::__main__::provider5::provided5! as alias5!;
:run identity!(42)
:run zero!()
:run pair!(2, true)
:run alias5!()
:run {{
    let temporary5 = identity!(43);
    temporary5
}}
:run 44
45
identity!(1)
:run
:run )
:run \x. identity!(x)
:run missing5!()
:run only_zero!(true)
:run only_zero!(1)
temporary5
:runner 999
:run identity!(46)
:q
"#,
        library.display(),
        expression_file.display(),
        command_file.display(),
    );
    let mut child = Command::new(env!("CARGO_BIN_EXE_phox"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    child
        .stdin
        .take()
        .unwrap()
        .write_all(input.as_bytes())
        .unwrap();
    let output = child.wait_with_output().unwrap();
    let stdout = String::from_utf8(output.stdout).unwrap();
    assert!(
        output.status.success(),
        "{stdout}\n{}",
        String::from_utf8_lossy(&output.stderr)
    );

    let mut rest = stdout.as_str();
    for expected in [
        ":run <expr>",
        "__main__",
        "=> 54: Int",
        "parse error:",
        "=> 42: Int",
        "=> 53: Int",
        "=> (2, true): (Int, Bool)",
        "=> 51: Int",
        "| | | => 43: Int",
        "=> 44: Int",
        "=> 45: Int",
        "procedure calls are allowed only",
        "Required an expression: :run <expr>",
        "parse error:",
        "procedure calls are allowed only",
        "missing5!",
        "overload",
        "runtime error:",
        "temporary5",
        "Unknown command: :runner 999",
        "=> 46: Int",
    ] {
        rest = rest
            .split_once(expected)
            .unwrap_or_else(|| {
                panic!("expected {expected:?} in the remaining REPL output:\n{rest}")
            })
            .1;
    }
    assert!(!stdout.contains("=> 999"), "{stdout}");
}
