use indexmap::IndexSet;
use phox::api::{parse, parse_expr, parse_type, DEFAULT_USER_ROOT_MODULE_NAME};
use phox::coreir::CoreIR;
use phox::error::Error;
use phox::module::{ModuleExt, Path, Symbol};
use phox::syntax::ast::{
    Decl, Expr, ExprBody, Item, ItemBody, OverloadState, Pat, RawType, TypeAnnotation,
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
        assert!(parse_expr(&source).is_ok(), "{source}");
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
        assert!(parse_expr(source).is_ok(), "{source}");
    }
    let tokens: Vec<_> = Lexer::new("x!y").collect::<Result<_, _>>().unwrap();
    assert_eq!(
        tokens,
        vec![
            (0, Token::ProcIdent("x!".into()), 2),
            (2, Token::Ident("y".into()), 3)
        ]
    );
    assert!(parse_expr("x!y").is_err());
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
    let items = parse(source).unwrap();
    for (item, name, arity) in [(&items[0], "pack!", 2), (&items[1], "zero!", 0)] {
        let ItemBody::Decl(Decl::RawStarlet(def)) = &item.body else {
            panic!("expected Starlet definition");
        };
        let ExprBody::Proc(params, body) = &def.expr.body else {
            panic!("expected a procedure");
        };
        assert_eq!(def.name, name);
        assert_eq!(params.len(), arity);
        assert!(matches!(body.body, ExprBody::Block(_)));
        assert!(source[def.expr.span.0..def.expr.span.1].starts_with("proc("));
        assert!(source[body.span.0..body.span.1].starts_with('{'));
        assert!(!def.expr.is_value());
        if arity > 0 {
            assert!(
                matches!(params.as_slice(), [Pat::Tuple(parts), Pat::Wildcard] if parts.len() == 2)
            );
            assert!(def
                .expr
                .to_string()
                .starts_with(&format!("proc({}, _) {{", params[0])));
        }
    }
    assert!(parse("*let zero! = proc( ) {};").is_ok());
}

#[test]
fn parses_calls_in_shared_expression_grammar_and_procedure_imports() {
    let call = parse_expr("::m::outer!(inner!(), m::zero!( ))").unwrap();
    let ExprBody::ProcCall(callee, args) = &call.body else {
        panic!("expected call")
    };
    assert_eq!(
        callee.body,
        ExprBody::Var(Symbol::Unresolved(Path::absolute(vec!["m", "outer!"])))
    );
    assert_eq!(callee.span, (0, "::m::outer!".len()));
    assert_eq!(args.len(), 2);
    assert!(args
        .iter()
        .all(|arg| matches!(&arg.body, ExprBody::ProcCall(_, args) if args.is_empty())));
    assert_eq!(call.to_string(), "::m::outer!(inner!(), m::zero!())");

    let lambda = parse_expr(r"\x. (f!(x), @[g!(), h!(x)])").unwrap();
    assert!(matches!(lambda.body, ExprBody::Abs(_, body)
        if matches!(&body.body, ExprBody::Tuple(es)
            if matches!(es[0].body, ExprBody::ProcCall(..)) && matches!(es[1].body, ExprBody::Array(_)))));

    let items = parse("use ::m::{outer! as run!, zero!};").unwrap();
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
        "trait T { foo!: Int; };",
        "impl T Int { foo! = proc() {}; };",
        "{ *let foo! = proc() {}; 1 }",
        "use ::m::foo! as foo;",
        "use ::m::foo as foo!;",
    ] {
        assert!(parse(source).is_err(), "parsed {source:?}");
    }
    for raw in [
        "proc() -> Int",
        "proc(Int, Bool) -> Int",
        "@[proc() -> Int]",
    ] {
        assert!(parse_type(raw).is_err(), "parsed {raw:?}");
    }
    assert!(parse_expr("(x: proc() -> Int)").is_err());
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

    let mut call = parse_expr("work!(1)").unwrap();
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
fn public_submission_rejects_procedures_before_registering_or_evaluating() {
    let mut engine = test_support::engine();
    for source in [
        "*let work! = proc() {};",
        "work!()",
        r"*let ordinary = \x. (x, work!());",
        "let before_proc = 1; mod child_proc { let nested = work!(); }; 2",
        "use ::m::work! as run!;",
    ] {
        assert!(
            matches!(engine.run(source), Err(Error::ProceduresUnavailable)),
            "{source}"
        );
    }
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    assert!(root.get_submod("child_proc").is_none());
    assert!(engine.run("before_proc").is_err());
    let call = Expr::proc_call(Expr::unresolved_var("work!"), vec![]);
    let mut items = vec![Item::expr(call.clone())];
    assert!(matches!(
        engine.run_items(&root, &mut items),
        Err(Error::ProceduresUnavailable)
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
        let mut expr = Expr::expr(ExprBody::Var(symbol));
        expr.overload = Some(OverloadState::Pending(OverloadSiteId(999)));
        let mut items = vec![Item::expr(expr)];
        assert!(matches!(
            engine.run_items(&root, &mut items),
            Err(Error::ProceduresUnavailable)
        ));
    }
}

#[test]
fn pretyped_procedure_inputs_stop_at_low_level_boundaries() {
    let mut engine = test_support::engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut context = InferCtx::new();
    let mut call = parse_expr("work!()").unwrap();
    call.ty = Some(Type::int());
    assert!(matches!(
        infer_expr(&mut engine, &root, &mut context, &mut call),
        Err(Error::ProceduresUnavailable)
    ));

    let mut array = Expr::array(vec![]);
    array.ty = Some(Type::proc(vec![], Type::unit()));
    assert!(matches!(
        infer_expr(&mut engine, &root, &mut context, &mut array),
        Err(Error::ProceduresUnavailable)
    ));
    assert!(matches!(
        CoreIR::new().lower(&[Item::expr(array.clone())]),
        Err(Error::ProceduresUnavailable)
    ));
    assert!(matches!(
        engine.run_items(&root, &mut vec![Item::expr(array)]),
        Err(Error::ProceduresUnavailable)
    ));

    let mut items = parse("*let work! = proc() {};").unwrap();
    assert!(matches!(
        infer_item(&mut engine, &root, &mut context, &mut items[0]),
        Err(Error::ProceduresUnavailable)
    ));
}

#[test]
fn raw_procedure_type_is_not_accepted_as_an_ast_annotation() {
    let mut engine = test_support::engine();
    let mut expr = Expr::unit();
    expr.ty_annotated = Some(TypeAnnotation::Raw(RawType::Array(Box::new(
        RawType::Proc(vec![], Box::new(RawType::VarName("a".into()))),
    ))));
    assert!(matches!(
        engine.infer_expr_scheme(&expr),
        Err(Error::ProceduresUnavailable)
    ));
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(
        env!("CARGO_MANIFEST_DIR"),
        "/tests-support/test_helpers.rs"
    ));
}
