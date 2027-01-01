use super::*;
use crate::typesys::measure_specializations;

fn host(
    engine: &mut PhoxEngine,
    module: &RefModule,
    source: &str,
) -> Result<RunOutput, SubmissionError> {
    let mut sources = SubmissionSources::default();
    match sources.parse(&mut engine.sources, SourceOrigin::Api, source.into(), parse_expr) {
        Ok(expr) => engine.finish_submission(module, Submission::Host(expr), sources),
        Err(kind) => sources.finish(&mut engine.sources, Err(kind)),
    }
}

#[test]
fn host_executes_procedures_with_patterns_values_and_captured_locals() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine
        .run(
            r"
        type Stage4Pair = Stage4Pair Int Int;
        *let unpack! = proc(Stage4Pair x y, (a, b), @{field = c}, @[d, rest..]) {
            (x, y, a, b, c, d, rest)
        };
        *let scoped! = proc(x, y) { (x, y) };
        *let truth! = proc(x) { x };
        *let closure! = proc(x) { \y. ::core::__i64_add__ x y };
        *let zero! = proc() { Stage4Pair 10 20 };
        *let composite! = proc() { (@[1, 2], @{field = 3}) };
    ",
        )
        .unwrap();

    for (source, expected) in [
        (
            "unpack!(zero!(), (1, 2), @{field = 3}, @[4, 5])",
            "(10, 20, 1, 2, 3, 4, @[5])",
        ),
        ("composite!()", "(@[1, 2], @{ field = 3 })"),
        (r"{ let x = 42; scoped!(scoped!(1, 2), x) }", "((1, 2), 42)"),
        (
            r"{ let x = 42; match (truth!(true)) { true => x, _ => 0 } }",
            "42",
        ),
        (r"{ let x = 42; if (truth!(true)) { x } else { 0 } }", "42"),
        (r"{ let x = 42; (\y. x + y) (truth!(1)) }", "43"),
        ("(closure!(40)) 2", "42"),
        ("42", "42"),
    ] {
        let (value, _) =
            host(&mut engine, &root, source).unwrap_or_else(|error| panic!("{source}: {error}"));
        assert_eq!(value.to_string(), expected, "{source}");
    }
}

#[test]
fn host_executes_specialized_types_and_resolves_the_current_module() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine
        .run(
            r"
        mod source4 {
            *let identity4! = proc(x) { x };
            let local4 = 42;
        };
        mod facade4 { use ::__main__::source4::identity4! as exported4!; };
        use facade4::*;
        *let relay4! = proc(x) { exported4!(x) };
        *let choose4! = proc() { 11 };
        *let choose4! = proc() { true };
        *let choose4! = proc(x) { (x) : Int };
        *let choose4! = proc(x) { (x) : Bool };
        trait StageFour a { stage_four: a -> a; };
        impl StageFour Int { stage_four = \x. x + 1; };
        impl StageFour Bool { stage_four = \x. !x; };
        *let bound4! = proc(x) { @{StageFour a}.stage_four (x : a) };
    ",
        )
        .unwrap();
    let input = "((choose4!()) : Int, (choose4!()) : Bool, relay4!(choose4!(7)), relay4!(choose4!(true)), bound4!(41))";
    let (value, ty) = host(&mut engine, &root, input).unwrap();
    assert_eq!(value.to_string(), "(11, true, 7, true, 42)");
    assert_eq!(
        ty.target,
        Type::Tuple(vec![
            Type::int(),
            Type::bool_(),
            Type::int(),
            Type::bool_(),
            Type::int()
        ])
    );
    let child = root.get_submod("source4").unwrap();
    assert_eq!(
        host(&mut engine, &child, "identity4!(local4)")
            .unwrap()
            .0
            .to_string(),
        "42"
    );
}

#[test]
fn host_and_module_reject_forged_entries_and_reserved_locals() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let procedure = || Expr::proc(vec![], Expr::block(vec![Item::expr(Expr::int(1))]));
    let forged = || Expr::proc_call(procedure(), vec![]);
    let mut claimed = forged();
    claimed.purity = Some(Purity::Pure);
    let mut pretyped = forged();
    pretyped.ty = Some(Type::int());
    let mut selected = forged();
    selected.overload = Some(OverloadState::Pending(OverloadSiteId(0)));
    let mut invalid = vec![
        procedure(),
        forged(),
        claimed,
        pretyped,
        selected,
        Expr::block(vec![Item::expr(forged())]),
        Expr::proc_call(Expr::unresolved_var("anything!"), vec![forged()]),
        {
            let id = engine.register_source(SourceOrigin::Api, r"\x. anything!(x)".into()).unwrap();
            parse_expr(engine.source_map(), id).unwrap()
        },
    ];

    for symbol in [
        Symbol::local("?proc_arg0"),
        Symbol::unresolved("?proc_arg0"),
    ] {
        let reference = Expr::expr(ExprBody::Var(NameOccurrence::new(symbol.clone())));
        let pattern = Pat::pat(PatBody::Var(NameOccurrence::new(symbol.clone())));
        invalid.extend([
            reference.clone(),
            Expr::block(vec![
                Item::stmt(Stmt::Let(pattern.clone(), Box::new(Expr::int(1)))),
                Item::expr(reference),
            ]),
            Expr::abs(Pat::pat(PatBody::Tuple(vec![pattern])), Expr::unit()),
            Expr::abs(
                Pat::pat(PatBody::Array(vec![], Some(PatRest::rest(PatRestBody::Named(NameOccurrence::new(symbol)))))),
                Expr::unit(),
            ),
        ]);
    }

    for expr in invalid {
        assert!(
            matches!(
                engine.run_items(&root, &mut vec![Item::expr(expr.clone())]).as_ref().map_err(SubmissionError::kind),
                Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
            ),
            "{expr:?}"
        );
        assert!(
            matches!(
                engine.finish_submission(&root, Submission::Host(expr.clone()), SubmissionSources::default()).as_ref().map_err(SubmissionError::kind),
                Err(SubmissionErrorKind::Compile(Error::InvalidAst(_)))
            ),
            "{expr:?}"
        );
    }

    let record = Expr::record(vec![ExprField::new("?proc_arg0".into(), Expr::int(42))]);
    let access = Expr::field_access(record, "?proc_arg0");
    let (value, _) = engine.finish_submission(&root, Submission::Host(access), SubmissionSources::default()).unwrap();
    assert_eq!(value.to_string(), "42");
}

#[test]
fn host_errors_restore_compilation_state_without_registering_an_entry() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine.run("*let dependency4! = proc(x) { x }; *let caller4! = proc() { dependency4!(42) }; *let checked4! = proc(0) { 42 };").unwrap();
    let path = root.borrow().path();
    let declarations = engine.declaration_index.declarations_in(&path).to_vec();
    let imports = engine.import_index.bindings_in(&path).to_vec();
    let globals = engine.globals.clone();

    for (source, expected) in [
        (r"\x. caller4!()", "procedure calls are allowed only"),
        ("missing4!()", "unbound variable"),
        ("checked4!(true)", "overload"),
        ("checked4!(1)", "runtime error"),
    ] {
        let cached = engine.specialization_cache_entries();
        let error = host(&mut engine, &root, source).unwrap_err();
        assert!(error.to_string().contains(expected), "{source}: {error}");
        assert!(engine.inference_overloads.is_none());
        assert_eq!(engine.specialization_cache_entries(), cached);
        assert_eq!(
            host(&mut engine, &root, "caller4!()")
                .unwrap()
                .0
                .to_string(),
            "42"
        );
    }

    // Inject a missing nested template to reach an application-phase error
    // after the outer candidate has successfully been inferred and selected.
    let id =
        engine
            .declaration_index
            .ids_in_namespace(&path, DeclarationNamespace::Starlet, "caller4!")[0]
            .clone();
    let original = std::mem::take(&mut engine.starlet_candidates);
    engine.clear_specialization_cache();
    let mut partial = StarletCandidates::default();
    partial
        .register(&engine, &id, original.template(&id).unwrap().clone())
        .unwrap();
    engine.starlet_candidates = partial;
    assert!(host(&mut engine, &root, "caller4!()")
        .unwrap_err()
        .to_string()
        .contains("resolved application"));
    assert!(engine.inference_overloads.is_none());
    assert_eq!(engine.specialization_cache_entries(), 0);
    engine.starlet_candidates = original;
    assert_eq!(
        host(&mut engine, &root, "caller4!()")
            .unwrap()
            .0
            .to_string(),
        "42"
    );

    let assert_no_entry_state = |engine: &mut PhoxEngine| {
        assert!(engine
            .get_infer_ctx(&root)
            .get_type_scheme(&Symbol::local("temporary4"))
            .is_none());
        assert_eq!(
            engine.declaration_index.declarations_in(&path),
            declarations
        );
        assert_eq!(engine.import_index.bindings_in(&path), imports);
        assert_eq!(engine.globals, globals);
    };
    assert_no_entry_state(&mut engine);
    assert_eq!(
        host(&mut engine, &root, "{ let temporary4 = 42; temporary4 }")
            .unwrap()
            .0
            .to_string(),
        "42"
    );
    assert_no_entry_state(&mut engine);
    let cached = engine.specialization_cache_entries();
    assert!(cached > 0);
    assert!(host(&mut engine, &root, r"\x. caller4!()").is_err());
    assert_eq!(engine.specialization_cache_entries(), cached);
    assert!(host(&mut engine, &root, "temporary4").is_err());
}

#[test]
fn procedure_effects_follow_call_order_and_ignore_cache_mode() {
    const CHILD_ENV: &str = "PHOX_STAGE4_OBSERVE_EFFECTS";
    if std::env::var_os(CHILD_ENV).is_none() {
        let result = std::process::Command::new(std::env::current_exe().unwrap())
            .args(["--exact", "api::compilation::procedure_execution::procedure_effects_follow_call_order_and_ignore_cache_mode", "--nocapture"])
            .env(CHILD_ENV, "1")
            .output()
            .unwrap();
        let stdout = String::from_utf8(result.stdout).unwrap();
        assert!(
            result.status.success(),
            "{stdout}\n{}",
            String::from_utf8_lossy(&result.stderr)
        );
        let markers = stdout
            .split('<')
            .skip(1)
            .map(|fragment| fragment.split_once('>').unwrap().0)
            .collect::<Vec<_>>();
        assert_eq!(
            markers,
            [
                "a",
                "b",
                "unused",
                "body",
                "a",
                "b",
                "unused",
                "body",
                "a",
                "b",
                "unused",
                "body",
                "first",
                "last",
                "before-failure",
                "let",
                "chosen",
                "arg2",
                "arg1",
                "function",
                "tuple2",
                "tuple1",
                "record2",
                "record1",
                "array2",
                "array1",
                "bool2",
                "bool1",
                "u82",
                "u81",
                "u162",
                "u161",
                "u322",
                "u321",
                "u642",
                "u641",
                "adt2",
                "adt1",
                "con2",
                "con1",
            ],
            "{stdout}"
        );
        return;
    }

    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine
        .run(
            r#"
        let trace4 = \s. \x. { let _ = ::std::io::print s; x };
        type TracePair4 = TracePair4 Int Int;
        *let mark4! = proc(s, x) { trace4 s x };
        *let join4! = proc(x, y, _) { trace4 "<body>" (::core::__i64_add__ (::core::__i64_add__ x x) y) };
        *let reject4! = proc(0, _) { trace4 "<unexpected-body>" 0 };
        *let fail4! = proc(0) { 0 };
        *let loaded4! = proc() { trace4 "<unexpected-load>" 0 };
    "#,
        )
        .unwrap();
    let source = r#"join4!(mark4!("<a>", 10), mark4!("<b>", 2), mark4!("<unused>", 0))"#;
    let run = |engine: &mut PhoxEngine| {
        let (value, ty) = host(engine, &root, source).unwrap();
        (value.to_string(), ty.target)
    };
    let (off, _) = measure_specializations(false, true, || run(&mut engine));
    let (miss, misses) = measure_specializations(true, true, || run(&mut engine));
    let (hit, hits) = measure_specializations(true, true, || run(&mut engine));
    assert_eq!(off, ("22".into(), Type::int()));
    assert_eq!(off, miss);
    assert_eq!(miss, hit);
    assert!(misses.starlet.misses >= 2);
    assert!(hits.starlet.hits >= 2);

    for source in [
        r#"reject4!(mark4!("<first>", 1), mark4!("<last>", 2))"#,
        r#"join4!(mark4!("<before-failure>", 1), fail4!(1), mark4!("<unexpected-later>", 2))"#,
    ] {
        assert!(host(&mut engine, &root, source)
            .unwrap_err()
            .to_string()
            .contains("runtime error"));
    }

    host(
        &mut engine,
        &root,
        r#"
        {
            let unused = mark4!("<let>", 1);
            if (true) { mark4!("<chosen>", 1) } else { mark4!("<unexpected-branch>", 0) };
            (trace4 "<function>" (\x. \y. ::core::__i64_add__ x y)) (mark4!("<arg1>", 1)) (mark4!("<arg2>", 2));
            (mark4!("<tuple1>", 1), mark4!("<tuple2>", 2));
            @{ z = mark4!("<record1>", 1), a = mark4!("<record2>", 2) };
            @[mark4!("<array1>", 1), mark4!("<array2>", 2)];
            @[mark4!("<bool1>", true), mark4!("<bool2>", false)];
            @[mark4!("<u81>", 1u8), mark4!("<u82>", 2u8)];
            @[mark4!("<u161>", 1u16), mark4!("<u162>", 2u16)];
            @[mark4!("<u321>", 1u32), mark4!("<u322>", 2u32)];
            @[mark4!("<u641>", 1u64), mark4!("<u642>", 2u64)];
            TracePair4 (mark4!("<adt1>", 1)) (mark4!("<adt2>", 2))
        }
    "#,
    )
    .unwrap();
    let write = |marker: &str, value| {
        use crate::coreir::{CoreExpr as E, CorePat};
        let bytes = marker.bytes().map(|byte| E::Lit(Lit::U8(byte))).collect();
        let output = E::app(
            E::app(E::Builtin(vm::Builtin::Write), E::int(1)),
            E::ArrayU8(bytes),
        );
        E::let_(CorePat::Wildcard, output, E::int(value))
    };
    let mut core = CoreIR::new();
    core.expressions.push(crate::coreir::CoreExpr::Con(
        Symbol::local("TraceCon"),
        vec![write("<con1>", 1), write("<con2>", 2)],
    ));
    let mut ir = VMIR::new();
    ir.lower(&core).unwrap();
    let value = vm::VM::run(&ir.globals, ir.code).unwrap();
    let vm::Term::Val(vm::Value::Con(_, fields)) = value else {
        panic!("expected constructor value")
    };
    assert_eq!(
        fields.iter().map(ToString::to_string).collect::<Vec<_>>(),
        ["1", "2"]
    );
}
