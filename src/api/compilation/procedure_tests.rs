use super::*;
use crate::typesys::measure_specializations;

fn compile(engine: &mut PhoxEngine, root: &RefModule, source: &str) -> Result<Vec<Item>, SubmissionError> {
    let mut items = crate::api::parse_test::parse_in(engine, source).unwrap();
    engine.with_compilation_state(|engine| {
        engine.inference_overloads.as_mut().unwrap().stop = CompilationStop::AfterSpecialization;
        engine.run_items(root, &mut items).map(|_| items)
    })
}

fn scheme(item: &Item) -> &Scheme<TypedStarlet> {
    let ItemBody::Decl(Decl::SchStarlet(scheme)) = &item.body else {
        panic!("expected an inferred Starlet");
    };
    scheme
}

fn expression(item: &Item) -> &Expr {
    let ItemBody::Expr(expr) = &item.body else {
        panic!("expected an expression");
    };
    expr
}

fn body(expr: &Expr) -> &[Item] {
    let ExprBody::Proc(_, block) = &expr.body else {
        panic!("expected a procedure");
    };
    let ExprBody::Block(items) = &block.body else {
        panic!("expected a block");
    };
    items
}

fn call(expr: &Expr) -> (&Expr, &[Expr]) {
    assert_eq!(expr.purity, Some(Purity::Impure));
    let ExprBody::ProcCall(callee, args) = &expr.body else {
        panic!("expected a procedure call");
    };
    assert_eq!(callee.purity, None);
    (callee, args)
}

// No surface program can call a procedure in an executable module item.
// Inspect a copy of an inferred template with the same application pass
// that specializes an actual call, without introducing a host entrypoint.
fn specialize(engine: &mut PhoxEngine, root: &RefModule, template: &Expr) -> Expr {
    let mut items = [Item::expr(template.clone())];
    engine.apply_items(root, &mut items).unwrap();
    expression(&items[0]).clone()
}

#[test]
fn procedure_inference_and_specialization_reuse_starlet_templates() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let items = compile(
        &mut engine,
        &root,
        r"
        *let id! = proc(x) { x };
        *let choose! = proc() { 11 };
        *let choose! = proc() { true };
        *let choose! = proc(x, y) { (x, y) };
        *let pick! = proc(x) { (x) : Int };
        *let pick! = proc(x) { (x) : Bool };
        *let unwrap! = proc(Some(x)) { x };
        *let main! = proc() {
            let left = (choose!()) : Int;
            let right = (choose!()) : Bool;
            (id!(left), id!(right), choose!(left, right), unwrap!(Some (pick!(1))), pick!(true))
        };
    ",
    )
    .unwrap();

    let identity = scheme(&items[0]);
    assert_eq!(identity.vars.len(), 1);
    let Type::Proc(params, result) = &identity.target.ty else {
        panic!("expected proc type")
    };
    assert_eq!(params, &[result.as_ref().clone()]);
    let template = &scheme(&items[7]).target.expr;
    let off = measure_specializations(false, true, || specialize(&mut engine, &root, template)).0;
    let ((miss, hit), stats) = measure_specializations(true, true, || {
        let miss = specialize(&mut engine, &root, template);
        let hit = specialize(&mut engine, &root, template);
        (miss, hit)
    });
    assert_eq!(off, miss);
    assert_eq!(miss, hit);
    assert_eq!(stats.starlet.misses, 8);
    assert_eq!(stats.starlet.hits, 8);
    let result = expression(body(&hit).last().unwrap());
    assert_eq!(result.purity, Some(Purity::Impure));
    let ExprBody::Tuple(parts) = &result.body else {
        panic!("expected tuple");
    };
    let ExprBody::Tuple(original_parts) = &expression(body(template).last().unwrap()).body else {
        panic!("expected unspecialized tuple");
    };
    for (index, params, result) in [
        (0, vec![Type::int()], Type::int()),
        (1, vec![Type::bool_()], Type::bool_()),
        (4, vec![Type::bool_()], Type::bool_()),
    ] {
        let expr = &parts[index];
        let (callee, _) = call(expr);
        let ExprBody::ProcCall(original_callee, _) = &original_parts[index].body else {
            panic!("expected unspecialized procedure call");
        };
        assert_ne!(original_callee.span, None);
        assert_eq!(callee.span, original_callee.span);
        assert_eq!(expr.span, original_parts[index].span);
        assert_eq!(expr.ty, Some(result.clone()));
        assert_eq!(callee.ty, Some(Type::proc(params, result)));
        assert!(callee.overload.is_none());
        assert_eq!(expression(&body(callee)[0]).purity, Some(Purity::Pure));
    }
    let (_, args) = call(&parts[3]);
    let ExprBody::App(_, nested) = &args[0].body else {
        panic!("expected Some application");
    };
    assert_eq!(
        call(nested).0.ty,
        Some(Type::proc(vec![Type::int()], Type::int()))
    );
}

#[test]
fn procedure_calls_use_the_resolved_import_provider() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let items = compile(
        &mut engine,
        &root,
        r"
        mod provider { *let id! = proc(x) { x }; };
        mod facade { use ::__main__::provider::id! as alias!; };
        use facade::*;
        *let via_import! = proc(x) { alias!(x) };
        *let via_paths! = proc(x) { (::__main__::provider::id!(x), provider::id!(x)) };
    ",
    )
    .unwrap();
    let provider = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME, "provider"]);
    let ids =
        engine
            .declaration_index
            .ids_in_namespace(&provider, DeclarationNamespace::Starlet, "id!");
    assert_eq!(ids.len(), 1);
    let alias = expression(&body(&scheme(&items[3]).target.expr)[0]);
    let tuple = expression(&body(&scheme(&items[4]).target.expr)[0]);
    let ExprBody::Tuple(paths) = &tuple.body else {
        panic!("expected two qualified calls");
    };
    for expr in std::iter::once(alias).chain(paths) {
        let (callee, _) = call(expr);
        let ExprBody::Var(NameOccurrence { value: Symbol::WithCandidates { declarations, .. }, .. }) = &callee.body else {
            panic!("expected declaration candidates");
        };
        assert_eq!(declarations, &ids);
    }
}

#[test]
fn procedure_trait_requirements_are_generalized_and_applied() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let declarations = r"
        trait StageThree a { stage_three: a -> a; };
        impl StageThree Int { stage_three = \x. x + 1; };
        impl StageThree Bool { stage_three = \x. !x; };
        *let constrained! = proc(x) { @{StageThree a}.stage_three (x : a) };
    ";
    let items = compile(&mut engine, &root, declarations).unwrap();
    assert_eq!(scheme(&items[3]).constraints.requires.len(), 1);
    let items = compile(
        &mut engine,
        &root,
        "*let main! = proc() { constrained!(1) };",
    )
    .unwrap();
    let specialized = specialize(&mut engine, &root, &scheme(&items[0]).target.expr);
    let (callee, _) = call(expression(&body(&specialized)[0]));
    assert_eq!(callee.ty, Some(Type::proc(vec![Type::int()], Type::int())));
    let applied = expression(&body(callee)[0]);
    let ExprBody::App(function, _) = &applied.body else {
        panic!("expected method application");
    };
    let ExprBody::FieldAccess(record, _) = &function.body else {
        panic!("expected record field");
    };
    assert!(matches!(record.body, ExprBody::Record(_)));

    let items = compile(
        &mut engine,
        &root,
        "*let bad! = proc() { constrained!(()) };",
    )
    .unwrap();
    let mut use_site = [Item::expr(scheme(&items[0]).target.expr.clone())];
    let error = engine.apply_items(&root, &mut use_site).unwrap_err();
    assert!(error.to_string().contains("StageThree"), "{error}");
}

#[test]
fn procedure_errors_follow_starlet_availability_and_overload_rules() {
    for (source, expected) in [
        ("*let use_it! = proc() { missing!() };", "missing!"),
        ("*let f! = proc() { f!() };", "MissingStarlet"),
        (
            "*let f! = proc() { g!() }; *let g! = proc() { f!() };",
            "MissingStarlet",
        ),
        (
            "*let f! = proc() { g!() }; *let g! = proc() { 1 };",
            "MissingStarlet",
        ),
        (
            "*let f! = proc() { 1 }; *let g! = proc() { f!() }; *let f! = proc() { true };",
            "MissingStarlet",
        ),
        (
            "*let f! = proc(x, y) { x }; *let g! = proc() { f!(1) };",
            "overload",
        ),
        (
            "*let f! = proc() { 1 }; *let g! = proc() { f!(1) };",
            "overload",
        ),
        (
            "*let f! = proc(x) { (x) : Bool }; *let g! = proc() { f!(1) };",
            "overload",
        ),
        (
            "*let f! = proc() { 1 }; *let f! = proc() { true }; *let g! = proc() { f!() };",
            "ambiguous",
        ),
    ] {
        let mut engine = test_engine();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let error = compile(&mut engine, &root, source).unwrap_err();
        assert!(
            error
                .to_string()
                .to_lowercase()
                .contains(&expected.to_lowercase()),
            "{source}: {error}"
        );
    }
}

#[test]
fn procedure_inspection_stops_before_lowering_root_and_discovered_children() {
    let mut engine = test_engine();
    let name = format!("stage_three_inspection_{}", std::process::id());
    let path = std::path::PathBuf::from(&name);
    std::fs::create_dir(&path).unwrap();
    struct Fixture(std::path::PathBuf);
    impl Drop for Fixture {
        fn drop(&mut self) {
            let _ = std::fs::remove_file(self.0.join("file.phx"));
            let _ = std::fs::remove_file(self.0.join("empty.phx"));
            let _ = std::fs::remove_dir(&self.0);
        }
    }
    let fixture = Fixture(path);
    let probe = |location: &str| {
        format!(
            r"*let stage3_{location}_id = \x. x; *let stage3_{location}_mark! = proc() {{ 41 }};
          let marker = 1; stage3_{location}_id (match (true) {{ false => 0 }})"
        )
    };
    let file_source = format!("/* é */ {}", probe("file"));
    let empty_source = format!("/* λ */ {}", probe("empty"));
    std::fs::write(fixture.0.join("file.phx"), &file_source).unwrap();
    std::fs::write(fixture.0.join("empty.phx"), &empty_source).unwrap();

    let root = Module::new_root(&name);
    engine.roots.add(root.clone());
    let source = format!(
        "mod inline {{ {} }}; mod file; *let from_file! = proc() {{ file::stage3_file_mark!() }}; mod empty; {}",
        probe("inline"), probe("root"),
    );
    let globals = engine.globals.len();
    let compiled = compile(&mut engine, &root, &source).unwrap();
    assert_eq!(engine.globals.len(), globals);
    assert!(engine.inference_overloads.is_none());
    let inspect = |items: &[Item]| {
        let ExprBody::App(function, _) = &expression(items.last().unwrap()).body else {
            panic!("expected application");
        };
        assert!(matches!(function.body, ExprBody::Abs(..)));
        assert_eq!(
            scheme(&items[items.len() - 3]).target.ty,
            Type::proc(vec![], Type::int())
        );
    };
    inspect(&compiled);
    let from_file = specialize(&mut engine, &root, &scheme(&compiled[2]).target.expr);
    assert_eq!(
        call(expression(&body(&from_file)[0])).0.ty,
        Some(Type::proc(vec![], Type::int())),
    );
    let parsed = parse(engine.source_map(), compiled[0].span.unwrap().source()).unwrap();
    for (index, external_source) in [(0, None), (1, Some(&file_source)), (3, Some(&empty_source))] {
        let ItemBody::Decl(Decl::Mod(original)) = &parsed[index].body else {
            panic!("expected the parsed module AST");
        };
        let ItemBody::Decl(Decl::Mod(module)) = &compiled[index].body else {
            panic!("expected the compiled module AST");
        };
        let children = module.items.as_ref().expect("compiled child items");
        inspect(children);
        assert_eq!(compiled[index].span, parsed[index].span);
        assert_eq!(module.name_span, original.name_span);
        assert_eq!(module.body_span, original.body_span);
        if let Some(external_source) = external_source {
            assert!(original.items.is_none());
            let source_id = children[0].span.unwrap().source();
            assert_ne!(source_id, parsed[0].span.unwrap().source());
            assert_eq!(engine.source_map().get(source_id).unwrap().text(), external_source);
            let external = parse(engine.source_map(), source_id).unwrap();
            assert_eq!(children.len(), external.len());
            assert_eq!(children[0].span.unwrap().range().start(), 9);
            for (compiled, parsed) in children.iter().zip(external) {
                assert_eq!(compiled.span, parsed.span);
            }
        }
    }
    let ItemBody::Decl(Decl::Mod(empty)) = &compiled[3].body else { panic!("expected module") };
    assert_eq!(empty.body_span, None);
    assert!(matches!(&compiled[1].body, ItemBody::Decl(Decl::Mod(module))
        if module.body_span.is_none() && module.items.is_some()));
}

#[test]
fn polymorphic_procedure_bodies_specialize_nested_calls() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let items = compile(
        &mut engine,
        &root,
        "
        *let id! = proc(value) { value };
        *let relay! = proc(input) { id!(input) };
        *let main! = proc() { (relay!(1), relay!(true)) };
        ",
    )
    .unwrap();

    let identity = scheme(&items[0]);
    let relay = scheme(&items[1]);
    let entry = &scheme(&items[2]).target.expr;
    for template in [identity, relay] {
        assert_eq!(template.vars.len(), 1);
        assert_eq!(template.target.expr.purity, None);
    }
    assert_eq!(entry.purity, None);
    let off = measure_specializations(false, true, || specialize(&mut engine, &root, entry)).0;
    let ((miss, hit), stats) = measure_specializations(true, true, || {
        let miss = specialize(&mut engine, &root, entry);
        let hit = specialize(&mut engine, &root, entry);
        (miss, hit)
    });
    assert_eq!(off, miss);
    assert_eq!(miss, hit);
    assert_eq!(stats.starlet.misses, 4);
    // Hitting relay retrieves its already specialized id call.
    assert_eq!(stats.starlet.hits, 2);

    let ExprBody::Proc(params, block) = &hit.body else {
        panic!("expected the entry procedure");
    };
    assert!(params.is_empty());
    assert_eq!(hit.purity, None);
    assert_eq!(hit.overload, None);
    let tuple_type = Type::Tuple(vec![Type::int(), Type::bool_()]);
    assert_eq!(hit.ty, Some(Type::proc(vec![], tuple_type.clone())));
    assert_eq!(block.ty, Some(tuple_type.clone()));
    assert_eq!(block.purity, Some(Purity::Impure));
    assert_eq!(block.overload, None);
    let tuple = expression(&body(&hit)[0]);
    assert_eq!(tuple.ty, Some(tuple_type));
    assert_eq!(tuple.purity, Some(Purity::Impure));
    assert_eq!(tuple.overload, None);
    let ExprBody::Tuple(calls) = &tuple.body else {
        panic!("expected the two relay calls");
    };
    assert_eq!(calls.len(), 2);

    for (outer, (ty, literal)) in calls
        .iter()
        .zip([(Type::int(), Lit::Int(1)), (Type::bool_(), Lit::Bool(true))])
    {
        let (relay_callee, args) = call(outer);
        let [arg] = args else {
            panic!("expected one relay argument")
        };
        assert!(matches!(&arg.body, ExprBody::Lit(actual) if actual == &literal));
        assert_eq!(arg.ty.as_ref(), Some(&ty));
        assert_eq!(arg.purity, Some(Purity::Pure));
        assert_eq!(arg.overload, None);

        let nested = expression(&body(relay_callee)[0]);
        let (id_callee, args) = call(nested);
        let [arg] = args else {
            panic!("expected one id argument")
        };
        assert!(matches!(&arg.body, ExprBody::Var(NameOccurrence { value: Symbol::Local(name), .. }) if name == "input"));
        assert_eq!(arg.ty.as_ref(), Some(&ty));
        assert_eq!(arg.purity, Some(Purity::Pure));
        assert_eq!(arg.overload, None);

        for (invocation, callee, template, param, purity) in [
            (outer, relay_callee, relay, "input", Purity::Impure),
            (nested, id_callee, identity, "value", Purity::Pure),
        ] {
            assert_eq!(invocation.ty.as_ref(), Some(&ty));
            assert_eq!(invocation.overload, None);
            assert_eq!(callee.ty, Some(Type::proc(vec![ty.clone()], ty.clone())));
            assert_eq!(callee.overload, None);
            let ExprBody::Proc(params, block) = &callee.body else {
                panic!("expected a concrete procedure");
            };
            let [actual_param] = params.as_slice() else {
                panic!("expected one parameter");
            };
            assert!(matches!(&actual_param.body, PatBody::Var(name) if name.value == Symbol::local(param)));
            let ExprBody::Proc(original_params, original_block) = &template.target.expr.body else {
                panic!("expected a procedure template");
            };
            assert_eq!(params, original_params);
            assert_eq!(block.span, original_block.span);
            assert_eq!(block.ty.as_ref(), Some(&ty));
            assert_eq!(block.purity, Some(purity));
            assert_eq!(block.overload, None);
        }

        let result = expression(&body(id_callee)[0]);
        assert!(matches!(&result.body, ExprBody::Var(NameOccurrence { value: Symbol::Local(name), .. }) if name == "value"));
        assert_eq!(result.ty.as_ref(), Some(&ty));
        assert_eq!(result.purity, Some(Purity::Pure));
        assert_eq!(result.overload, None);
    }
}

#[test]
fn procedure_call_types_survive_inference_of_wrapped_accesses() {
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let items = compile(
        &mut engine,
        &root,
        "
        type WrappedTuple = (Int, Bool);
        type WrappedRecord = @{ value: Int };
        type WrappedArray = @[Int];
        *let tuple! = proc() { WrappedTuple(1, true) };
        *let record! = proc() { WrappedRecord@{value=2} };
        *let array! = proc() { WrappedArray@[3] };
        *let read! = proc() { ((tuple!()).0, (record!()).value, (array!())[0]) };
        ",
    )
    .unwrap();
    assert_eq!(
        scheme(&items[6]).target.ty,
        Type::proc(vec![], Type::Tuple(vec![Type::int(); 3])),
    );
}

#[test]
fn starlet_name_spans_survive_resolution_and_generalization() {
    use crate::reference_resolution::ResolvedItemBody;
    use crate::typesys::{ApplySubst, RenameForPretty, Repr, Subst, VarNameMap};

    let source = r"/* é */ *let /* α */ value_id /* gap */ = \x. x;
*let /* β */ proc_id! /* gap */ = proc(x) { x };";
    let mut engine = test_engine();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let compiled = compile(&mut engine, &root, source).unwrap();
    let parsed = parse(engine.source_map(), compiled[0].span.unwrap().source()).unwrap();

    let path = root.borrow().path();
    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &path, &mut types);
    let resolved = resolver.resolve_module_tree(&parsed, &Default::default()).unwrap();

    let check = |span: Option<crate::source::SourceSpan>, start: usize, text: &str| {
        let span = crate::api::parse_test::offsets(span);
        assert_eq!(span, (start, start + text.len()), "{text}");
        assert_eq!(&source[span.0..span.1], text);
    };
    for (i, (name_start, name, item_start, item, expr_start, expr)) in [
        (23, "value_id", 9, r"*let /* α */ value_id /* gap */ = \x. x", 44, r"\x. x"),
        (65, "proc_id!", 51, "*let /* β */ proc_id! /* gap */ = proc(x) { x }", 86, "proc(x) { x }"),
    ].into_iter().enumerate() {
        let ItemBody::Decl(Decl::RawStarlet(raw)) = &parsed[i].body else { panic!("expected raw starlet") };
        let ResolvedItemBody::Starlet(named) = &resolved[i].body else { panic!("expected named starlet") };
        let scheme = scheme(&compiled[i]);
        check(parsed[i].span, item_start, item);
        check(raw.name_span, name_start, name);
        check(raw.expr.span, expr_start, expr);
        assert_eq!(resolved[i].span, parsed[i].span);
        assert_eq!(compiled[i].span, parsed[i].span);
        assert_eq!(named.name_span, raw.name_span);
        assert_eq!(named.expr.span, raw.expr.span);
        assert_eq!(scheme.target.name_span, raw.name_span);
        assert_eq!(scheme.target.expr.span, raw.expr.span);
        assert_eq!(scheme.vars.len(), 1);

        let (_, instantiated) = scheme.instantiate(&mut engine.ctx);
        let normalized = scheme.target.repr(&mut engine.ctx);
        let renamed = scheme.target.rename_var(&mut VarNameMap::new());
        let substituted = scheme.target.apply_subst(&Subst::from([(scheme.vars[0], Type::int())]));
        assert_ne!(instantiated.ty, scheme.target.ty);
        assert_ne!(substituted.ty, scheme.target.ty);
        for starlet in [&instantiated, &normalized, &renamed, &substituted] {
            assert_eq!(starlet.name_span, raw.name_span);
            assert_eq!(starlet.expr.span, raw.expr.span);
        }

        let mut relocated = scheme.clone();
        relocated.target.name_span = None;
        assert_ne!(relocated.target, scheme.target);
        assert_eq!(relocated.pretty(), scheme.pretty());
        assert_eq!(relocated.pretty_all(), scheme.pretty_all());
        assert_eq!(format!("{relocated:?}"), format!("{scheme:?}"));
        assert_eq!(relocated.target.to_string(), scheme.target.to_string());
    }
}
