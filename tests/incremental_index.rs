use phox::api::{DeclarationNamespace as Ns};
use phox::module::Path;

#[test]
fn disjoint_submissions_keep_declarations_and_import_bindings() {
    let mut engine = test_support::engine();
    engine
        .run(
            "mod e1_provider { let e1_value = 4; }; \
         use e1_provider::e1_value as e1_imported; \
         let e1_previous = e1_imported;",
        )
        .unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    let occurrence = imports
        .bindings_in(&root)
        .iter()
        .position(|binding| binding.local_name.as_deref() == Some("e1_imported"))
        .unwrap();
    let binding = imports.binding_id(&root, occurrence).unwrap();
    let providers = imports.providers(&binding).to_vec();
    let previous = engine.declaration_index().ids_named(&root, "e1_previous");

    let (value, _) = engine
        .run(
            "let e1_added = e1_previous + e1_imported; \
         use e1_provider::e1_value as e1_imported_again; \
         e1_added + e1_imported_again",
        )
        .unwrap();
    assert_eq!(format!("{value}"), "12");
    assert_eq!(
        engine.declaration_index().ids_named(&root, "e1_previous"),
        previous
    );
    assert_eq!(
        engine
            .declaration_index()
            .lookup(&root, Ns::Value, "e1_added")
            .len(),
        1
    );
    assert_eq!(engine.import_index().providers(&binding), providers);
    let imports = engine.import_index();
    let occurrence = imports
        .bindings_in(&root)
        .iter()
        .position(|binding| binding.local_name.as_deref() == Some("e1_imported_again"))
        .unwrap();
    let new_binding = imports.binding_id(&root, occurrence).unwrap();
    assert_eq!(imports.providers(&new_binding), providers);
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}

#[test]
fn public_item_entry_points_reject_existing_globals() {
    let mut engine = test_support::engine();
    engine.run("let public_existing = 1; 0").unwrap();
    let root = engine.roots.get("__main__").unwrap();
    for entry in 0..2 {
        let mut items = test_support::parse_in(&mut engine, "let public_existing = true; 0").unwrap();
        let error = match entry {
            0 => engine.run_mod(&root, "let public_existing = true; 0").unwrap_err(),
            _ => engine.run_items(&root, &mut items).unwrap_err(),
        };
        assert!(error.to_string().contains("duplicate Value"), "{error}");
    }
    assert_eq!(engine.run("public_existing").unwrap().0.to_string(), "1");
}

#[test]
fn source_and_parser_equivalent_items_share_submission_processing() {
    let mut source = test_support::engine();
    let mut ast = test_support::engine();
    let root = ast.roots.get("__main__").unwrap();
    for input in [
        "mod submit_child { let value = 41; }; use submit_child::value as imported; 0",
        "let answer = imported + 1; answer",
    ] {
        let (source_value, source_type) = source.run(input).unwrap();
        let mut items = test_support::parse_in(&mut ast, input).unwrap();
        let (ast_value, ast_type) = ast.run_items(&root, &mut items).unwrap();
        assert_eq!(source_value.to_string(), ast_value.to_string());
        assert_eq!(source_type.to_string(), ast_type.to_string());
    }
    assert!(ast.run("let answer = true; 0").is_err());
}

#[test]
fn corrected_declaration_after_failed_submission() {
    let mut engine = test_support::engine();
    assert!(engine.run("let retry_name = unknown_retry; 0").is_err());
    let (value, _) = engine.run("let retry_name = 42; retry_name").unwrap();
    assert_eq!(value.to_string(), "42");
}

#[test]
fn submission_conflicts_are_checked_before_engine_or_cache_changes() {
    let mut engine = test_support::engine();
    engine.run(r"*let conflict_cache_id = \x. x; let retained_value = 41; 0").unwrap();
    engine.run("conflict_cache_id 1").unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let original = engine.declaration_index().ids_named(&root, "retained_value");
    for (source, diagnostic) in [
        ("let x = 1; let x = true; 0", "duplicate Declaration(Value)"),
        ("type T = A; type T = B; 0", "duplicate Declaration(TypeConstructor)"),
        ("type A = Shared; type B = Shared; 0", "duplicate Declaration(ValueConstructor)"),
        ("trait T a { f : a; }; trait T a { g : a; }; 0", "duplicate Declaration(Trait)"),
        ("mod repeated; mod repeated; 0", "duplicate Module"),
        ("mod outer { let x = 1; let x = 2; }; 0", "duplicate Declaration(Value)"),
        ("mod outer { mod inner { type T = A; type T = B; }; }; 0", "duplicate Declaration(TypeConstructor)"),
    ] {
        let error = engine.run(source).unwrap_err().to_string();
        assert!(error.contains(diagnostic), "{source}: {error}");
        assert_eq!(engine.declaration_index().ids_named(&root, "retained_value"), original);
        assert_eq!(engine.run("conflict_cache_id retained_value").unwrap().0.to_string(), "41");
        assert!(engine.run("retained_value").is_ok());
    }
    engine.run(r#"
        type Dual = Dual;
        trait First a { shared : a -> a; };
        trait Second a { shared : a -> a; };
        *let allowed_choice = \x. (x) : Int;
        *let allowed_choice = \x. (x) : Bool;
        let shadow = 1;
        (\shadow. shadow) 2
    "#).unwrap();
    assert_eq!(engine.run("allowed_choice true").unwrap().0.to_string(), "true");
    assert_eq!(engine.run("shadow").unwrap().0.to_string(), "1");
}

#[test]
fn rollback_allows_corrected_declarations_and_preserves_existing_overloads() {
    let mut engine = test_support::engine();
    engine.run(r"*let rollback_pick = \x. (x) : Int;").unwrap();
    for (bad, good, value) in [
        (
            r"*let rollback_pick = \x. 1 true;",
            r"*let rollback_pick = \x. (x) : Bool; (rollback_pick 7, rollback_pick true)",
            "(7, true)",
        ),
        (
            "let rollback_value = 1 true;",
            "let rollback_value = 7; rollback_value",
            "7",
        ),
        (
            r"let rec rollback_rec = \x. missing_rollback;",
            r"let rec rollback_rec = \x. x; rollback_rec 7",
            "7",
        ),
        (
            "let (rollback_a, rollback_b) = 1;",
            "let (rollback_a, rollback_b) = (7, 8); (rollback_a, rollback_b)",
            "(7, 8)",
        ),
        (
            "type RollbackTy = RollbackCon MissingRollback;",
            "type RollbackTy = RollbackCon Int; match(RollbackCon 7) { RollbackCon x => x }",
            "7",
        ),
        (
            "trait RollbackTr a { rollback_member: MissingRollback -> a; };",
            r"trait RollbackTr a { rollback_member: a -> a; }; impl RollbackTr Int { rollback_member = \x. x; }; rollback_member 7",
            "7",
        ),
        (
            r"impl RollbackTr Bool { rollback_member = \x. 1; };",
            r"impl RollbackTr Bool { rollback_member = \x. x; }; (rollback_member 7, rollback_member true)",
            "(7, true)",
        ),
        (
            "mod rollback_child { let first = 1; let second = 1 true; };",
            "mod rollback_child { let first = 7; }; rollback_child::first",
            "7",
        ),
    ] {
        assert!(engine.run(bad).is_err(), "{bad}");
        assert_eq!(engine.run(good).unwrap().0.to_string(), value, "{good}");
    }
}

#[test]
fn rollback_restores_shared_environments_aliases_and_globals() {
    use phox::module::{ModuleExt, Symbol};

    let mut engine = test_support::engine();
    engine
        .run(
            "
        mod rollback_provider { let first = 7; let second = 8; };
        use rollback_provider::first as rollback_existing;
    ",
        )
        .unwrap();
    let module = engine.roots.get("__main__").unwrap();
    let path = module.borrow().path();
    let symbols = engine.get_symbol_env(&module);
    let externs = engine.get_extern_symbol_env(&module);
    let infer = engine.get_infer_ctx(&module);
    let old_symbols = symbols.clone_map();
    let old_externs = externs.clone_map();
    let old_aliases = module.borrow().using.clone();
    let old_globals = engine.globals.clone();
    let old_infer = infer.clone_inner();
    let old_type_parents = engine.ctx.ty.parent.clone();
    let old_type_bindings = engine.ctx.ty.binding.clone();
    let index = engine.import_index();
    let position = index
        .bindings_in(&path)
        .iter()
        .position(|b| b.local_name.as_deref() == Some("rollback_existing"))
        .unwrap();
    let import = index.binding_id(&path, position).unwrap();
    let providers = index.providers(&import).to_vec();

    for (input, error) in [
        ("use rollback_provider::{second as rollback_new, missing as rollback_missing};", "cannot resolve path"),
        ("use rollback_provider::second as rollback_existing;", "already used"),
        ("let rollback_prefix = 10; mod rollback_nested { let child = 20; }; let rollback_fail = 1 true; let rollback_tail = 30;", "type mismatch"),
        ("let rollback_prefix = 10; let rollback_tail = 30; match(1) { 0 => 0 }", "non-exhaustive match"),
        ("let rollback_prefix = 10; () + ()", "no matching overload"),
    ] {
        let mut items = test_support::parse_in(&mut engine, input).unwrap();
        let original = items.clone();
        let failure = engine.run_items(&module, &mut items).unwrap_err();
        assert!(failure.contains(error), "{input}: {failure}");
        assert_eq!(items, original);
        assert_eq!(module.borrow().using, old_aliases);
        assert!(module.get_submod("rollback_nested").is_none());
        assert!(engine.import_index().lookup(&path, "rollback_new").is_empty());
        assert_eq!(engine.import_index().providers(&import), providers);
        assert_eq!(symbols.clone_map(), old_symbols);
        assert_eq!(externs.clone_map(), old_externs);
        let restored = infer.clone_inner();
        assert_eq!(restored.type_env, old_infer.type_env);
        assert_eq!(restored.kind_env, old_infer.kind_env);
        assert_eq!(restored.trait_member_env, old_infer.trait_member_env);
        assert_eq!(engine.ctx.ty.parent, old_type_parents);
        assert_eq!(engine.ctx.ty.binding, old_type_bindings);
        assert_eq!(engine.globals, old_globals);
        for name in ["rollback_prefix", "rollback_fail", "rollback_tail"] {
            assert!(engine.declaration_index().ids_named(&path, name).is_empty());
        }
    }
    {
        let module_view = module.borrow();
        let infer_view = infer.inner.borrow();
        let error = engine.run("missing_rollback_read_view").unwrap_err();
        assert!(error.contains("unbound variable"));
        assert_eq!(module_view.using, old_aliases);
        assert_eq!(infer_view.type_env, old_infer.type_env);
    }
    assert_eq!(engine.run("
        use rollback_provider::second as rollback_new;
        mod rollback_nested { let child = 20; };
        let rollback_prefix = 10; let rollback_fail = 11; let rollback_tail = 12;
        (rollback_existing, rollback_new, rollback_nested::child, rollback_prefix, rollback_fail, rollback_tail)
    ").unwrap().0.to_string(), "(7, 8, 20, 10, 11, 12)");
    assert!(infer
        .get_type_scheme(&Symbol::Unique(path.concat_str(&["rollback_prefix"])))
        .is_some());
}

#[test]
fn rollback_discards_preceding_registrations_and_does_not_reuse_declaration_ids() {
    use phox::api::DeclarationId;

    let mut engine = test_support::engine();
    let root = Path::absolute(vec!["__main__"]);
    let child = root.concat_str(&["rollback_ids_child"]);
    engine
        .run("trait RollbackIds a { rollback_ids_member: a -> a; };")
        .unwrap();
    let member = engine
        .declaration_index()
        .ids_named(&root, "rollback_ids_member")[0]
        .clone();
    let abandoned = DeclarationId {
        module: root.clone(),
        occurrence: member.occurrence + 1,
    };
    let abandoned_child = DeclarationId {
        module: child.clone(),
        occurrence: 0,
    };
    let old_impls = engine.impl_env().iter().count();
    let old_starlets = engine.starlet_env().iter().count();
    assert!(engine
        .run(
            r"
        *let rollback_ids_star = \x. x;
        type RollbackIdsType = RollbackIdsCon Int;
        trait RollbackOther a { rollback_other: a -> a; };
        impl RollbackIds Int { rollback_ids_member = \x. x; };
        mod rollback_ids_child { let value = 20; };
        let rollback_ids_fail = 1 true;
    "
        )
        .unwrap_err()
        .contains("type mismatch"));
    assert!(engine.declaration_index().get(&abandoned).is_none());
    assert!(engine.declaration_index().get(&abandoned_child).is_none());
    assert_eq!(engine.impl_env().iter().count(), old_impls);
    assert_eq!(engine.starlet_env().iter().count(), old_starlets);

    let (value, _) = engine
        .run(
            r"
        *let rollback_ids_star = \x. x;
        type RollbackIdsType = RollbackIdsCon Int;
        trait RollbackOther a { rollback_other: a -> a; };
        impl RollbackIds Int { rollback_ids_member = \x. x; };
        mod rollback_ids_child { let value = 21; };
        match(RollbackIdsCon (rollback_ids_star rollback_ids_child::value)) {
            RollbackIdsCon x => rollback_ids_member x
        }
    ",
        )
        .unwrap();
    assert_eq!(value.to_string(), "21");
    let declarations = engine.declaration_index();
    assert_eq!(
        declarations.ids_named(&root, "rollback_ids_member"),
        [member.clone()]
    );
    assert_eq!(
        declarations.get(&member).unwrap().name,
        "rollback_ids_member"
    );
    assert!(declarations.get(&abandoned).is_none());
    assert!(declarations.get(&abandoned_child).is_none());
}

#[test]
fn rollback_on_existing_child_restores_it_and_preserves_borrowed_descendants() {
    use phox::module::{ModuleExt, Symbol};
    use std::rc::Rc;

    let mut engine = test_support::engine();
    engine
        .run(
            "
        mod rollback_outer {
            mod retained {
                mod deep { let value = 7; };
            };
            use retained::deep::value as previous;
        };
    ",
        )
        .unwrap();

    let root = engine.roots.get("__main__").unwrap();
    let outer = root.get_submod("rollback_outer").unwrap();
    let retained = outer.get_submod("retained").unwrap();
    let deep = retained.get_submod("deep").unwrap();
    let outer_path = outer.borrow().path();
    let deep_path = deep.borrow().path();
    let deep_symbol = Symbol::Unique(deep_path.concat_str(&["value"]));
    let infer = engine.get_infer_ctx(&outer);
    let deep_infer = engine.get_infer_ctx(&deep);
    let symbols = engine.get_symbol_env(&outer);
    let old_symbols = symbols.clone_map();
    let old_aliases = outer.borrow().using.clone();
    let old_members = outer.borrow().trait_members.clone();
    let old_globals = engine.globals.clone();
    let old_type_env = infer.clone_inner().type_env;
    let old_id = engine.declaration_index().ids_named(&deep_path, "value");

    {
        let retained_view = retained.borrow();
        let deep_view = deep.borrow();
        let deep_type_view = deep_infer.inner.borrow();
        let error = engine
            .run_mod(
                &outer,
                "
            use retained::deep::value as transient_alias;
            trait RollbackNested a { rollback_nested_member: a -> a; };
            mod transient { mod deeper { let value = 8; }; };
            let temporary = transient_alias;
            match(1) { 0 => 0 }
        ",
            )
            .unwrap_err();
        assert!(error.contains("non-exhaustive match"), "{error}");
        assert_eq!(retained_view.path(), outer_path.concat_str(&["retained"]));
        assert_eq!(deep_view.path(), deep_path);
        assert!(deep_type_view.type_env.contains_key(&deep_symbol));
    }

    assert!(Rc::ptr_eq(
        &outer,
        &root.get_submod("rollback_outer").unwrap()
    ));
    assert!(Rc::ptr_eq(
        &retained,
        &outer.get_submod("retained").unwrap()
    ));
    assert!(Rc::ptr_eq(&deep, &retained.get_submod("deep").unwrap()));
    assert!(outer.get_submod("transient").is_none());
    assert_eq!(outer.borrow().using, old_aliases);
    assert_eq!(outer.borrow().trait_members, old_members);
    assert_eq!(symbols.clone_map(), old_symbols);
    assert_eq!(infer.clone_inner().type_env, old_type_env);
    assert_eq!(engine.globals, old_globals);
    assert_eq!(
        engine.declaration_index().ids_named(&deep_path, "value"),
        old_id
    );
    assert!(engine
        .import_index()
        .lookup(&outer_path, "transient_alias")
        .is_empty());
    assert!(engine
        .declaration_index()
        .ids_named(&outer_path, "RollbackNested")
        .is_empty());
    assert!(engine
        .declaration_index()
        .ids_named(&outer_path.concat_str(&["transient", "deeper"]), "value")
        .is_empty());

    let (value, _) = engine
        .run_mod(
            &outer,
            "
        use retained::deep::value as transient_alias;
        trait RollbackNested a { rollback_nested_member: a -> a; };
        mod transient { mod deeper { let value = 8; }; };
        let temporary = transient_alias;
        (previous, temporary, transient::deeper::value)
    ",
        )
        .unwrap();
    assert_eq!(value.to_string(), "(7, 7, 8)");
}
