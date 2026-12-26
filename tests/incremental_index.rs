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
        let mut items = phox::api::parse_items("let public_existing = true; 0").unwrap();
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
        let mut items = phox::api::parse_items(input).unwrap();
        let (ast_value, ast_type) = ast.run_items(&root, &mut items).unwrap();
        assert_eq!(source_value.to_string(), ast_value.to_string());
        assert_eq!(source_type.to_string(), ast_type.to_string());
    }
    assert!(ast.run("let answer = true; 0").is_err());
}

// The index is currently updated before resolution. A failed declaration can
// therefore block a corrected submission until the engine is replaced.
#[test]
#[ignore = "known issue: failed submissions can leave indexed declarations"]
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
        ("mod repeated {}; mod repeated {}; 0", "duplicate Module"),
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
fn file_backed_nested_conflicts_leave_submission_state_untouched() {
    use phox::module::{Module, ModuleExt};
    struct Fixture(std::path::PathBuf);
    impl Drop for Fixture {
        fn drop(&mut self) {
            let _ = std::fs::remove_dir_all(&self.0);
        }
    }

    let name = format!("e6e5_conflict_fixture_{}", std::process::id());
    let dir = std::path::PathBuf::from(&name);
    std::fs::create_dir(&dir).unwrap();
    let _fixture = Fixture(dir.clone());
    std::fs::write(
        dir.join("outer.phx"),
        "mod inner { type First = Shared; type Second = Shared; }; 0",
    ).unwrap();

    let mut engine = test_support::engine();
    engine.run(r"*let file_conflict_id = \x. x; let before_file_conflict = 7; 0").unwrap();
    engine.run("file_conflict_id 1").unwrap();
    let module = Module::new_root(&name);
    engine.roots.add(module.clone());
    let error = engine.run_mod(&module, "mod outer; 0").unwrap_err().to_string();
    assert!(error.contains("duplicate Declaration(ValueConstructor)") && error.contains("inner"), "{error}");
    assert!(module.get_submod("outer").is_none());
    assert!(engine.declaration_index().ids_named(&module.borrow().path(), "Shared").is_empty());
    assert_eq!(engine.run("file_conflict_id before_file_conflict").unwrap().0.to_string(), "7");
}
