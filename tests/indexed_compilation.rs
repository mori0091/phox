use phox::api::PhoxEngine;

#[test]
fn indexed_ordinary_values_reach_inference_and_vm() {
    let mut engine = PhoxEngine::new();
    engine
        .run(
            r#"
        mod provider_e4 {
            let answer_e4 = 42;
            let foreign_id_e4 = \x. x;
            type ForeignBoxE4 = BoxValE4 Int;
        };
        mod facade_e4 { use ::__main__::provider_e4::*; };
        use ::__main__::facade_e4::foreign_id_e4 as alias_e4;
        use ::__main__::facade_e4::BoxValE4 as AliasBoxE4;
        type BoxE4 = BoxE4 Int;
        0
    "#,
        )
        .unwrap();

    let (value, scheme) = engine
        .run_with_indexed_resolution(
            r#"
        let id_e4 = \x. x;
        let unwrap_e4 = \BoxE4 x. x;
        let result_e4 = id_e4 (unwrap_e4 (BoxE4 ::__main__::provider_e4::answer_e4));
        result_e4
    "#,
        )
        .unwrap();
    assert_eq!(value.to_string(), "42");
    assert_eq!(scheme.to_string(), "Int");

    // The same imported scheme is instantiated independently at each use.
    let (value, scheme) = engine
        .run_with_indexed_resolution(
            r#"
        let first_e4 = alias_e4 17;
        let second_e4 = alias_e4 true;
        let unpack_e4 = \AliasBoxE4 x. x;
        if (second_e4)  unpack_e4 (AliasBoxE4 first_e4) else 0
    "#,
        )
        .unwrap();
    assert_eq!(value.to_string(), "17");
    assert_eq!(scheme.to_string(), "Int");

    // A recursive reference resolves to its own top-level binding.
    let (value, scheme) = engine
        .run_with_indexed_resolution(
            r#"
        let rec recur_e4 = \b. if (b) 9 else recur_e4 true;
        recur_e4 false
    "#,
        )
        .unwrap();
    assert_eq!(value.to_string(), "9");
    assert_eq!(scheme.to_string(), "Int");
    assert_eq!(engine.run("recur_e4 true").unwrap().0.to_string(), "9");

    // Character and string literals contain canonical constructor symbols
    // synthesized by the parser.
    for literal in ["'a'", r#""hello""#] {
        let (indexed, indexed_scheme) = engine.run_with_indexed_resolution(literal).unwrap();
        let (legacy, legacy_scheme) = engine.run(literal).unwrap();
        assert_eq!(indexed.to_string(), legacy.to_string());
        assert_eq!(indexed_scheme.to_string(), legacy_scheme.to_string());
    }

    // The ordinary compiler can still resolve a binding added by the new path.
    let (value, _) = engine.run("result_e4").unwrap();
    assert_eq!(value.to_string(), "42");

    let (value, _) = engine
        .run_with_indexed_resolution("{ let x = 1; let f = \\x. x; f 7 }")
        .unwrap();
    assert_eq!(value.to_string(), "7");

    // Unsupported constructs are diagnosed before inference begins.
    assert!(engine
        .run_with_indexed_resolution("let rejected_e4 = 1; 1 + 2")
        .is_err());
    assert!(engine.run_with_indexed_resolution("rejected_e4").is_err());
    assert!(engine
        .run_with_indexed_resolution("type UnsupportedE4 = UnsupportedE4;")
        .is_err());
    // The default path is restored even after an error.
    assert_eq!(engine.run("1 + 2").unwrap().0.to_string(), "3");
    // A retained import route must not silently read the new declaration's type.
    engine
        .run(
            r#"
        mod retired_provider_e4 { let old_e4 = 5; };
        use ::__main__::retired_provider_e4::old_e4 as saved_e4;
        0
    "#,
        )
        .unwrap();
    let provider_path =
        phox::module::Path::absolute(vec!["__main__", "retired_provider_e4", "old_e4"]);
    let old = engine.declaration_index().ids_at_path(&provider_path);
    assert_eq!(old.len(), 1);
    engine
        .run("mod retired_provider_e4 { let old_e4 = true; }; 0")
        .unwrap();
    let active = engine.declaration_index().ids_at_path(&provider_path);
    assert_eq!(active.len(), 1);
    assert_ne!(old, active);
    assert!(matches!(
        engine.provider_type_info(&old[0]),
        Err(phox::api::ProviderTypeError::InactiveDeclaration(_))
    ));
    let error = engine.run_with_indexed_resolution("saved_e4").unwrap_err();
    assert!(
        error.to_string().contains("inactive indexed provider"),
        "{error}"
    );
    // Nonrecursive bindings do not acquire a type before their initializer.
    // Name resolution can see indexed forward declarations, but inference
    // still rejects references whose schemes have not been registered.
    for source in [
        "let self_ref_e4 = self_ref_e4; 0",
        "let forward_ref_e4 = later_ref_e4; let later_ref_e4 = 1; 0",
        r"let self_function_e4 = \x. self_function_e4 x; 0",
    ] {
        let error = engine.run_with_indexed_resolution(source).unwrap_err();
        assert!(error.to_string().contains("unbound variable"), "{error}");
    }
    for source in [
        "let legacy_self_e4 = legacy_self_e4; 0",
        "let legacy_forward_e4 = legacy_later_e4; let legacy_later_e4 = 1; 0",
    ] {
        let error = engine.run(source).unwrap_err();
        assert!(error.to_string().contains("unbound variable"), "{error}");
    }

    // An older REPL scheme must not make a reference to a later occurrence
    // in this input appear initialized.
    engine.run("let previous_e4 = 1; 0").unwrap();
    let error = engine
        .run_with_indexed_resolution("let early_e4 = previous_e4; let previous_e4 = true; 0")
        .unwrap_err();
    assert!(error.to_string().contains("unbound variable"), "{error}");
}
