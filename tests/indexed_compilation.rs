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
        .run_with_indexed_resolution("trait UnsupportedRecordE4 a { field_e4 : a -> a; }; @{UnsupportedRecordE4 Int}")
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

#[test]
fn indexed_declarations_modules_and_type_annotations() {
    let mut engine = PhoxEngine::new();
    let (value, scheme) = engine.run_with_indexed_resolution(r#"
        mod model_e4b {
            type BoxE4b a = WrapE4b a;
            let wrap_e4b = \x. WrapE4b x;
        };
        mod facade_e4b { use ::__main__::model_e4b::*; };
        use facade_e4b as m_e4b;
        use facade_e4b::BoxE4b as AliasBoxE4b;
        use facade_e4b::WrapE4b as AliasWrapE4b;
        let unwrap_e4b = \AliasWrapE4b x. x;
        let annotated_e4b = (m_e4b::wrap_e4b 23) : (AliasBoxE4b Int);
        unwrap_e4b annotated_e4b
    "#).unwrap();
    assert_eq!(value.to_string(), "23");
    assert_eq!(scheme.to_string(), "Int");
    assert_eq!(engine.run("unwrap_e4b annotated_e4b").unwrap().0.to_string(), "23");

    let (value, _) = engine.run_with_indexed_resolution(r#"
        trait IdentityE4b a { identity_e4b : a -> a; };
        impl IdentityE4b Int { identity_e4b = \x. x; };
        4
    "#).unwrap();
    assert_eq!(value.to_string(), "4");
    // Legacy resolution can see the newly registered trait and impl.
    assert_eq!(engine.run("identity_e4b 8").unwrap().0.to_string(), "8");

    engine.run_with_indexed_resolution(r#"
        mod contract_e4b { trait RemoteE4b a { remote_e4b : a -> a; }; };
        use contract_e4b::RemoteE4b as AliasRemoteE4b;
        impl AliasRemoteE4b Bool { remote_e4b = \x. x; };
        0
    "#).unwrap();
    assert_eq!(engine.run("use contract_e4b::*; remote_e4b true").unwrap().0.to_string(), "true");

    // Declaration processing associates each Starlet occurrence with its
    // inferred template. Indexed overload use remains gated until E4c.
    engine.run_with_indexed_resolution(r#"
        *let choice_e4b = \x. (x) : Int;
        *let choice_e4b = \x. (x) : Bool;
        0
    "#).unwrap();
    assert_eq!(engine.run("(choice_e4b 3, choice_e4b true)").unwrap().0.to_string(), "(3, true)");
    assert!(engine.run_with_indexed_resolution("let bad_annot_e4b = (1) : Bool; 0").is_err());
}

#[test]
fn indexed_global_destructuring_matches_and_registers_each_binding() {
    let mut engine = PhoxEngine::new();
    let (value, scheme) = engine.run_with_indexed_resolution(r#"
        type WrapPairE4b a = PairE4b a;
        let (PairE4b (x_e4b, y_e4b), z_e4b) = (PairE4b (11, 12), 13);
        (x_e4b, y_e4b, z_e4b)
    "#).unwrap();
    assert_eq!(value.to_string(), "(11, 12, 13)");
    assert_eq!(scheme.to_string(), "(Int, Int, Int)");
    assert_eq!(engine.run("y_e4b").unwrap().0.to_string(), "12");

    // Like ordinary top-level globals, bound projections run on access.
    let (value, _) = engine.run_with_indexed_resolution("let (unused_e4b, 0) = (1, 2); 7").unwrap();
    assert_eq!(value.to_string(), "7");

    let error = engine.run_with_indexed_resolution("let (x_e4b, 0) = (1, 2); x_e4b").unwrap_err();
    assert!(error.to_string().contains("non-exhaustive match"), "{error}");

    let error = engine.run_with_indexed_resolution("let 0 = 1; 7").unwrap_err();
    assert!(error.to_string().contains("non-exhaustive match"), "{error}");
}

#[test]
fn indexed_declarations_preserve_source_order() {
    let mut engine = PhoxEngine::new();
    let (value, _) = engine.run_with_indexed_resolution(r#"
        mod a_e4b { type T = A; let x = A; };
        mod b_e4b { use ::__main__::a_e4b::*; let y = x; };
        let rec f_e4b = \b. if (b) b_e4b::y else f_e4b true;
        f_e4b false
    "#).unwrap();
    assert_eq!(value.to_string(), "A");
    assert!(engine.run_with_indexed_resolution(
        "mod early_e4b { let x = ::__main__::late_e4b::y; }; mod late_e4b { let y = 1; }; 0"
    ).is_err());
}

#[test]
fn forward_type_kinds_use_the_new_occurrence_and_legacy_destructuring_works() {
    use phox::module::{ModuleExt, Path, Symbol};
    use phox::typesys::{Kind, Type, TypeExpr};

    let mut engine = PhoxEngine::new();
    let (value, _) = engine.run(r#"
        type LegacyPairE4b a = LegacyWrapE4b a;
        let (LegacyWrapE4b left_e4b, right_e4b) = (LegacyWrapE4b 17, 25);
        (left_e4b, right_e4b)
    "#).unwrap();
    assert_eq!(value.to_string(), "(17, 25)");
    assert_eq!(engine.run("left_e4b").unwrap().0.to_string(), "17");
    let error = engine.run("let (bad_legacy_e4b, 0) = (1, 2); bad_legacy_e4b").unwrap_err();
    assert!(error.to_string().contains("non-exhaustive match"), "{error}");

    // A previous submission has a different kind for the same canonical name.
    engine.run("type FutureE4b = OldFutureE4b; 0").unwrap();
    let root = engine.roots.get("__main__").unwrap();
    let symbol = Symbol::Unique(Path::absolute(vec!["__main__", "FutureE4b"]));
    assert_eq!(engine.get_infer_ctx(&root).get_kind(&symbol), Some(Kind::Type));
    engine.run_with_indexed_resolution(r#"
        mod early_kind_e4b {
            type HolderE4b = HoldE4b (::__main__::FutureE4b Int);
        };
        type ForwardE4b = ForwardWrapE4b (FutureE4b Int);
        type FutureE4b a = NewFutureE4b a;
        0
    "#).unwrap();

    let child = root.get_submod("early_kind_e4b").unwrap();
    let expected = Kind::Fun(Box::new(Kind::Type), Box::new(Kind::Type));
    assert_eq!(engine.get_infer_ctx(&root).get_kind(&symbol), Some(expected.clone()));
    assert_eq!(engine.get_infer_ctx(&child).get_kind(&symbol), Some(expected));
    let wrap = Symbol::Unique(Path::absolute(vec!["__main__", "ForwardWrapE4b"]));
    let forward = Symbol::Unique(Path::absolute(vec!["__main__", "ForwardE4b"]));
    let argument = Type::app(TypeExpr::Ty(Type::Con(symbol)), TypeExpr::Ty(Type::int()));
    assert_eq!(engine.get_infer_ctx(&root).get_type_scheme(&wrap).unwrap().target,
        Type::fun(argument, Type::Con(forward)));

    // Discovery must include every inline module, including nested children.
    // Both types are referenced from a child before their declarations run.
    engine.run_with_indexed_resolution(r#"
        mod outer_inline_e4b {
            mod early_inline_e4b {
                type HolderInlineE4b = HoldInlineE4b (::__main__::outer_inline_e4b::LaterInlineE4b Int);
            };
            type LaterInlineE4b a = LaterInlineWrapE4b a;
            mod nested_inline_e4b {
                mod early_deep_e4b {
                    type HolderDeepE4b = HoldDeepE4b (::__main__::outer_inline_e4b::nested_inline_e4b::LaterDeepE4b Int);
                };
                type LaterDeepE4b a = LaterDeepWrapE4b a;
            };
        };
        0
    "#).unwrap();
    let outer = root.get_submod("outer_inline_e4b").unwrap();
    let early = outer.get_submod("early_inline_e4b").unwrap();
    let nested = outer.get_submod("nested_inline_e4b").unwrap();
    let deep = nested.get_submod("early_deep_e4b").unwrap();
    let later = Symbol::Unique(outer.borrow().path().concat_str(&["LaterInlineE4b"]));
    let later_deep = Symbol::Unique(nested.borrow().path().concat_str(&["LaterDeepE4b"]));
    let unary = Kind::Fun(Box::new(Kind::Type), Box::new(Kind::Type));
    assert_eq!(engine.get_infer_ctx(&early).get_kind(&later), Some(unary.clone()));
    assert_eq!(engine.get_infer_ctx(&deep).get_kind(&later_deep), Some(unary));
}
