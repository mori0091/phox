use phox::api::PhoxEngine;

fn shared_members() -> PhoxEngine {
    let mut engine = PhoxEngine::new();
    engine.run_with_indexed_resolution(r#"
        mod left_apply_e4d {
            trait LeftApplyE4d a { shared_apply_e4d : a -> Int; };
            impl LeftApplyE4d Int { shared_apply_e4d = \x. 101; };
        };
        mod right_apply_e4d {
            trait RightApplyE4d a { shared_apply_e4d : a -> Int; };
            impl RightApplyE4d Int { shared_apply_e4d = \x. 202; };
        };
        0
    "#).unwrap();
    engine
}

#[test]
fn wildcard_imports_report_ambiguous_member() {
    let mut engine = shared_members();
    let error = engine.run_with_indexed_resolution(r#"
        use left_apply_e4d::*;
        use right_apply_e4d::*;
        shared_apply_e4d 1
    "#).unwrap_err();
    let message = error.to_string();
    assert!(message.contains("ambiguous variable") && message.contains("shared_apply_e4d"), "{error:?}");
}

#[test]
fn single_wildcard_import_selects_its_owner() {
    for (module, expected) in [("left_apply_e4d", "101"), ("right_apply_e4d", "202")] {
        let mut engine = shared_members();
        let source = format!("use {module}::*; shared_apply_e4d 1");
        let (value, ty) = engine.run_with_indexed_resolution(&source).unwrap();
        assert_eq!(value.to_string(), expected);
        assert_eq!(ty.to_string(), "Int");
    }
}

#[test]
fn indexed_application_respects_resolved_candidates() {
    let mut engine = PhoxEngine::new();
    engine.run_with_indexed_resolution(r#"
        *let pick_apply_e4d = \x. { let ignored = (x) : Int; 11 };
        *let pick_apply_e4d = \x. { let ignored = (x) : Bool; 22 };
        *let id_apply_e4d = \x. x;
        *let outer_apply_e4d = \x. id_apply_e4d x;
        *let outer_twice_e4d = \x. outer_apply_e4d x;
        trait ApplyE4d a b {
            first_apply_e4d : a -> Int;
            second_apply_e4d : b -> Int;
        };
        impl ApplyE4d Int Bool {
            first_apply_e4d = \x. 31;
            second_apply_e4d = \x. 32;
        };
        impl ApplyE4d Bool Int {
            first_apply_e4d = \x. 41;
            second_apply_e4d = \x. 42;
        };
        0
    "#).unwrap();
    let (value, _) = engine.run_with_indexed_resolution(r#"
        (pick_apply_e4d 1, pick_apply_e4d true,
         outer_twice_e4d 7, outer_twice_e4d true,
         first_apply_e4d 1, first_apply_e4d true,
         second_apply_e4d true, second_apply_e4d 1)
    "#).unwrap();
    assert_eq!(value.to_string(), "(11, 22, 7, true, 31, 41, 32, 42)");
    assert_eq!(engine.run_with_legacy_resolution("pick_apply_e4d 1").unwrap().0.to_string(), "11");

    // The same member name and type are provided by two owners. The
    // qualified reference must retain the owner selected by name resolution.
    engine.run_with_indexed_resolution(r#"
        mod left_apply_e4d {
            trait LeftApplyE4d a { shared_apply_e4d : a -> Int; };
            impl LeftApplyE4d Int { shared_apply_e4d = \x. 101; };
        };
        mod right_apply_e4d {
            trait RightApplyE4d a { shared_apply_e4d : a -> Int; };
            impl RightApplyE4d Int { shared_apply_e4d = \x. 202; };
        };
        0
    "#).unwrap();
    // Poison the legacy cache for the same member key. Indexed application
    // must use the resolved owner, and must leave the legacy entry untouched.
    let key = phox::api::SpecializedCache::make_key(
        &phox::module::Symbol::trait_member("shared_apply_e4d"),
        &phox::typesys::Type::fun(phox::typesys::Type::int(), phox::typesys::Type::int()),
    );
    let sentinel = phox::syntax::ast::Expr::int(999).body;
    engine.cache.register(key.clone(), sentinel.clone());
    let (value, _) = engine.run_with_indexed_resolution(
        "(left_apply_e4d::shared_apply_e4d 1, right_apply_e4d::shared_apply_e4d 1)"
    ).unwrap();
    assert_eq!(value.to_string(), "(101, 202)");
    assert_eq!(engine.cache.query(&key), Some(&sentinel));
    let (value, _) = engine.run_with_indexed_resolution(
        "use left_apply_e4d::LeftApplyE4d; shared_apply_e4d 1"
    ).unwrap();
    assert_eq!(value.to_string(), "101");
    // Legacy application looks up this symbol across all impls. Both
    // candidates have the same member type, so type matching cannot choose.
    let candidates = engine.impl_env.get_by_member_name(
        &phox::module::Symbol::trait_member("shared_apply_e4d")
    );
    assert_eq!(candidates.len(), 2);
    assert_eq!(candidates[0].scheme_ref().target, candidates[1].scheme_ref().target);
}
