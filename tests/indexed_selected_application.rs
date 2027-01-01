use phox::api::PhoxEngine;

fn shared_members() -> PhoxEngine {
    let mut engine = test_support::engine();
    engine.run(r#"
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
    let error = engine.run(r#"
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
        let (value, ty) = engine.run(&source).unwrap();
        assert_eq!(value.to_string(), expected);
        assert_eq!(ty.to_string(), "Int");
    }
}

#[test]
fn indexed_application_respects_resolved_candidates() {
    let mut engine = test_support::engine();
    engine.run(r#"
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
    let (value, _) = engine.run(r#"
        (pick_apply_e4d 1, pick_apply_e4d true,
         outer_twice_e4d 7, outer_twice_e4d true,
         first_apply_e4d 1, first_apply_e4d true,
         second_apply_e4d true, second_apply_e4d 1)
    "#).unwrap();
    assert_eq!(value.to_string(), "(11, 22, 7, true, 31, 41, 32, 42)");

    // The same member name and type are provided by two owners. The
    // qualified reference must retain the owner selected by name resolution.
    engine.run(r#"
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
    let (value, _) = engine.run(
        "(left_apply_e4d::shared_apply_e4d 1, right_apply_e4d::shared_apply_e4d 1)"
    ).unwrap();
    assert_eq!(value.to_string(), "(101, 202)");
    let (value, _) = engine.run(
        "use left_apply_e4d::LeftApplyE4d; shared_apply_e4d 1"
    ).unwrap();
    assert_eq!(value.to_string(), "101");
    // Both traits have the same member type, but the qualified references
    // above select different owners.
    let root = phox::module::Path::absolute(vec!["__main__"]);
    let member = phox::module::Symbol::trait_member("shared_apply_e4d");
    let schemes: Vec<_> = [
        root.concat_str(&["left_apply_e4d", "LeftApplyE4d"]),
        root.concat_str(&["right_apply_e4d", "RightApplyE4d"]),
    ].iter().map(|path| {
        engine.impl_env().get_by_name(&phox::module::Symbol::Unique(path.clone()))[0]
            .scheme_ref().get_member_scheme(&member).unwrap().target
    }).collect();
    assert_eq!(schemes[0], schemes[1]);
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
