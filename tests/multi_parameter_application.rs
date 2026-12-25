use phox::api::PhoxEngine;
use phox::error::Error;

#[test]
fn member_local_type_variables_are_specialized_independently() {
    let mut engine = PhoxEngine::new();
    let definitions = r#"
        trait HigherE5 a { higher_e5 : a -> b -> b; };
        impl HigherE5 Int { higher_e5 = \x. \y. y; };
        0
    "#;
    engine.run_with_indexed_resolution(definitions).unwrap();
    let source = "(higher_e5 1 true, higher_e5 2 42)";
    let (value, ty) = engine.run_with_indexed_resolution(source).unwrap();
    assert_eq!(value.to_string(), "(true, 42)");
    assert_eq!(ty.to_string(), "(Bool, Int)");
    let (legacy, legacy_ty) = engine.run_with_legacy_resolution(source).unwrap();
    assert_eq!(legacy.to_string(), value.to_string());
    assert_eq!(legacy_ty.to_string(), ty.to_string());
    let (again, _) = engine.run_with_indexed_resolution("(higher_e5 3 7, higher_e5 4 false)").unwrap();
    assert_eq!(again.to_string(), "(7, false)");
}

#[test]
fn split_trait_members_and_hidden_head_parameters() {
    let mut engine = PhoxEngine::new();
    engine.run_with_indexed_resolution(r#"
        trait SplitApplyE3 a b {
            split_foo_e3 : a -> Int;
            split_bar_e3 : b -> Int;
        };
        impl SplitApplyE3 Int Bool {
            split_foo_e3 = \x. 101;
            split_bar_e3 = \x. 102;
        };
        impl SplitApplyE3 Bool Int {
            split_foo_e3 = \x. 201;
            split_bar_e3 = \x. 202;
        };
        trait HiddenApplyE3 a b {
            hidden_foo_e3 : a -> Int;
            hidden_bar_e3 : b -> Int;
        };
        impl HiddenApplyE3 Int Bool {
            hidden_foo_e3 = \x. 301;
            hidden_bar_e3 = \x. 302;
        };
        impl HiddenApplyE3 Int Int {
            hidden_foo_e3 = \x. 401;
            hidden_bar_e3 = \x. 402;
        };
        *let identity_e3 = \x. x;
        *let outer_e3 = \x. identity_e3 x;
        0
    "#).unwrap();
    let (value, _) = engine.run_with_indexed_resolution(
        "(split_foo_e3 1, split_bar_e3 1, split_foo_e3 true, split_bar_e3 true, outer_e3 7, outer_e3 false)"
    ).unwrap();
    assert_eq!(value.to_string(), "(101, 202, 201, 102, 7, false)");
    // Both impls have the same type for this member. Do not silently pick one.
    let error = engine.run_with_indexed_resolution("hidden_foo_e3 1").unwrap_err();
    assert!(matches!(error, Error::AmbiguousVariable { .. } | Error::AmbiguousImpl { .. } | Error::NoMatchingOverload(_)), "{error:?}");
    let (value, _) = engine.run_with_indexed_resolution(
        "let a = @{HiddenApplyE3 Int Bool}; let b = @{HiddenApplyE3 Int Int}; (a.hidden_foo_e3 1, b.hidden_foo_e3 1)"
    ).unwrap();
    assert_eq!(value.to_string(), "(301, 401)");
}
