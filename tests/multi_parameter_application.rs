use phox::api::SubmissionErrorKind;
use phox::error::Error;

#[test]
fn member_local_type_variables_are_specialized_independently() {
    let mut engine = test_support::engine();
    let definitions = r#"
        trait HigherE5 a { higher_e5 : a -> b -> b; };
        impl HigherE5 Int { higher_e5 = \x. \y. y; };
        0
    "#;
    engine.run(definitions).unwrap();
    let source = "(higher_e5 1 true, higher_e5 2 42)";
    let (value, ty) = engine.run(source).unwrap();
    assert_eq!(value.to_string(), "(true, 42)");
    assert_eq!(ty.to_string(), "(Bool, Int)");
    let (again, _) = engine.run("(higher_e5 3 7, higher_e5 4 false)").unwrap();
    assert_eq!(again.to_string(), "(7, false)");
}

#[test]
fn split_trait_members_and_hidden_head_parameters() {
    let mut engine = test_support::engine();
    engine.run(r#"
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
    let (value, _) = engine.run(
        "(split_foo_e3 1, split_bar_e3 1, split_foo_e3 true, split_bar_e3 true, outer_e3 7, outer_e3 false)"
    ).unwrap();
    assert_eq!(value.to_string(), "(101, 202, 201, 102, 7, false)");
    // Both impls have the same type for this member. Do not silently pick one.
    let error = engine.run("hidden_foo_e3 1").unwrap_err();
    assert!(matches!(error.kind(), SubmissionErrorKind::Compile(Error::AmbiguousVariable { .. } | Error::AmbiguousImpl { .. } | Error::NoMatchingOverload(_))), "{error:?}");
    let (value, _) = engine.run(
        "let a = @{HiddenApplyE3 Int Bool}; let b = @{HiddenApplyE3 Int Int}; (a.hidden_foo_e3 1, b.hidden_foo_e3 1)"
    ).unwrap();
    assert_eq!(value.to_string(), "(301, 401)");
}

#[test]
fn specialized_member_expression_has_the_expected_type() {
    use phox::api::DeclarationNamespace;
    use phox::module::Path;
    use phox::typesys::{Repr, Type};

    let mut engine = test_support::engine();
    engine.run(r#"
        trait HigherE5 a { higher_e5 : a -> b -> b; };
        impl HigherE5 Int { higher_e5 = \x. \y. y; };
        0
    "#).unwrap();
    let ids = engine.declaration_index().ids_in_namespace(
        &Path::absolute(vec!["__main__"]), DeclarationNamespace::TraitMember, "higher_e5"
    );
    let candidates = engine.overload_candidates(&ids, &Default::default()).unwrap();
    let expected = |result: Type| Type::fun(Type::int(), Type::fun(result.clone(), result));
    let bool_ty = expected(Type::bool_());
    let int_ty = expected(Type::int());
    let first = engine.apply_overload_candidates(&candidates, &bool_ty).unwrap().expression;
    let second = engine.apply_overload_candidates(&candidates, &int_ty).unwrap().expression;
    assert_eq!(first.ty.as_ref().unwrap().repr(&mut engine.ctx), bool_ty);
    assert_eq!(second.ty.as_ref().unwrap().repr(&mut engine.ctx), int_ty);
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
