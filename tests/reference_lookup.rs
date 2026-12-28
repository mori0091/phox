
#[test]
fn local_declarations_shadow_implicit_prelude_names() {
    let mut engine = test_support::engine();
    let (value, _) = engine.run(r#"
        mod facade_e5b {
            let id = 2;
        };
        let id = 3;
        (id, facade_e5b::id)
    "#).unwrap();
    assert_eq!(value.to_string(), "(3, 2)");
}

#[test]
fn explicit_import_precedes_implicit_prelude_names() {
    let mut engine = test_support::engine();
    let (value, _) = engine.run(r#"
        mod provider_e5b { let id = 9; };
        use provider_e5b::id;
        id
    "#).unwrap();
    assert_eq!(value.to_string(), "9");
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
