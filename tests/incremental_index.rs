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
