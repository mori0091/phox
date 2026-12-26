use phox::api::{DeclarationNamespace as Ns};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{lookup, lookup_path, ReferenceLookup};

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

#[test]
fn looks_up_namespaces_imports_and_qualified_paths() {
    let mut engine = test_support::engine();
    // Index construction precedes compilation, which may reject the
    // deliberately conflicting import in `bad`.
    let _ = engine.run(
        r#"
        mod first { let value = 1; type Boxed a = Boxed a; };
        mod second { let value = 2; };
        mod facade {
            use ::__main__::first as provider;
            use ::__main__::first::value as renamed;
        };
        mod consumer {
            use ::__main__::first::value;
            use ::__main__::second::*;
        };
        mod bad {
            let value = 3;
            use ::__main__::first::value;
        };
        mod traits {
            trait One a { shared : a -> a; };
            trait Two a { shared : a -> Bool; };
        };
        mod starlets {
            *let choose = \x. x + 1;
            *let choose = \x. if (x) false else true;
        };
        use facade::provider as p;
        use first as ambiguous;
        use second as ambiguous;
        0
    "#,
    );
    let declarations = engine.declaration_index();
    let imports = engine.import_index();
    let root = Path::absolute(vec!["__main__"]);
    let first = Path::absolute(vec!["__main__", "first"]);
    let consumer = Path::absolute(vec!["__main__", "consumer"]);
    let bad = Path::absolute(vec!["__main__", "bad"]);
    let traits = Path::absolute(vec!["__main__", "traits"]);
    let starlets = Path::absolute(vec!["__main__", "starlets"]);
    let expected = lookup(declarations, imports, &first, "value", Ns::Value);
    assert!(matches!(&expected, ReferenceLookup::Declaration(_)));
    assert_eq!(
        lookup(declarations, imports, &consumer, "value", Ns::Value),
        expected
    );
    assert_eq!(
        lookup_path(
            declarations,
            imports,
            &root,
            &Path::relative(vec!["p", "value"]),
            Ns::Value
        ),
        expected
    );
    assert_eq!(
        lookup_path(
            declarations,
            imports,
            &root,
            &Path::absolute(vec!["__main__", "facade", "renamed"]),
            Ns::Value
        ),
        expected
    );
    assert!(
        matches!(lookup(declarations, imports, &bad, "value", Ns::Value),
        ReferenceLookup::Conflict(conflict) if conflict.providers.len() == 2)
    );
    assert!(matches!(
        lookup(declarations, imports, &first, "Boxed", Ns::TypeConstructor),
        ReferenceLookup::Declaration(_)
    ));
    assert!(matches!(
        lookup(declarations, imports, &first, "Boxed", Ns::ValueConstructor),
        ReferenceLookup::Declaration(_)
    ));
    assert_eq!(
        lookup(declarations, imports, &first, "Boxed", Ns::Value),
        ReferenceLookup::NotFound
    );
    assert!(matches!(
        lookup_path(declarations, imports, &root, &Path::relative(vec!["ambiguous", "value"]), Ns::Value),
        ReferenceLookup::Conflict(conflict) if conflict.module_providers.len() == 2
    ));
    assert!(matches!(
        lookup(declarations, imports, &starlets, "choose", Ns::Starlet),
        ReferenceLookup::Overloads(ids) if ids.len() == 2
    ));
    assert_eq!(
        lookup_path(
            declarations,
            imports,
            &root,
            &Path::relative(vec!["missing", "value"]),
            Ns::Value
        ),
        ReferenceLookup::NotFound
    );

    let ReferenceLookup::Overloads(members) =
        lookup(declarations, imports, &traits, "shared", Ns::TraitMember)
    else {
        panic!("expected trait member candidates");
    };
    assert_eq!(members.len(), 2);
    let first_member = declarations.get(&members[0]).unwrap();
    let second_member = declarations.get(&members[1]).unwrap();
    assert_eq!(first_member.symbol, Symbol::Method("shared".into()));
    assert_ne!(first_member.owner, second_member.owner);
    assert_ne!(first_member.symbol, Symbol::Local("shared".into()));
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
