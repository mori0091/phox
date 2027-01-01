use phox::api::{validate_module_declarations, DeclarationConflictKind as Kind, DeclarationIndex, DeclarationNamespace as Ns, DeclarationSite};
use phox::module::{Path, Symbol};

fn root() -> Path {
    Path::absolute(vec!["test"])
}

#[test]
fn rejects_duplicate_declarations_even_when_unused() {
    for (source, name, namespace) in [
        ("let x = 1; let x = true;", "x", Ns::Value),
        (
            "type Boxed = First; type Boxed = Second;",
            "Boxed",
            Ns::TypeConstructor,
        ),
        (
            "type One = Shared; type Two = Shared;",
            "Shared",
            Ns::ValueConstructor,
        ),
        (
            "trait Echo a { one : a; }; trait Echo a { two : a; };",
            "Echo",
            Ns::Trait,
        ),
    ] {
        let items = test_support::parse_items(source).unwrap();
        let conflict = validate_module_declarations(&root(), &items).unwrap_err();
        assert_eq!(conflict.module, root());
        assert_eq!(conflict.name, name);
        assert_eq!(conflict.kind, Kind::Declaration(namespace));
        assert_eq!(conflict.first.item, 0);
        assert_eq!(conflict.second.item, 1);
        assert!(conflict.to_string().contains(name));

        // The validator and index enumerate the same declarations.
        let mut index = DeclarationIndex::default();
        index.index_source_items(&root(), &items);
        assert_eq!(index.lookup(&root(), namespace, name).len(), 2);
    }
}

#[test]
fn detects_duplicate_constructors_and_reports_their_positions() {
    let items = test_support::parse_items("type Example = Shared | Shared;").unwrap();
    let conflict = validate_module_declarations(&root(), &items).unwrap_err();
    assert_eq!(conflict.kind, Kind::Declaration(Ns::ValueConstructor));
    assert_eq!(
        conflict.first,
        DeclarationSite {
            item: 0,
            part: Some(0)
        }
    );
    assert_eq!(
        conflict.second,
        DeclarationSite {
            item: 0,
            part: Some(1)
        }
    );

    let items = test_support::parse_items("trait Echo a { same : a; same : a -> a; };").unwrap();
    let conflict = validate_module_declarations(&root(), &items).unwrap_err();
    assert_eq!(conflict.kind, Kind::Declaration(Ns::TraitMember));
    assert_eq!(conflict.owner, Some(Symbol::Unique(root().concat_str(&["Echo"]))));
    assert_eq!(conflict.first.part, Some(0));
    assert_eq!(conflict.second.part, Some(1));
    assert!(conflict.to_string().contains("Echo"));
}

#[test]
fn checks_modules_before_discovery_and_recurses_into_inline_modules() {
    // File backed modules need no file access to detect duplicate names.
    let items = test_support::parse_items("mod missing; mod missing;").unwrap();
    let conflict = validate_module_declarations(&root(), &items).unwrap_err();
    assert_eq!(conflict.kind, Kind::Module);
    assert_eq!(conflict.name, "missing");
    assert_eq!(conflict.first.item, 0);
    assert_eq!(conflict.second.item, 1);

    let items = test_support::parse_items("mod outer { mod inner; mod inner; };").unwrap();
    let conflict = validate_module_declarations(&root(), &items).unwrap_err();
    assert_eq!(conflict.module, root().concat_str(&["outer"]));
    assert_eq!(conflict.kind, Kind::Module);
}

#[test]
fn permits_distinct_namespaces_owners_and_starlet_overloads() {
    let items = test_support::parse_items(
        r#"
        type Boxed = Boxed;
        trait First a { shared : a -> a; };
        trait Second a { shared : a -> a; };
        let choose = 1;
        *let choose = \x. x;
        *let choose = \x. if (x) false else true;
        let (left, right) = (1, 2);
        mod left { let value = 1; };
        mod right { let value = 2; };
    "#,
    )
    .unwrap();
    validate_module_declarations(&root(), &items).unwrap();
}

#[test]
fn checks_each_input_independently_and_rejects_repeated_pattern_bindings() {
    for source in ["let x = 1;", "let x = true;"] {
        validate_module_declarations(&root(), &test_support::parse_items(source).unwrap()).unwrap();
    }
    for source in [
        "let (x, x) = (1, 2);",
        "let (x, (y, x)) = (1, (2, 3));",
        "let @[x, x..] = @[1, 2];",
    ] {
        let conflict = validate_module_declarations(&root(), &test_support::parse_items(source).unwrap()).unwrap_err();
        assert_eq!(conflict.name, "x");
        assert_eq!(conflict.first.item, conflict.second.item);
    }
    let items = test_support::parse_items("let (x, y) = (1, 2); let x = 3;").unwrap();
    let conflict = validate_module_declarations(&root(), &items).unwrap_err();
    assert_eq!(conflict.kind, Kind::Declaration(Ns::Value));
    assert_eq!(conflict.first.item, 0);
    assert_eq!(conflict.second.item, 1);
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
