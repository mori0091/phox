use phox::api::{
    parse_items, DeclarationIndex, DeclarationNamespace, DeclarationOrigin,
};
use phox::module::{Path, Symbol};

#[test]
fn indexes_source_and_bootstrap_declarations_by_namespace_and_origin() {
    let mut engine = test_support::engine();
    engine
        .run(
            r#"
            type Maybe a = Just a | Nothing;
            type Pair a b = Pair (a, b);
            trait Marker a { mark : a -> a; };
            trait First a { shared : a -> a; };
            trait Second a { shared : a -> Bool; };
            let value = 1;
            let rec countdown = \n. if (n == 0) 0 else countdown (n - 1);
            *let overloaded = \x. x + 1;
            *let overloaded = \x. if (x) false else true;
            mod nested {
                type Wrapped a = Wrapped a;
                let nested_value = 2;
            };
            value
            "#,
        )
        .unwrap();

    let index = engine.declaration_index();
    let core = Path::absolute(vec!["core"]);
    let user = Path::absolute(vec!["__main__"]);
    let nested = Path::absolute(vec!["__main__", "nested"]);
    let find = |module: &Path, name: &str, namespace: DeclarationNamespace| {
        index
            .declarations_in(module)
            .iter()
            .find(|declaration| declaration.name == name && declaration.namespace == namespace)
            .unwrap_or_else(|| {
                panic!(
                    "missing declaration {name} ({namespace:?}) in {}",
                    module.pretty()
                )
            })
    };

    let bool_type = find(&core, "Bool", DeclarationNamespace::TypeConstructor);
    assert_eq!(bool_type.origin, DeclarationOrigin::Bootstrap);
    assert_eq!(
        bool_type.symbol,
        Symbol::Unique(Path::absolute(vec!["core", "Bool"]))
    );
    assert_eq!(
        find(&core, "__i64_add__", DeclarationNamespace::Value).origin,
        DeclarationOrigin::Bootstrap
    );

    assert_eq!(
        find(&user, "Maybe", DeclarationNamespace::TypeConstructor).origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        find(&user, "Just", DeclarationNamespace::ValueConstructor).origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        find(&user, "Nothing", DeclarationNamespace::ValueConstructor).origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        find(&user, "Pair", DeclarationNamespace::TypeConstructor).origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        find(&user, "Marker", DeclarationNamespace::Trait).origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        find(&user, "mark", DeclarationNamespace::TraitMember).origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        find(&user, "value", DeclarationNamespace::Value).origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        find(&user, "countdown", DeclarationNamespace::Value).origin,
        DeclarationOrigin::Source
    );
    let shared_members = index.lookup(&user, DeclarationNamespace::TraitMember, "shared");
    assert_eq!(shared_members.len(), 2);
    assert_ne!(shared_members[0].owner, shared_members[1].owner);
    assert_eq!(shared_members[0].symbol, shared_members[1].symbol);
    assert_eq!(
        index
            .declarations_in(&nested)
            .iter()
            .find(|declaration| declaration.name == "Wrapped")
            .unwrap()
            .origin,
        DeclarationOrigin::Source
    );
    assert_eq!(
        index
            .declarations_in(&nested)
            .iter()
            .find(|declaration| declaration.name == "nested_value")
            .unwrap()
            .symbol,
        Symbol::Unique(Path::absolute(vec!["__main__", "nested", "nested_value"]))
    );
    assert_eq!(
        index
            .declarations_in(&user)
            .iter()
            .filter(|declaration| declaration.name == "overloaded"
                && declaration.namespace == DeclarationNamespace::Starlet)
            .count(),
        2
    );
}

#[test]
fn indexes_destructuring_bindings_and_preserves_duplicate_occurrences() {
    let items = parse_items(
        r#"
        let (left, (middle, right)) = (1, (2, 3));
        type Pair a b = Pair (a, b);
        let Pair (ctor_left, ctor_right) = Pair (1, 2);
        let @{record_value} = @{record_value = 4};
        let @[array_head, array_tail..] = @[5, 6, 7];
        let repeated = 1;
        let repeated = true;
        "#,
    )
    .unwrap();
    let module = Path::absolute(vec!["index_test"]);
    let mut index = DeclarationIndex::default();
    index.index_source_items(&module, &items);

    for name in [
        "ctor_left",
        "ctor_right",
        "left",
        "middle",
        "right",
        "record_value",
        "array_head",
        "array_tail",
    ] {
        assert_eq!(
            index
                .lookup(&module, DeclarationNamespace::Value, name)
                .len(),
            1
        );
    }
    assert_eq!(
        index
            .lookup(&module, DeclarationNamespace::Value, "repeated")
            .len(),
        2
    );
    let repeated = index.lookup(&module, DeclarationNamespace::Value, "repeated");
    let repeated_ids = index
        .declarations_in(&module)
        .iter()
        .enumerate()
        .filter(|(_, declaration)| {
            declaration.name == "repeated" && declaration.namespace == DeclarationNamespace::Value
        })
        .map(|(occurrence, _)| index.id_at(&module, occurrence).unwrap())
        .collect::<Vec<_>>();
    assert_eq!(repeated.len(), 2);
    assert_eq!(repeated_ids.len(), 2);
    assert_ne!(repeated_ids[0], repeated_ids[1]);
    assert!(repeated_ids.iter().all(|id| index.get(id).is_some()));
}

#[test]
fn run_mod_keeps_previous_declarations_and_rejects_redefinition() {
    let mut engine = test_support::engine();
    engine.run("let previous = 1; previous").unwrap();
    engine.run("let current = 2; current").unwrap();

    let root = Path::absolute(vec!["__main__"]);
    let declarations = engine.declaration_index();
    assert_eq!(
        declarations
            .lookup(&root, DeclarationNamespace::Value, "previous")
            .len(),
        1
    );
    assert_eq!(
        declarations
            .lookup(&root, DeclarationNamespace::Value, "current")
            .len(),
        1
    );
    let previous_id = declarations.ids_named(&root, "previous")[0].clone();
    let error = engine.run("let previous = 3; previous").unwrap_err();
    assert!(error.to_string().contains("duplicate Value"), "{error}");
    let active = engine.declaration_index().ids_named(&root, "previous");
    assert_eq!(active, vec![previous_id]);
    assert_eq!(engine.run("previous").unwrap().0.to_string(), "1");
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
