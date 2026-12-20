use phox::api::{parse_items, DeclarationNamespace, DeclarationOrigin, ImportTarget, PhoxEngine};
use phox::module::{Path, Symbol};

#[test]
fn records_symbol_module_grouped_wildcard_and_reexport_bindings() {
    let mut engine = PhoxEngine::new();
    engine
        .run(
            r#"
            mod provider { let value = 41; };
            mod facade {
                use ::__main__::provider::value as answer;
            };
            use provider as provider_alias;
            use provider::value as grouped_value;
            use provider::*;
            use facade::answer as reexported;
            provider_alias::value
            "#,
        )
        .unwrap();

    let imports = engine.import_index();
    let user = Path::absolute(vec!["__main__"]);
    let facade = Path::absolute(vec!["__main__", "facade"]);
    let provider = Path::absolute(vec!["__main__", "provider"]);

    assert!(matches!(
        imports.lookup(&user, "provider_alias")[0].target,
        ImportTarget::Module(ref path) if *path == provider
    ));
    assert!(matches!(
        imports.lookup(&user, "grouped_value")[0].target,
        ImportTarget::Declaration { ref path, ref providers }
            if *path == Path::absolute(vec!["__main__", "provider", "value"])
                && providers.iter().any(|provider|
                    provider.symbol == Symbol::Unique(path.clone())
                    && provider.namespace == DeclarationNamespace::Value
                    && provider.origin == DeclarationOrigin::Source)
    ));
    assert_eq!(imports.wildcards_in(&user).len(), 1);
    assert!(matches!(
        imports.lookup(&facade, "answer")[0].target,
        ImportTarget::Declaration { ref path, .. }
            if *path == Path::absolute(vec!["__main__", "provider", "value"])
    ));
    assert!(matches!(
        imports.lookup(&user, "reexported")[0].target,
        ImportTarget::Declaration { ref path, .. }
            if *path == Path::absolute(vec!["__main__", "facade", "answer"])
    ));
}

#[test]
fn module_aliases_expand_for_qualified_names_but_declaration_aliases_do_not() {
    let mut engine = PhoxEngine::new();
    engine
        .run(
            r#"
            mod provider { let value = 41; };
            use provider as p;
            use provider::value as v;
            p::value + v
            "#,
        )
        .unwrap();

    let user = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    assert_eq!(
        imports.module_alias_target(&user, "p"),
        Some(&Path::absolute(vec!["__main__", "provider"]))
    );
    assert_eq!(
        imports.expand_module_alias_prefix(&user, &Path::relative(vec!["p", "value"])),
        Some(Path::absolute(vec!["__main__", "provider", "value"]))
    );
    assert_eq!(imports.module_alias_target(&user, "v"), None);
    assert_eq!(
        imports.expand_module_alias_prefix(&user, &Path::relative(vec!["v", "member"])),
        None
    );
}

#[test]
fn duplicate_module_aliases_are_retained_without_a_prefix_choice() {
    let mut engine = PhoxEngine::new();
    let result = engine.run(
        r#"
        mod first { let value = 1; };
        mod second { let value = 2; };
        use first as x;
        use second as x;
        0
        "#,
    );
    assert!(
        result.is_err(),
        "legacy resolver should reject conflicting aliases"
    );

    let user = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    let bindings = imports.lookup(&user, "x");
    assert_eq!(bindings.len(), 2);
    assert_eq!(imports.module_alias_target(&user, "x"), None);
    assert_eq!(
        imports.expand_module_alias_prefix(&user, &Path::relative(vec!["x", "value"])),
        None
    );
    assert!(matches!(
        bindings[0].target,
        ImportTarget::Module(ref path) if *path == Path::absolute(vec!["__main__", "first"])
    ));
    assert!(matches!(
        bindings[1].target,
        ImportTarget::Module(ref path) if *path == Path::absolute(vec!["__main__", "second"])
    ));
}

#[test]
fn a_module_and_declaration_alias_with_the_same_name_are_ambiguous() {
    let mut engine = PhoxEngine::new();
    let result = engine.run(
        r#"
        mod provider { let value = 1; };
        use provider as x;
        use provider::value as x;
        0
        "#,
    );
    assert!(
        result.is_err(),
        "legacy resolver should reject conflicting aliases"
    );

    let user = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    let bindings = imports.lookup(&user, "x");
    assert_eq!(bindings.len(), 2);
    assert_eq!(imports.module_alias_target(&user, "x"), None);
    assert_eq!(
        imports.expand_module_alias_prefix(&user, &Path::relative(vec!["x", "member"])),
        None
    );
    assert!(matches!(bindings[0].target, ImportTarget::Module(_)));
    assert!(matches!(
        bindings[1].target,
        ImportTarget::Declaration { .. }
    ));
}

#[test]
fn import_index_preserves_provider_namespace_owner_and_occurrences() {
    let mut engine = PhoxEngine::new();
    let result = engine.run(
        r#"
        trait First a { shared : a -> a; };
        trait Second a { shared : a -> Bool; };
        *let overloaded = \x. x;
        *let overloaded = \x. x == x;
        use ::__main__::shared as shared_import;
        use ::__main__::overloaded as overloaded_import;
        0
        "#,
    );
    // The import table is built before the legacy resolver consumes imports.
    assert!(result.is_err());

    let user = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    let shared = imports.lookup(&user, "shared_import")[0];
    let ImportTarget::Declaration { providers, .. } = &shared.target else {
        panic!("expected declaration target");
    };
    assert_eq!(providers.len(), 2);
    assert!(providers.iter().all(|provider| {
        provider.namespace == DeclarationNamespace::TraitMember
            && provider.origin == DeclarationOrigin::Source
    }));
    assert_ne!(providers[0].owner, providers[1].owner);

    let overloaded = imports.lookup(&user, "overloaded_import")[0];
    let ImportTarget::Declaration { providers, .. } = &overloaded.target else {
        panic!("expected declaration target");
    };
    assert_eq!(providers.len(), 2);
    assert!(providers.iter().all(|provider| {
        provider.namespace == DeclarationNamespace::Starlet
            && provider.origin == DeclarationOrigin::Source
    }));
    assert_eq!(providers[0].symbol, providers[1].symbol);
}

#[test]
fn an_alias_is_not_used_to_resolve_a_later_use_path() {
    let mut engine = PhoxEngine::new();
    let mut items = parse_items(
        r#"
        mod provider { let value = 1; };
        use provider as p;
        use p::value as imported;
        0
        "#,
    )
    .unwrap();
    let root = engine.roots.get("__main__").unwrap();
    let result = engine.run_items(&root, &mut items);
    assert!(result.is_err());
}
