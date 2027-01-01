use phox::api::{DeclarationNamespace, DeclarationOrigin, ImportTarget, PhoxEngine};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{lookup_path, ReferenceLookup};

#[test]
fn records_symbol_module_grouped_wildcard_and_reexport_bindings() {
    let mut engine = test_support::engine();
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
    let ReferenceLookup::Declaration(id) = lookup_path(
        engine.declaration_index(), imports, &user, &Path::relative(vec!["grouped_value"]),
        DeclarationNamespace::Value,
    ) else { panic!("expected one value declaration"); };
    assert_eq!(
        engine.declaration_index().get(&id).unwrap().symbol,
        Symbol::Unique(Path::absolute(vec!["__main__", "provider", "value"]))
    );
    assert!(imports
        .wildcards_in(&user)
        .iter()
        .any(|binding| binding.target == ImportTarget::Wildcard(provider.clone())));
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
    let facade_binding_id = imports.binding_id(&facade, 0).unwrap();
    let resolved_providers = imports.providers(&facade_binding_id);
    assert_eq!(resolved_providers.len(), 1);
    assert_eq!(
        engine
            .declaration_index()
            .get(&resolved_providers[0])
            .unwrap()
            .symbol,
        Symbol::Unique(Path::absolute(vec!["__main__", "provider", "value"]))
    );
    assert!(facade_binding_id.module == facade);
    let user_reexport = imports.lookup(&user, "reexported")[0];
    let user_reexport_occurrence = imports
        .bindings_in(&user)
        .iter()
        .position(|binding| std::ptr::eq(binding, user_reexport))
        .unwrap();
    let user_reexport_id = imports.binding_id(&user, user_reexport_occurrence).unwrap();
    assert_eq!(imports.providers(&user_reexport_id), resolved_providers);
}

#[test]
fn module_aliases_expand_for_qualified_names_but_declaration_aliases_do_not() {
    let mut engine = test_support::engine();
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
    let ReferenceLookup::Declaration(id) = lookup_path(
        engine.declaration_index(), imports, &user, &Path::relative(vec!["p", "value"]),
        DeclarationNamespace::Value,
    ) else { panic!("expected one value declaration"); };
    assert_eq!(
        engine.declaration_index().get(&id).unwrap().symbol,
        Symbol::Unique(Path::absolute(vec!["__main__", "provider", "value"]))
    );
    assert_eq!(imports.module_alias_target(&user, "v"), None);
    assert_eq!(
        imports.expand_module_alias_prefix(&user, &Path::relative(vec!["v", "member"])),
        None
    );
}

#[test]
fn module_alias_reexports_keep_the_full_binding_route() {
    let mut engine = test_support::engine();
    engine
        .run(
            r#"
        mod provider { let value = 42; };
        mod facade { use ::__main__::provider as p; };
        use facade::p as q;
        use facade::*;
        q::value + p::value
    "#,
        )
        .unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let provider = Path::absolute(vec!["__main__", "provider"]);
    let imports = engine.import_index();
    assert_eq!(imports.module_alias_target(&root, "q"), Some(&provider));
    assert_eq!(imports.module_alias_target(&root, "p"), Some(&provider));
    for name in ["q", "<wildcard>"] {
        let occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|binding| {
                if name == "<wildcard>" {
                    binding.target
                        == ImportTarget::Wildcard(Path::absolute(vec!["__main__", "facade"]))
                } else {
                    binding.local_name.as_deref() == Some(name)
                }
            })
            .unwrap();
        let id = imports.binding_id(&root, occurrence).unwrap();
        let exposed = if name == "<wildcard>" { "p" } else { name };
        let routes = imports.module_routes_named(&id, exposed);
        assert_eq!(routes.len(), 1);
        assert_eq!(routes[0].module, provider);
        assert_eq!(routes[0].bindings.len(), 2);
        assert!(routes[0]
            .bindings
            .iter()
            .all(|id| imports.binding(id).is_some()));
    }
    assert!(engine.run("mod facade { let other = 0; }; 0").is_err());
    let imports = engine.import_index();
    assert_eq!(imports.module_alias_target(&root, "p"), Some(&provider));
    assert_eq!(imports.module_alias_target(&root, "q"), Some(&provider));
}

#[test]
fn equal_provider_aliases_are_retained_as_bindings_but_share_one_provider_identity() {
    let mut engine = test_support::engine();
    engine
        .run(
            r#"
        mod provider { let value = 1; };
        mod facade { use ::__main__::provider::value as renamed; };
        use provider::value as imported;
        use provider::value as imported;
        use facade::renamed as imported;
        imported
        "#,
        )
        .unwrap();
    let user = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    let bindings = imports.lookup(&user, "imported");
    assert_eq!(bindings.len(), 3);
    let ids: Vec<_> = imports
        .bindings_in(&user)
        .iter()
        .enumerate()
        .filter(|(_, binding)| binding.local_name.as_deref() == Some("imported"))
        .map(|(occurrence, _)| imports.binding_id(&user, occurrence).unwrap())
        .collect();
    let (first_id, second_id, third_id) = (&ids[0], &ids[1], &ids[2]);
    assert_eq!(imports.providers(first_id).len(), 1);
    assert_eq!(imports.providers(first_id), imports.providers(second_id));
    assert_eq!(imports.providers(first_id), imports.providers(third_id));
    let routes: Vec<_> = ids
        .iter()
        .map(|id| imports.routes_named(id, "imported")[0].clone())
        .collect();
    assert_ne!(routes[0].bindings, routes[1].bindings);
    assert_eq!(routes[2].bindings.len(), 2);
    assert!(!imports
        .conflicts()
        .iter()
        .any(|conflict| { conflict.module == user && conflict.local_name == "imported" }));
}

#[test]
fn an_alias_is_not_used_to_resolve_a_later_use_path() {
    let mut engine = test_support::engine();
    let mut items = test_support::parse_in(&mut engine,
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

#[test]
fn imports_and_provider_ids_survive_multiple_runs() {
    let mut engine = test_support::engine();
    engine
        .run(
            r#"
        mod provider { let value = 41; };
        mod facade { use ::__main__::provider::value as answer; let old_only = 7; };
        use facade::answer as imported;
        let previous = imported;
        previous
    "#,
        )
        .unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let binding = |engine: &PhoxEngine| {
        let imports = engine.import_index();
        let occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|binding| binding.local_name.as_deref() == Some("imported"))
            .unwrap();
        imports.binding_id(&root, occurrence).unwrap()
    };
    let id = binding(&engine);
    let provider = engine.import_index().providers(&id)[0].clone();
    let old_route = engine.import_index().routes_named(&id, "imported")[0].clone();
    let old_facade_binding = old_route.bindings[1].clone();
    let facade = Path::absolute(vec!["__main__", "facade"]);
    let old_only = engine.declaration_index().ids_named(&facade, "old_only")[0].clone();
    engine
        .run(
            r#"
        mod other { let value = 1; };
        mod new_facade { use ::__main__::other::value as answer; };
        use new_facade::answer as newly_imported;
        let current = previous + imported + newly_imported;
        current
    "#,
        )
        .unwrap();
    assert_eq!(binding(&engine), id);
    assert_eq!(engine.declaration_index().ids_named(&facade, "old_only"), vec![old_only.clone()]);
    assert!(engine.declaration_index().get(&old_only).is_some());
    assert_eq!(engine.import_index().providers(&id), &[provider.clone()]);
    assert_eq!(
        engine.import_index().routes_named(&id, "imported"),
        &[old_route]
    );
    assert!(engine.import_index().binding(&old_facade_binding).is_some());
    assert_eq!(
        engine.import_index().providers(&old_facade_binding),
        &[provider.clone()]
    );
    let new_id = engine
        .import_index()
        .bindings_in(&root)
        .iter()
        .position(|b| b.local_name.as_deref() == Some("newly_imported"))
        .unwrap();
    let new_id = engine.import_index().binding_id(&root, new_id).unwrap();
    assert_ne!(
        engine.import_index().providers(&new_id),
        &[provider.clone()]
    );
    assert_eq!(
        engine.declaration_index().get(&provider).unwrap().symbol,
        Symbol::Unique(Path::absolute(vec!["__main__", "provider", "value"]))
    );
    assert_eq!(
        engine
            .declaration_index()
            .lookup(&root, DeclarationNamespace::Value, "previous")
            .len(),
        1
    );
    assert_eq!(
        engine
            .declaration_index()
            .lookup(&root, DeclarationNamespace::Value, "current")
            .len(),
        1
    );
}

#[test]
fn conflicted_exports_do_not_become_resolved_providers() {
    let mut engine = test_support::engine();
    let result = engine.run(
        r#"
        mod other { type Node = Node; };
        mod bad { type Node = Node; use ::__main__::other::Node as Node; };
        mod consumer { use ::__main__::bad::Node as Forwarded; };
        0
    "#,
    );
    let imports = engine.import_index();
    let bad = Path::absolute(vec!["__main__", "bad"]);
    assert!(
        !engine
            .declaration_index()
            .lookup(&bad, DeclarationNamespace::TypeConstructor, "Node")
            .is_empty(),
        "missing indexed declaration, run error {:?}",
        result.err()
    );
    let consumer = Path::absolute(vec!["__main__", "consumer"]);
    for module in [&bad, &consumer] {
        let name = if module == &bad { "Node" } else { "Forwarded" };
        for namespace in [
            DeclarationNamespace::TypeConstructor,
            DeclarationNamespace::ValueConstructor,
        ] {
            let conflicts: Vec<_> = imports
                .conflicts()
                .iter()
                .filter(|c| {
                    &c.module == module && c.local_name == name && c.namespace == Some(namespace)
                })
                .collect();
            assert_eq!(
                conflicts.len(),
                1,
                "module {module:?}, namespace {namespace:?}, conflicts {:?}",
                imports
                    .conflicts()
                    .iter()
                    .filter(|c| &c.module == module)
                    .collect::<Vec<_>>()
            );
            assert_eq!(conflicts[0].providers.len(), 2);
            assert!(conflicts[0].providers.iter().all(|id| engine
                .declaration_index()
                .get(id)
                .unwrap()
                .namespace
                == namespace));
        }
    }
    let occurrence = imports
        .bindings_in(&consumer)
        .iter()
        .position(|b| b.local_name.as_deref() == Some("Forwarded"))
        .unwrap();
    let binding = imports.binding_id(&consumer, occurrence).unwrap();
    assert!(imports
        .providers_named(&binding, "Forwarded", engine.declaration_index())
        .is_empty());
}

#[test]
fn trait_member_occurrences_keep_their_owners_without_alias_conflicts() {
    let mut engine = test_support::engine();
    engine.run(
        r#"
        mod trait_owner_first_fixture { trait First a { shared : a -> a; }; };
        mod trait_owner_second_fixture { trait Second a { shared : a -> a; }; };
        mod consumer { use ::__main__::trait_owner_first_fixture::*; use ::__main__::trait_owner_second_fixture::*; };
        0
    "#,
    ).unwrap();
    let consumer = Path::absolute(vec!["__main__", "consumer"]);
    let imports = engine.import_index();
    let bindings: Vec<_> = imports.wildcards_in(&consumer);
    let mut providers = Vec::new();
    for binding in bindings {
        let occurrence = imports
            .bindings_in(&consumer)
            .iter()
            .position(|candidate| std::ptr::eq(candidate, binding))
            .unwrap();
        let id = imports.binding_id(&consumer, occurrence).unwrap();
        providers.extend(imports.providers_named(&id, "shared", engine.declaration_index()));
    }
    assert_eq!(providers.len(), 2);
    let owners: Vec<_> = providers
        .iter()
        .map(|id| {
            engine
                .declaration_index()
                .get(id)
                .unwrap()
                .owner
                .clone()
                .unwrap()
        })
        .collect();
    assert!(owners.contains(&Symbol::Unique(Path::absolute(vec!["__main__", "trait_owner_first_fixture", "First"]))));
    assert!(owners.contains(&Symbol::Unique(Path::absolute(vec!["__main__", "trait_owner_second_fixture", "Second"]))));
    assert!(!imports
        .conflicts()
        .iter()
        .any(|c| c.module == consumer && c.local_name == "shared"));
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
