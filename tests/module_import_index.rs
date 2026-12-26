use phox::api::{
    parse_items, DeclarationNamespace, DeclarationOrigin, ImportIssueKind, ImportTarget, PhoxEngine,
};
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
fn duplicate_module_aliases_are_retained_without_a_prefix_choice() {
    let mut engine = test_support::engine();
    let result = engine.run(
        r#"
        mod first { let value = 1; };
        mod second { let value = 2; };
        mod facade {
            use ::__main__::first as x;
            use ::__main__::second as x;
        };
        use first as x;
        use second as x;
        use facade::x as forwarded;
        0
        "#,
    );
    assert!(
        result.is_err(),
        "conflicting aliases must be rejected"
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
    assert!(imports.conflicts().iter().any(|conflict| {
        conflict.module == user
            && conflict.local_name == "x"
            && conflict.namespace.is_none()
            && conflict.module_providers.len() == 2
    }));
    assert_eq!(imports.module_alias_target(&user, "forwarded"), None);
    assert!(imports.conflicts().iter().any(|conflict| {
        conflict.module == user
            && conflict.local_name == "forwarded"
            && conflict.namespace.is_none()
            && conflict.module_providers.len() == 2
    }));
}

#[test]
fn module_and_declaration_aliases_have_separate_namespaces() {
    let mut engine = test_support::engine();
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
        "conflicting aliases must be rejected"
    );

    let user = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    let bindings = imports.lookup(&user, "x");
    assert_eq!(bindings.len(), 2);
    assert_eq!(
        imports.module_alias_target(&user, "x"),
        Some(&Path::absolute(vec!["__main__", "provider"]))
    );
    assert_eq!(
        imports.expand_module_alias_prefix(&user, &Path::relative(vec!["x", "member"])),
        Some(Path::absolute(vec!["__main__", "provider", "member"]))
    );
    assert!(matches!(bindings[0].target, ImportTarget::Module(_)));
    assert!(matches!(
        bindings[1].target,
        ImportTarget::Declaration { .. }
    ));
    assert!(!imports.conflicts().iter().any(|conflict| {
        conflict.module == user && conflict.local_name == "x" && conflict.namespace.is_none()
    }));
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
fn wildcard_import_conflict_is_recorded() {
    let mut engine = test_support::engine();
    let result = engine.run(
        r#"
        mod first { let shared = 1; };
        mod second { let shared = 2; };
        mod third { let renamed = 3; };
        mod facade { use ::__main__::first::shared as renamed; };
        mod consumer {
            let shared = 0;
            use ::__main__::first::*;
            use ::__main__::second::*;
        };
        mod explicit_consumer {
            use ::__main__::first::shared as shared;
            use ::__main__::second::*;
        };
        mod renamed_consumer {
            use ::__main__::facade::*;
            use ::__main__::third::*;
        };
        0
        "#,
    );
    assert!(
        result.is_err(),
        "conflicting wildcards must be rejected"
    );
    let consumer = Path::absolute(vec!["__main__", "consumer"]);
    assert!(engine.import_index().conflicts().iter().any(|conflict| {
        conflict.module == consumer
            && conflict.local_name == "shared"
            && conflict.namespace == Some(DeclarationNamespace::Value)
            && conflict.providers.len() == 3
    }));
    let explicit_consumer = Path::absolute(vec!["__main__", "explicit_consumer"]);
    assert!(!engine.import_index().conflicts().iter().any(|conflict| {
        conflict.module == explicit_consumer
            && conflict.local_name == "shared"
            && conflict.namespace == Some(DeclarationNamespace::Value)
    }));
    let renamed_consumer = Path::absolute(vec!["__main__", "renamed_consumer"]);
    assert!(engine.import_index().conflicts().iter().any(|conflict| {
        conflict.module == renamed_consumer
            && conflict.local_name == "renamed"
            && conflict.namespace == Some(DeclarationNamespace::Value)
            && conflict.providers.len() == 2
    }));
    let imports = engine.import_index();
    let wildcard = imports.binding_id(&renamed_consumer, 0).unwrap();
    let renamed = imports.providers_named(&wildcard, "renamed", engine.declaration_index());
    assert_eq!(renamed.len(), 1);
    assert_eq!(
        engine.declaration_index().get(&renamed[0]).unwrap().symbol,
        Symbol::Unique(Path::absolute(vec!["__main__", "first", "shared"]))
    );
    assert!(imports
        .providers_named(&wildcard, "shared", engine.declaration_index())
        .is_empty());
}

#[test]
fn import_index_preserves_provider_namespace_owner_and_occurrences() {
    let mut engine = test_support::engine();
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
    // The import table records conflicting bindings before compilation rejects them.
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
    let mut engine = test_support::engine();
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

#[test]
fn unresolved_and_cyclic_reexports_are_distinguished_in_the_index() {
    let mut engine = test_support::engine();
    let result = engine.run(
        r#"
        mod left { use ::__main__::right::looped as looped; };
        mod right { use ::__main__::left::looped as looped; };
        mod wild_left { use ::__main__::wild_right::*; };
        mod wild_right { use ::__main__::wild_left::*; };
        use ::__main__::missing as absent;
        0
        "#,
    );
    assert!(
        result.is_err(),
        "unresolved and cyclic providers must be rejected"
    );
    let issues = engine.import_index().issues();
    assert!(issues
        .iter()
        .any(|issue| issue.kind == ImportIssueKind::ReexportCycle));
    assert!(issues
        .iter()
        .any(|issue| issue.kind == ImportIssueKind::UnresolvedPath));
    assert!(issues
        .iter()
        .any(|issue| issue.kind == ImportIssueKind::ReexportCycle
            && issue.binding.module == Path::absolute(vec!["__main__", "wild_left"])));
}

#[test]
fn cyclic_reexports_preserve_reachable_providers_in_either_order() {
    for reverse in [false, true] {
        let mut engine = test_support::engine();
        let (left_imports, join_imports) = if reverse {
            (
                "use ::__main__::right::*; use ::__main__::origin::value as x;",
                "use ::__main__::right::*; use ::__main__::left::*;",
            )
        } else {
            (
                "use ::__main__::origin::value as x; use ::__main__::right::*;",
                "use ::__main__::left::*; use ::__main__::right::*;",
            )
        };
        let _ = engine.run(&format!(
            r#"
            mod origin {{ let value = 42; }};
            mod left {{ {left_imports} }};
            mod right {{ use ::__main__::left::*; }};
            mod join {{ {join_imports} }};
            mod seed {{ use ::__main__::origin::value as x; }};
            mod explicit_left {{
                use ::__main__::explicit_right::x as x;
                use ::__main__::seed::*;
            }};
            mod explicit_right {{ use ::__main__::explicit_left::x as x; }};
            use join::x as result;
            use explicit_right::x as explicit_result;
            0
        "#
        ));
        let imports = engine.import_index();
        let root = Path::absolute(vec!["__main__"]);
        let occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|binding| binding.local_name.as_deref() == Some("result"))
            .unwrap();
        let id = imports.binding_id(&root, occurrence).unwrap();
        let providers = imports.providers(&id);
        assert_eq!(providers.len(), 1);
        assert_eq!(
            engine
                .declaration_index()
                .get(&providers[0])
                .unwrap()
                .symbol,
            Symbol::Unique(Path::absolute(vec!["__main__", "origin", "value"]))
        );
        let explicit_occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|binding| binding.local_name.as_deref() == Some("explicit_result"))
            .unwrap();
        let explicit_id = imports.binding_id(&root, explicit_occurrence).unwrap();
        let explicit_providers = imports.providers(&explicit_id);
        assert_eq!(explicit_providers.len(), 1);
        assert_eq!(&explicit_providers[0], &providers[0]);
        assert!(!imports
            .conflicts()
            .iter()
            .any(|conflict| conflict.local_name == "x" || conflict.local_name == "result"));
        let join = Path::absolute(vec!["__main__", "join"]);
        let routes: Vec<_> = imports
            .bindings_in(&join)
            .iter()
            .enumerate()
            .filter(|(_, binding)| matches!(binding.target, ImportTarget::Wildcard(_)))
            .flat_map(|(occurrence, _)| {
                imports
                    .routes_named(&imports.binding_id(&join, occurrence).unwrap(), "x")
                    .to_vec()
            })
            .collect();
        assert!(routes.len() >= 2);
        assert!(routes.iter().all(|route| route.declaration == providers[0]));
    }
}

#[test]
fn module_alias_cycles_are_distinct_from_missing_targets() {
    let mut engine = test_support::engine();
    let _ = engine.run(
        r#"
        mod origin { let value = 42; };
        mod left { use ::__main__::right::*; use ::__main__::origin as exported; };
        mod right { use ::__main__::left::*; };
        mod cycle_a { use ::__main__::cycle_b::alias as alias; };
        mod cycle_b { use ::__main__::cycle_a::alias as alias; };
        use right::exported as found;
        use cycle_a::alias as cyclic;
        use ::__main__::missing as absent;
        0
    "#,
    );
    let imports = engine.import_index();
    let root = Path::absolute(vec!["__main__"]);
    assert_eq!(
        imports.module_alias_target(&root, "found"),
        Some(&Path::absolute(vec!["__main__", "origin"]))
    );
    let issue_for = |name: &str| {
        let occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|binding| binding.local_name.as_deref() == Some(name))
            .unwrap();
        let id = imports.binding_id(&root, occurrence).unwrap();
        imports
            .issues()
            .iter()
            .find(|issue| issue.binding == id)
            .map(|issue| issue.kind)
    };
    assert_eq!(issue_for("cyclic"), Some(ImportIssueKind::ReexportCycle));
    assert_eq!(issue_for("absent"), Some(ImportIssueKind::UnresolvedPath));
    assert_eq!(issue_for("found"), None);
}

#[test]
fn cyclic_wildcards_preserve_conflicting_provider_sets() {
    let mut engine = test_support::engine();
    let _ = engine.run(
        r#"
        mod left { let shared = 1; use ::__main__::right::*; };
        mod right { let shared = 2; use ::__main__::left::*; };
        mod first { use ::__main__::left::*; use ::__main__::right::*; };
        mod second { use ::__main__::right::*; use ::__main__::left::*; };
        0
    "#,
    );
    let imports = engine.import_index();
    let mut expected = None;
    for name in ["left", "right", "first", "second"] {
        let module = Path::absolute(vec!["__main__", name]);
        let conflicts: Vec<_> = imports
            .conflicts()
            .iter()
            .filter(|conflict| {
                conflict.module == module
                    && conflict.local_name == "shared"
                    && conflict.namespace == Some(DeclarationNamespace::Value)
            })
            .collect();
        assert_eq!(conflicts.len(), 1, "{name}");
        let mut providers = conflicts[0].providers.clone();
        providers.sort();
        assert_eq!(providers.len(), 2, "{name}");
        if let Some(expected) = &expected {
            assert_eq!(&providers, expected, "{name}");
        } else {
            expected = Some(providers);
        }
    }
}

#[test]
fn cyclic_explicit_imports_keep_wildcard_precedence_consistent() {
    let mut engine = test_support::engine();
    let _ = engine.run(
        r#"
        mod seed { let x = 1; };
        mod a { use ::__main__::b::x as x; use ::__main__::seed::*; };
        mod b { let x = 2; use ::__main__::a::x as x; };
        use a::x as ax;
        use b::x as bx;
        mod original { let marker = 0; };
        mod fallback { let marker = 1; };
        mod facade { use ::__main__::original as x; };
        mod ma { use ::__main__::mb::x as x; use ::__main__::facade::*; };
        mod mb { use ::__main__::fallback as x; use ::__main__::ma::x as x; };
        use ma::x as max;
        use mb::x as mbx;
        0
    "#,
    );
    let root = Path::absolute(vec!["__main__"]);
    let imports = engine.import_index();
    for name in ["ax", "bx"] {
        let occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|binding| binding.local_name.as_deref() == Some(name))
            .unwrap();
        let providers = imports.providers(&imports.binding_id(&root, occurrence).unwrap());
        assert_eq!(providers.len(), 1, "{name}");
        assert_eq!(
            engine
                .declaration_index()
                .get(&providers[0])
                .unwrap()
                .symbol,
            Symbol::Unique(Path::absolute(vec!["__main__", "b", "x"]))
        );
    }
    for name in ["max", "mbx"] {
        assert_eq!(
            imports.module_alias_target(&root, name),
            Some(&Path::absolute(vec!["__main__", "fallback"])),
            "{name}"
        );
    }
    assert!(!imports.conflicts().iter().any(|conflict| ["x", "ax", "bx"]
        .contains(&conflict.local_name.as_str())
        && matches!(&conflict.module, Path::Absolute(parts)
                if parts.first().map(ToString::to_string).as_deref() == Some("__main__"))));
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
