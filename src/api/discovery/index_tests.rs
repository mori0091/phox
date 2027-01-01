//! Inspect provisional indexes before the submission can commit or roll back.
use super::*;
use crate::reference_resolution::{
    lookup, lookup_path, ReferenceLookup, ResolutionError, TypeResolver,
};
use crate::typesys::TypeContext;
use DeclarationNamespace as Ns;

fn index_source(source: &str) -> (DeclarationIndex, ImportIndex) {
    let root = Path::absolute(vec!["__main__"]);
    let items = crate::api::parse_test::parse(source).unwrap();
    let discovered = discover_module_items(&root, &items, &mut SourceMap::default(), &mut SubmissionSources::default()).unwrap();
    let mut declarations = DeclarationIndex::default();
    declarations.index_source_items(&root, &items);
    for (module, items) in &discovered {
        declarations.index_source_items(module, items);
    }
    let imports = build_import_index(
        &root,
        &items,
        &discovered,
        &[],
        &declarations,
        &ImportIndex::default(),
    )
    .unwrap();
    (declarations, imports)
}

#[test]
fn duplicate_module_aliases_are_retained_without_a_prefix_choice() {
    let source = r#"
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
        "#;
    let result = super::super::test_engine().run(source);
    assert!(result.is_err(), "conflicting aliases must be rejected");
    let (_, imports) = index_source(source);

    let user = Path::absolute(vec!["__main__"]);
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
    let source = r#"
        mod provider { let value = 1; };
        use provider as x;
        use provider::value as x;
        0
        "#;
    let result = super::super::test_engine().run(source);
    assert!(result.is_err(), "conflicting aliases must be rejected");
    let (_, imports) = index_source(source);

    let user = Path::absolute(vec!["__main__"]);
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
fn wildcard_import_conflict_is_recorded() {
    let source = r#"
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
        "#;
    let result = super::super::test_engine().run(source);
    assert!(result.is_err(), "conflicting wildcards must be rejected");
    let (declarations, imports) = index_source(source);
    let consumer = Path::absolute(vec!["__main__", "consumer"]);
    assert!(imports.conflicts().iter().any(|conflict| {
        conflict.module == consumer
            && conflict.local_name == "shared"
            && conflict.namespace == Some(DeclarationNamespace::Value)
            && conflict.providers.len() == 3
    }));
    let explicit_consumer = Path::absolute(vec!["__main__", "explicit_consumer"]);
    assert!(!imports.conflicts().iter().any(|conflict| {
        conflict.module == explicit_consumer
            && conflict.local_name == "shared"
            && conflict.namespace == Some(DeclarationNamespace::Value)
    }));
    let renamed_consumer = Path::absolute(vec!["__main__", "renamed_consumer"]);
    assert!(imports.conflicts().iter().any(|conflict| {
        conflict.module == renamed_consumer
            && conflict.local_name == "renamed"
            && conflict.namespace == Some(DeclarationNamespace::Value)
            && conflict.providers.len() == 2
    }));
    let wildcard = imports.binding_id(&renamed_consumer, 0).unwrap();
    let renamed = imports.providers_named(&wildcard, "renamed", &declarations);
    assert_eq!(renamed.len(), 1);
    assert_eq!(
        declarations.get(&renamed[0]).unwrap().symbol,
        Symbol::Unique(Path::absolute(vec!["__main__", "first", "shared"]))
    );
    assert!(imports
        .providers_named(&wildcard, "shared", &declarations)
        .is_empty());
}

#[test]
fn import_index_preserves_provider_namespace_owner_and_occurrences() {
    let source = r#"
        trait First a { shared : a -> a; };
        trait Second a { shared : a -> Bool; };
        *let overloaded = \x. x;
        *let overloaded = \x. x == x;
        use ::__main__::shared as shared_import;
        use ::__main__::overloaded as overloaded_import;
        0
        "#;
    let result = super::super::test_engine().run(source);
    assert!(result.is_err());
    let (_, imports) = index_source(source);

    let user = Path::absolute(vec!["__main__"]);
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
fn unresolved_and_cyclic_reexports_are_distinguished_in_the_index() {
    let source = r#"
        mod left { use ::__main__::right::looped as looped; };
        mod right { use ::__main__::left::looped as looped; };
        mod wild_left { use ::__main__::wild_right::*; };
        mod wild_right { use ::__main__::wild_left::*; };
        use ::__main__::missing as absent;
        0
        "#;
    let result = super::super::test_engine().run(source);
    assert!(
        result.is_err(),
        "unresolved and cyclic providers must be rejected"
    );
    let (_, imports) = index_source(source);
    let issues = imports.issues();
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
        let source = format!(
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
        );
        let (declarations, imports) = index_source(&source);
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
            declarations.get(&providers[0]).unwrap().symbol,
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
    let (_, imports) = index_source(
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
    let (_, imports) = index_source(
        r#"
        mod left { let shared = 1; use ::__main__::right::*; };
        mod right { let shared = 2; use ::__main__::left::*; };
        mod first { use ::__main__::left::*; use ::__main__::right::*; };
        mod second { use ::__main__::right::*; use ::__main__::left::*; };
        0
    "#,
    );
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
    let (declarations, imports) = index_source(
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
    for name in ["ax", "bx"] {
        let occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|binding| binding.local_name.as_deref() == Some(name))
            .unwrap();
        let providers = imports.providers(&imports.binding_id(&root, occurrence).unwrap());
        assert_eq!(providers.len(), 1, "{name}");
        assert_eq!(
            declarations.get(&providers[0]).unwrap().symbol,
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
fn looks_up_namespaces_imports_and_qualified_paths() {
    let (ref declarations, ref imports) = index_source(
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

#[test]
fn standalone_module_resolver_reports_indexed_import_conflict() {
    let (declarations, imports) = index_source(
        r#"
        mod left_c5 { let shared = 1; };
        mod right_c5 { let shared = 2; };
        mod collision_c5 {
            use ::__main__::left_c5::*;
            use ::__main__::right_c5::*;
        };
        0
    "#,
    );
    let root = Path::absolute(vec!["__main__"]);
    let collision = root.concat_str(&["collision_c5"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &collision, &mut context);
    let error = resolver
        .resolve_module_tree(&crate::api::parse_test::parse("let result = shared;").unwrap(), &HashMap::new())
        .unwrap_err();
    let ResolutionError::Conflict(path, conflict) = error else {
        panic!("expected import conflict")
    };
    assert_eq!(path, Path::relative(vec!["shared"]));
    assert_eq!(conflict.namespace, Some(Ns::Value));
    let mut providers: Vec<_> = conflict
        .providers
        .iter()
        .map(|id| id.module.clone())
        .collect();
    providers.sort();
    assert_eq!(
        providers,
        vec![
            root.concat_str(&["left_c5"]),
            root.concat_str(&["right_c5"])
        ]
    );
}
