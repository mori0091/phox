use std::collections::HashMap;

use phox::api::{
    parse_items, DeclarationIndex, DeclarationNamespace as Ns, ImportIndex,
};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{
    lookup, ReferenceLookup, ResolutionError, ResolvedItemBody as Body, TypeResolver,
};
use phox::syntax::ast::{Decl, ExprBody, ItemBody, Pat, Stmt};
use phox::typesys::TypeContext;

#[test]
fn resolves_module_items_with_forward_names_and_global_patterns() {
    let items = parse_items(
        "type Boxed a = Boxed a; let early = later; let later = 1; let Boxed x = Boxed 2; x",
    )
    .unwrap();
    let root = Path::absolute(vec!["test"]);
    let mut declarations = DeclarationIndex::default();
    declarations.index_source_items(&root, &items);
    let imports = ImportIndex::default();
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &root, &mut context);
    let result = resolver
        .resolve_module_tree(&items, &HashMap::new())
        .unwrap();
    let Body::Stmt(Stmt::Let(_, value)) = &result[1].body else {
        panic!("let")
    };
    assert!(
        matches!(&value.body, phox::syntax::ast::ExprBody::Var(Symbol::Unique(path)) if *path == root.concat_str(&["later"]))
    );
    let Body::Stmt(Stmt::Let(Pat::Con(Symbol::Unique(con), args), _)) = &result[3].body else {
        panic!("pattern")
    };
    assert_eq!(*con, root.concat_str(&["Boxed"]));
    assert_eq!(
        args,
        &vec![Pat::Var(Symbol::Unique(root.concat_str(&["x"])))]
    );
    assert!(
        matches!(&result[4].body, Body::Expr(e) if matches!(&e.body, phox::syntax::ast::ExprBody::Var(Symbol::Unique(path)) if *path == root.concat_str(&["x"])))
    );
}

#[test]
fn resolves_inline_and_discovered_modules_using_the_same_indexes() {
    let source = r#"
        mod child {
            type Boxed a = Boxed a;
            trait Echo a { echo : a -> a; };
            impl Echo Int { echo = \x. x; };
            *let identity = \x. x;
            let value = 42;
        };
        use child as c;
        c::value
    "#;
    let mut engine = test_support::engine();
    engine.run(source).unwrap();
    let items = parse_items(source).unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(
        engine.declaration_index(),
        engine.import_index(),
        &root,
        &mut context,
    );
    let inline = resolver
        .resolve_module_tree(&items, &HashMap::new())
        .unwrap();
    let Body::Module { items: child, .. } = &inline[0].body else {
        panic!("module")
    };
    assert!(matches!(child[0].body, Body::Type(_)));
    assert!(matches!(child[1].body, Body::Trait(_)));
    assert!(matches!(child[2].body, Body::Impl(_)));
    assert!(matches!(child[3].body, Body::Starlet(_)));
    assert!(matches!(inline[1].body, Body::Use(_)));

    let ItemBody::Decl(Decl::Mod(_, Some(child_source))) = &items[0].body else {
        panic!("inline")
    };
    let child_path = root.concat_str(&["child"]);
    let mut external = items.clone();
    let ItemBody::Decl(Decl::Mod(_, body)) = &mut external[0].body else {
        panic!("module")
    };
    *body = None;
    assert_eq!(
        resolver.resolve_module_tree(&external, &HashMap::new()),
        Err(ResolutionError::MissingModule(child_path.clone()))
    );
    let modules = HashMap::from([(child_path, child_source.clone())]);
    let resolved = resolver.resolve_module_tree(&external, &modules).unwrap();
    // Fresh type IDs differ between passes. Compare the shape and resolved reference.
    assert!(matches!(&resolved[0].body, Body::Module { items, .. } if items.len() == child.len()));
    assert_eq!(resolved[2], inline[2]);
}

#[test]
fn resolves_repl_submissions_with_redefinitions_and_frozen_reexports() {
    let mut engine = test_support::engine();
    let root = Path::absolute(vec!["__main__"]);
    let first = r#"
        mod provider { let value = 41; };
        mod facade { use ::__main__::provider::value as answer; };
        use facade::answer as imported;
        let previous = imported;
        previous
    "#;
    engine.run(first).unwrap();
    let original = match lookup(
        engine.declaration_index(),
        engine.import_index(),
        &root,
        "imported",
        Ns::Value,
    ) {
        ReferenceLookup::Declaration(id) => id,
        other => panic!("unexpected import: {other:?}"),
    };
    let previous = engine.declaration_index().ids_named(&root, "previous")[0].clone();
    let second = r#"
        let saved = previous;
        saved
    "#;
    engine.run(second).unwrap();
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(
        engine.declaration_index(),
        engine.import_index(),
        &root,
        &mut context,
    );
    let resolved = resolver
        .resolve_module_tree(&parse_items(second).unwrap(), &HashMap::new())
        .unwrap();
    let Body::Stmt(Stmt::Let(_, value)) = &resolved[0].body else {
        panic!("let")
    };
    assert!(
        matches!(&value.body, ExprBody::Var(Symbol::Unique(path)) if *path == previous.module.concat_str(&["previous"]))
    );
    drop(resolver);

    let third = r#"
        mod provider { let value = 7; };
        mod replacement { let value = 8; };
        mod facade { use ::__main__::replacement::value as answer; };
        use facade::answer as newly_imported;
        let previous = 99;
        let old_copy = imported;
        let new_copy = newly_imported;
        let current_copy = previous;
        current_copy
    "#;
    // This test inspects the historical import routes. Using the retired
    // provider in an indexed expression is separately rejected.
    let error = engine.run(third).unwrap_err();
    assert!(error.to_string().contains("inactive indexed provider"), "{error}");
    let declarations = engine.declaration_index();
    let imports = engine.import_index();
    let find = |name: &str| match lookup(declarations, imports, &root, name, Ns::Value) {
        ReferenceLookup::Declaration(id) => id,
        other => panic!("unexpected lookup for {name}: {other:?}"),
    };
    let old = find("imported");
    let new = find("newly_imported");
    assert_eq!(old, original);
    assert_ne!(old, new);
    assert!(declarations.get(&old).is_some());
    for (name, provider) in [("imported", &old), ("newly_imported", &new)] {
        let occurrence = imports
            .bindings_in(&root)
            .iter()
            .position(|b| b.local_name.as_deref() == Some(name))
            .unwrap();
        let binding = imports.binding_id(&root, occurrence).unwrap();
        let routes = imports.routes_named(&binding, name);
        assert!(routes
            .iter()
            .any(|route| &route.declaration == provider && route.bindings.len() == 2));
    }
    let current_provider = lookup(
        declarations,
        imports,
        &root.concat_str(&["provider"]),
        "value",
        Ns::Value,
    );
    assert!(matches!(current_provider, ReferenceLookup::Declaration(ref id) if *id != old));
    assert_ne!(find("previous"), previous);

    let mut resolver = TypeResolver::new(declarations, imports, &root, &mut context);
    let resolved = resolver
        .resolve_module_tree(&parse_items(third).unwrap(), &HashMap::new())
        .unwrap();
    for (index, id) in [(5, &old), (6, &new), (7, &find("previous"))] {
        let Body::Stmt(Stmt::Let(_, value)) = &resolved[index].body else {
            panic!("let")
        };
        let Symbol::Unique(expected) = &declarations.get(id).unwrap().symbol else {
            panic!("symbol")
        };
        assert!(matches!(&value.body, ExprBody::Var(Symbol::Unique(path)) if path == expected));
    }
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
