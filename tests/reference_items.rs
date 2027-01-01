use std::collections::HashMap;

use phox::api::{DeclarationIndex, DeclarationNamespace as Ns, ImportIndex, DEFAULT_USER_ROOT_MODULE_NAME};
use phox::module::{Path, PathComponent, PathGlob, PathGlobLeaf, PathGlobNodeBody, Symbol};
use phox::reference_resolution::{
    lookup, ReferenceLookup, ResolutionError, ResolvedItemBody as Body, TypeResolver,
};
use phox::syntax::ast::{Decl, ExprBody, Item, ItemBody, Lit, ModuleDecl, NameOccurrence, Pat, PatBody, Stmt};
use phox::typesys::TypeContext;

fn assert_item_span(source: &str, item: &Item, span: (usize, usize), text: &str) {
    if span == (0, 0) && text.is_empty() {
        assert_eq!(item.span, None);
        return;
    }
    assert_eq!(test_support::offsets(item.span), span);
    assert_eq!(&source[item.span.unwrap().range().start()..item.span.unwrap().range().end()], text);
}

#[test]
fn parsed_items_span_their_syntax_without_separator_trivia() {
    let source = r"mod child { let f = λx. x; () }; /* gap */ use child as c; type Boxed a = Boxed a; trait Echo a { echo : a -> a; }; impl Echo Int { echo = \x. x; }; *let id = \x. x; let rec f = \x. x; { let /* inner */ v = (); v; } // tail";
    let items = test_support::parse_items(source).unwrap();
    let expected = [
        ((0, 32), "mod child { let f = λx. x; () }"),
        ((44, 58), "use child as c"),
        ((60, 82), "type Boxed a = Boxed a"),
        ((84, 115), "trait Echo a { echo : a -> a; }"),
        ((117, 148), r"impl Echo Int { echo = \x. x; }"),
        ((150, 165), r"*let id = \x. x"),
        ((167, 184), r"let rec f = \x. x"),
        ((186, 216), "{ let /* inner */ v = (); v; }"),
    ];
    assert_eq!(items.len(), expected.len());
    for (item, (span, text)) in items.iter().zip(expected) {
        assert_item_span(source, item, span, text);
    }
    let ItemBody::Decl(Decl::Mod(ModuleDecl { items: Some(child), .. })) = &items[0].body else {
        panic!("expected inline module");
    };
    assert_eq!(child.len(), 2);
    assert_item_span(source, &child[0], (12, 26), "let f = λx. x");
    assert_item_span(source, &child[1], (28, 30), "()");
    let ItemBody::Expr(block) = &items[7].body else {
        panic!("expected block expression item");
    };
    let ExprBody::Block(locals) = &block.body else {
        panic!("expected block");
    };
    assert_eq!(locals.len(), 3);
    assert_item_span(source, &locals[0], (188, 210), "let /* inner */ v = ()");
    assert_item_span(source, &locals[1], (212, 213), "v");
    assert_item_span(source, &locals[2], (0, 0), "");
    assert!(matches!(&locals[2].body, ItemBody::Expr(expr)
        if matches!(expr.body, ExprBody::Lit(Lit::Unit)) && expr.span == None));
    assert_eq!(block.span, items[7].span);
}

#[test]
fn module_item_spans_distinguish_empty_braces_and_implicit_units() {
    for (source, end, text, count, body_span) in [
        ("mod child /* tail */; ()", 9, "mod child", 2, None),
        ("mod child /* tail */; () /* unit */ ;", 9, "mod child", 3, None),
    ] {
        let items = test_support::parse_items(source).unwrap();
        assert_eq!(items.len(), count);
        let ItemBody::Decl(Decl::Mod(module)) = &items[0].body else { panic!("expected module") };
        assert!(module.items.is_none());
        assert_eq!(test_support::offsets(module.name_span), (4, 9));
        assert_eq!(&source[module.name_span.unwrap().range().start()..module.name_span.unwrap().range().end()], "child");
        assert_eq!(module.body_span, body_span);
        let decl = Decl::Mod(module.clone());
        assert_eq!(format!("{decl:?}"), r#"Mod("child", None)"#);
        assert_eq!(decl.to_string(), "mod child");
        assert_item_span(source, &items[0], (0, end), text);
        let start = source.find("()").unwrap();
        assert_item_span(source, &items[1], (start, start + 2), "()");
        if count == 3 {
            assert_item_span(source, &items[2], (0, 0), "");
            assert!(matches!(&items[2].body, ItemBody::Expr(expr)
                if matches!(expr.body, ExprBody::Lit(Lit::Unit)) && expr.span == None));
        }
    }
    let items = test_support::parse_items("{}").unwrap();
    let ItemBody::Expr(block) = &items[0].body else {
        panic!("expected expression");
    };
    let ExprBody::Block(locals) = &block.body else {
        panic!("expected empty block");
    };
    assert_eq!(locals.len(), 1);
    assert_item_span("{}", &items[0], (0, 2), "{}");
    assert_item_span("{}", &locals[0], (0, 0), "");
}

#[test]
fn item_spans_survive_inference_substitution_and_normalization() {
    use phox::typesys::{ApplySubst, RenameForPretty, Repr, Subst, Type, Var, VarNameMap};

    let source = "λx. { x }";
    let mut engine = test_support::engine();
    let mut items = test_support::parse_in(&mut engine, source).unwrap();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine.run_items(&root, &mut items).unwrap();
    let inner_type = |item: &Item| {
        assert_item_span(source, item, (0, 10), source);
        let ItemBody::Expr(expr) = &item.body else {
            panic!("expected expression item");
        };
        let ExprBody::Abs(_, body) = &expr.body else {
            panic!("expected abstraction");
        };
        let ExprBody::Block(locals) = &body.body else {
            panic!("expected block");
        };
        assert_item_span(source, &locals[0], (7, 8), "x");
        let ItemBody::Expr(expr) = &locals[0].body else {
            panic!("expected block tail");
        };
        let ExprBody::Var(name) = &expr.body else { panic!("expected reference") };
        assert_eq!(name.value, Symbol::local("x"));
        assert_eq!(test_support::offsets(name.span), (7, 8));
        assert_eq!(&source[name.span.unwrap().range().start()..name.span.unwrap().range().end()], "x");
        expr.ty.clone()
    };
    let Some(Type::Var(var)) = inner_type(&items[0]) else {
        panic!("expected inferred type variable");
    };
    assert_eq!(inner_type(&items[0].clone()), Some(Type::Var(var)));
    let renamed = items[0].rename_var(&mut VarNameMap::new());
    assert!(matches!(inner_type(&renamed), Some(Type::Con(_))));
    let applied = items[0].apply_subst(&Subst::from([(Var::Ty(var), Type::int())]));
    assert_eq!(inner_type(&applied), Some(Type::int()));
    engine.ctx.ty.unify(&Type::Var(var), &Type::int()).unwrap();
    assert_eq!(inner_type(&items[0].repr(&mut engine.ctx)), Some(Type::int()));
}

#[test]
fn resolves_module_items_with_forward_names_and_global_patterns() {
    let items = test_support::parse_items(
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
    assert_eq!(items.len(), result.len());
    for (parsed, resolved) in items.iter().zip(&result) {
        assert_eq!(resolved.span, parsed.span);
    }
    let Body::Stmt(Stmt::Let(_, value)) = &result[1].body else {
        panic!("let")
    };
    assert!(
        matches!(&value.body, phox::syntax::ast::ExprBody::Var(NameOccurrence { value: Symbol::Unique(path), .. }) if *path == root.concat_str(&["later"]))
    );
    let Body::Stmt(Stmt::Let(Pat { body: PatBody::Con(NameOccurrence { value: Symbol::Unique(con), .. }, args), .. }, _)) = &result[3].body else {
        panic!("pattern")
    };
    assert_eq!(*con, root.concat_str(&["Boxed"]));
    let [arg] = args.as_slice() else {
        panic!("expected one constructor argument");
    };
    assert!(matches!(&arg.body, PatBody::Var(name) if name.value == Symbol::Unique(root.concat_str(&["x"]))));
    let ItemBody::Stmt(Stmt::Let(Pat { body: PatBody::Con(_, original), .. }, _)) = &items[3].body else {
        panic!("expected parsed constructor pattern");
    };
    assert_eq!(arg.span, original[0].span);
    assert!(
        matches!(&result[4].body, Body::Expr(e) if matches!(&e.body, phox::syntax::ast::ExprBody::Var(NameOccurrence { value: Symbol::Unique(path), .. }) if *path == root.concat_str(&["x"])))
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
    let items = test_support::parse_in(&mut engine, source).unwrap();
    let mut compiled = items.clone();
    let module = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine.run_items(&module, &mut compiled).unwrap();
    assert_eq!(items.len(), compiled.len());
    for (parsed, compiled) in items.iter().zip(&compiled) {
        assert_eq!(compiled.span, parsed.span);
    }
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
    let (ItemBody::Decl(Decl::Use(source_use)), ItemBody::Decl(Decl::Use(compiled_use)), Body::Use(resolved_use)) =
        (&items[1].body, &compiled[1].body, &inline[1].body)
    else {
        panic!("expected import in all three ASTs");
    };
    assert_eq!(resolved_use, source_use);
    assert_eq!(compiled_use, source_use);
    assert_eq!(inline[1].span, items[1].span);

    let ItemBody::Decl(Decl::Mod(ModuleDecl { items: Some(child_source), .. })) = &items[0].body else {
        panic!("inline")
    };
    let ItemBody::Decl(Decl::Mod(ModuleDecl { items: Some(compiled_child), .. })) = &compiled[0].body else {
        panic!("compiled inline module")
    };
    assert_eq!(child_source.len(), child.len());
    assert_eq!(child_source.len(), compiled_child.len());
    for ((parsed, resolved), compiled) in child_source.iter().zip(child).zip(compiled_child) {
        assert_eq!(resolved.span, parsed.span);
        assert_eq!(compiled.span, parsed.span);
    }
    assert!(matches!(&compiled_child[0].body, ItemBody::Decl(Decl::NamedType(_))));
    assert!(matches!(&compiled_child[2].body, ItemBody::Decl(Decl::SchImpl(_))));
    assert!(matches!(&compiled_child[3].body, ItemBody::Decl(Decl::SchStarlet(_))));
    assert_eq!(inline[0].span, items[0].span);
    assert_eq!(child.last().unwrap().span, None);
    assert_eq!(compiled_child.last().unwrap().span, None);
    let child_path = root.concat_str(&["child"]);
    let mut external = items.clone();
    let ItemBody::Decl(Decl::Mod(ModuleDecl { items: body, .. })) = &mut external[0].body else {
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
        .resolve_module_tree(&test_support::parse_items(second).unwrap(), &HashMap::new())
        .unwrap();
    let Body::Stmt(Stmt::Let(_, value)) = &resolved[0].body else {
        panic!("let")
    };
    assert!(
        matches!(&value.body, ExprBody::Var(NameOccurrence { value: Symbol::Unique(path), .. }) if *path == previous.module.concat_str(&["previous"]))
    );
    drop(resolver);

    // Previously resolved imports remain usable when a conflicting submission
    // is rejected before it can replace the active declaration.
    let error = engine.run("mod provider { let value = 7; }; 0").unwrap_err();
    assert!(error.to_string().contains("duplicate module"), "{error}");
    assert_eq!(engine.run("imported").unwrap().0.to_string(), "41");
    assert_eq!(engine.declaration_index().ids_named(&root, "previous"), vec![previous]);
    assert!(engine.declaration_index().get(&original).is_some());
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}

#[test]
fn global_projection_preserves_ast_spans_and_core_bindings() {
    use phox::coreir::{CoreExpr, CoreIR, CorePat, CorePatRest};
    use phox::syntax::ast::PatRestBody;

    let source = "let (x, @[y, rest..]) = (1, @[2, 3]); rest";
    let mut engine = test_support::engine();
    let mut items = test_support::parse_in(&mut engine, source).unwrap();
    let module = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let (value, _) = engine.run_items(&module, &mut items).unwrap();
    assert_eq!(value.to_string(), "@[3]");

    let ItemBody::Stmt(Stmt::Let(original, _)) = &items[0].body else {
        panic!("expected global binding");
    };
    let check = |span, offsets, text| {
        assert_eq!(test_support::offsets(span), offsets);
        assert_eq!(engine.source_map().slice(span.unwrap()), Some(text));
    };
    check(original.span, (4, 21), "(x, @[y, rest..])");
    let PatBody::Tuple(parts) = &original.body else { panic!("expected tuple") };
    let [first, array] = parts.as_slice() else { panic!("expected two parts") };
    check(array.span, (8, 20), "@[y, rest..]");
    let PatBody::Array(elements, Some(rest)) = &array.body else {
        panic!("expected array with rest");
    };
    check(rest.span, (13, 19), "rest..");
    let [element] = elements.as_slice() else { panic!("expected one element") };
    check(first.span, (5, 6), "x");
    check(element.span, (10, 11), "y");
    let (PatBody::Var(first), PatBody::Var(element), PatRestBody::Named(rest)) =
        (&first.body, &element.body, &rest.body) else {
            panic!("expected binders");
        };
    check(first.span, (5, 6), "x");
    check(element.span, (10, 11), "y");
    check(rest.span, (13, 17), "rest");
    let globals = [&first.value, &element.value, &rest.value];
    assert!(globals.iter().all(|symbol| matches!(symbol, Symbol::Unique(_))));
    let expected = CorePat::Tuple(vec![
        CorePat::Var(Symbol::local("?global0")),
        CorePat::Array(
            vec![CorePat::Var(Symbol::local("?global1"))],
            Some(CorePatRest::Named(Symbol::local("?global2"))),
        ),
    ]);

    let mut core = CoreIR::new();
    core.lower(&items).unwrap();
    for (index, global) in globals.into_iter().enumerate() {
        let CoreExpr::Match(_, arms) = &core.globals[global] else {
            panic!("expected global projection");
        };
        let [(pattern, value)] = arms.as_slice() else { panic!("expected one arm") };
        assert_eq!(pattern, &expected);
        assert_eq!(value, &CoreExpr::local_var(format!("?global{index}")));
    }
}

#[test]
fn nested_module_spans_survive_resolution_and_compilation() {
    fn module(item: &Item) -> &ModuleDecl {
        let ItemBody::Decl(Decl::Mod(module)) = &item.body else { panic!("expected module") };
        module
    }

    let source = "/* é */ mod /* α */ outer /* β */ { mod /* γ */ inner { let value = 7; }; }; outer::inner::value";
    let mut engine = test_support::engine();
    let parsed = test_support::parse_in(&mut engine, source).unwrap();
    let outer = &parsed[0];
    let inner = &module(outer).items.as_ref().unwrap()[0];
    assert_item_span(source, outer, (9, 79), "mod /* α */ outer /* β */ { mod /* γ */ inner { let value = 7; }; }");
    assert_item_span(source, inner, (39, 76), "mod /* γ */ inner { let value = 7; }");
    for (item, name_span, name, body_span, body) in [
        (outer, (22, 27), "outer", (37, 79), "{ mod /* γ */ inner { let value = 7; }; }"),
        (inner, (52, 57), "inner", (58, 76), "{ let value = 7; }"),
    ] {
        let module = module(item);
        assert_eq!(test_support::offsets(module.name_span), name_span);
        assert_eq!(module.body_span.map(|span| test_support::offsets(Some(span))), Some(body_span));
        assert_eq!(&source[name_span.0..name_span.1], name);
        assert_eq!(&source[body_span.0..body_span.1], body);
    }
    let mut relocated = module(inner).clone();
    relocated.name_span = None;
    relocated.body_span = None;
    assert_ne!(&relocated, module(inner));
    let decl = Decl::Mod(module(inner).clone());
    let relocated = Decl::Mod(relocated);
    assert_eq!(format!("{decl:?}"), format!("{relocated:?}"));
    assert_eq!(decl.to_string(), relocated.to_string());

    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut compiled = parsed.clone();
    let (value, _) = engine.run_items(&root, &mut compiled).unwrap();
    assert_eq!(value.to_string(), "7");

    let path = root.borrow().path();
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &path, &mut context);
    let resolved = resolver.resolve_module_tree(&parsed, &HashMap::new()).unwrap();
    let compiled_inner = &module(&compiled[0]).items.as_ref().unwrap()[0];
    let Body::Module { items: resolved_children, .. } = &resolved[0].body else {
        panic!("expected resolved module");
    };
    for (parsed, compiled, resolved) in [
        (outer, &compiled[0], &resolved[0]),
        (inner, compiled_inner, &resolved_children[0]),
    ] {
        let Body::Module { name, name_span, body_span, .. } = &resolved.body else {
            panic!("expected resolved module");
        };
        assert_eq!(resolved.span, parsed.span);
        assert_eq!(compiled.span, parsed.span);
        let (parsed, compiled) = (module(parsed), module(compiled));
        assert_eq!((&compiled.name, compiled.name_span, compiled.body_span), (&parsed.name, parsed.name_span, parsed.body_span));
        assert_eq!((name, *name_span, *body_span), (&parsed.name, parsed.name_span, parsed.body_span));
    }
}

#[test]
fn import_branch_spans_cover_written_paths_and_aliases() {
    let source = "/* é */ use /* α */ ::m::{n::{x /* β */ as y, p! as q!,}, z::*, *, () as UnitAlias,} /* tail */;";
    let items = test_support::parse_items(source).unwrap();
    assert_item_span(source, &items[0], (9, 87),
        "use /* α */ ::m::{n::{x /* β */ as y, p! as q!,}, z::*, *, () as UnitAlias,}");
    let ItemBody::Decl(Decl::Use(glob @ PathGlob::Absolute(root))) = &items[0].body else {
        panic!("expected absolute import");
    };
    let check = |span: Option<phox::source::SourceSpan>, start: usize, text: &str| {
        let span = test_support::offsets(span);
        assert_eq!(span, (start, start + text.len()), "{text}");
        assert_eq!(&source[span.0..span.1], text);
    };
    check(root.span, 22, "::m::{n::{x /* β */ as y, p! as q!,}, z::*, *, () as UnitAlias,}");
    let PathGlobNodeBody::Tree(_, branches) = &root.body else { panic!("expected root group") };
    let [nested, prefixed_wildcard, wildcard, unit] = branches.as_slice() else {
        panic!("expected four branches");
    };
    check(nested.span, 28, "n::{x /* β */ as y, p! as q!,}");
    let PathGlobNodeBody::Tree(_, leaves) = &nested.body else { panic!("expected nested group") };
    assert_eq!(leaves.len(), 2);
    check(leaves[0].span, 32, "x /* β */ as y");
    check(leaves[1].span, 49, "p! as q!");
    check(prefixed_wildcard.span, 61, "z::*");
    check(wildcard.span, 67, "*");
    check(unit.span, 70, "() as UnitAlias");
    for (node, start) in [(prefixed_wildcard, 64), (wildcard, 67)] {
        let PathGlobNodeBody::List(_, PathGlobLeaf::Wildcard { span }) = &node.body else {
            panic!("expected wildcard");
        };
        check(*span, start, "*");
    }
    for (node, name_start, alias_start, expected_name, expected_alias) in [
        (&leaves[0], 32, 46, "x", "y"),
        (&leaves[1], 49, 55, "p!", "q!"),
        (unit, 70, 76, "()", "UnitAlias"),
    ] {
        let PathGlobNodeBody::List(_, PathGlobLeaf::Elem { name, name_span, alias: Some(alias) }) = &node.body
        else { panic!("expected aliased leaf") };
        assert_eq!(name, expected_name);
        assert_eq!(alias.name, expected_alias);
        check(*name_span, name_start, expected_name);
        check(alias.name_span, alias_start, expected_alias);
    }

    let absolute_wildcard = |prefix: Vec<&str>| {
        let mut components: Vec<_> = prefix.into_iter()
            .map(|part| PathComponent::Name(part.into())).collect();
        components.push(PathComponent::Wildcard);
        Path::Absolute(components)
    };
    assert_eq!(glob.flatten(), vec![
        ("y".into(), Path::absolute(vec!["m", "n", "x"])),
        ("q!".into(), Path::absolute(vec!["m", "n", "p!"])),
        ("<wildcard>".into(), absolute_wildcard(vec!["m", "z"])),
        ("<wildcard>".into(), absolute_wildcard(vec!["m"])),
        ("UnitAlias".into(), Path::absolute(vec!["m", "()"])),
    ]);

    let relative_source = "use m::x /* tail */;";
    let relative = test_support::parse_items(relative_source).unwrap();
    let ItemBody::Decl(Decl::Use(glob @ PathGlob::Relative(node))) = &relative[0].body else {
        panic!("expected relative import");
    };
    assert_eq!(test_support::offsets(node.span), (4, 8));
    assert_eq!(&relative_source[node.span.unwrap().range().start()..node.span.unwrap().range().end()], "m::x");
    let PathGlobNodeBody::List(_, PathGlobLeaf::Elem { name_span, alias: None, .. }) = &node.body else {
        panic!("expected unaliased leaf");
    };
    assert_eq!(test_support::offsets(*name_span), (7, 8));
    let mut relocated = node.clone();
    relocated.span = None;
    let relocated = PathGlob::Relative(relocated);
    assert_ne!(glob, &relocated);
    assert_eq!(glob.flatten(), vec![("x".into(), Path::relative(vec!["m", "x"]))]);
    assert_eq!(glob.flatten(), relocated.flatten());
    assert_eq!(glob.to_string(), relocated.to_string());
    assert_eq!(format!("{glob:?}"), r#"Relative(List(["m"], Elem("x", None)))"#);
    assert_eq!(format!("{glob:?}"), format!("{relocated:?}"));
}

#[test]
fn record_and_selector_spans_survive_compilation() {
    use phox::coreir::{CoreExpr, CoreIR, CorePat};
    use phox::typesys::{ApplySubst, RenameForPretty, Repr, Subst, VarNameMap};

    let source = "/* é */ let @{x, take = y} = @{x = 3, take = 4}; @{ first /* α */ = @{ pair = (@[x, y], 8) }, spare = 0 }.first.pair.0[1]";
    let check = |span: Option<phox::source::SourceSpan>, start: usize, text: &str| {
        let span = test_support::offsets(span);
        assert_eq!(span, (start, start + text.len()), "{text}");
        assert_eq!(&source[span.0..span.1], text);
    };
    fn binding(item: &Item) -> &Pat {
        let ItemBody::Stmt(Stmt::Let(pat, _)) = &item.body else { panic!("expected binding") };
        pat
    }
    fn expr(item: &Item) -> &phox::syntax::ast::Expr {
        let ItemBody::Expr(expr) = &item.body else { panic!("expected expression") };
        expr
    }
    let check_pattern = |pat: &Pat| {
        let PatBody::Record(fields) = &pat.body else { panic!("expected record pattern") };
        assert_eq!(fields.len(), 2);
        check(fields[0].span, 15, "x");
        check(fields[0].name_span, 15, "x");
        check(fields[0].pat.span, 15, "x");
        check(fields[1].span, 18, "take = y");
        check(fields[1].name_span, 18, "take");
        check(fields[1].pat.span, 25, "y");
    };
    let check_expression = |expr: &phox::syntax::ast::Expr| {
        let ExprBody::IndexAccess(tuple_access, key) = &expr.body else { panic!("expected array access") };
        check(key.span, 121, "1");
        let ExprBody::TupleAccess(pair_access, tuple_selector) = &tuple_access.body else { panic!("expected tuple access") };
        check(tuple_selector.span, 119, "0");
        let ExprBody::FieldAccess(first_access, pair_selector) = &pair_access.body else { panic!("expected pair access") };
        check(pair_selector.span, 114, "pair");
        let ExprBody::FieldAccess(record, first_selector) = &first_access.body else { panic!("expected first access") };
        check(first_selector.span, 108, "first");
        let ExprBody::Record(fields) = &record.body else { panic!("expected record") };
        assert_eq!(fields.len(), 2);
        check(fields[0].span, 53, "first /* α */ = @{ pair = (@[x, y], 8) }");
        check(fields[0].name_span, 53, "first");
        check(fields[1].span, 96, "spare = 0");
        let ExprBody::Record(nested) = &fields[0].value.body else { panic!("expected nested record") };
        check(nested[0].span, 73, "pair = (@[x, y], 8)");
        check(nested[0].name_span, 73, "pair");
        check(expr.span, 50, &source[50..]);
    };

    let mut engine = test_support::engine();
    let parsed = test_support::parse_in(&mut engine, source).unwrap();
    check_pattern(binding(&parsed[0]));
    check_expression(expr(&parsed[1]));
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut compiled = parsed.clone();
    let (value, _) = engine.run_items(&root, &mut compiled).unwrap();
    assert_eq!(value.to_string(), "4");
    check_pattern(binding(&compiled[0]));
    let compiled_expr = expr(&compiled[1]);
    for transformed in [
        compiled_expr.clone(),
        compiled_expr.repr(&mut engine.ctx),
        compiled_expr.apply_subst(&Subst::new()),
        compiled_expr.rename_var(&mut VarNameMap::new()),
    ] {
        check_expression(&transformed);
    }

    let path = root.borrow().path();
    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &path, &mut types);
    let resolved = resolver.resolve_module_tree(&parsed, &HashMap::new()).unwrap();
    let Body::Stmt(Stmt::Let(pattern, _)) = &resolved[0].body else { panic!("expected resolved binding") };
    let Body::Expr(expression) = &resolved[1].body else { panic!("expected resolved expression") };
    check_pattern(pattern);
    check_expression(expression);

    let mut core = CoreIR::new();
    core.lower(&compiled).unwrap();
    let global = Symbol::Unique(path.concat_str(&["x"]));
    let CoreExpr::Match(_, arms) = &core.globals[&global] else { panic!("expected global projection") };
    assert_eq!(arms[0].0, CorePat::Record(vec![
        ("x".into(), CorePat::Var(Symbol::local("?global0"))),
        ("take".into(), CorePat::Var(Symbol::local("?global1"))),
    ]));
    assert_eq!(arms[0].1, CoreExpr::local_var("?global0"));
}
