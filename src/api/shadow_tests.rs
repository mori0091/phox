//! Small, test-only observations of the two name-resolution paths.
use super::*;
use crate::reference_resolution::{ResolvedItem, ResolvedItemBody, TypeResolver};

// Build indexes for the input without compiling or executing it. The boot
// indexes supply the same prelude/core declarations as the normal engine.
fn index_input(
    engine: &PhoxEngine,
    root: &Path,
    items: &[Item],
) -> (DeclarationIndex, ImportIndex, HashMap<Path, Vec<Item>>) {
    let discovered = discovery::discover_module_items(root, items).unwrap();
    let mut declarations = engine.declaration_index.clone();
    for path in discovered.keys() {
        declarations.retire_module_tree(path);
    }
    declarations.index_source_items(root, items);
    for (path, children) in &discovered {
        declarations.index_source_items(path, children);
    }
    let mut known = engine.roots.module_paths();
    known.extend(discovered.keys().cloned());
    known.push(root.clone());
    known.sort();
    known.dedup();
    let imports = discovery::build_import_index(
        root,
        items,
        &discovered,
        &known,
        &declarations,
        &engine.import_index,
    )
    .unwrap();
    (declarations, imports, discovered)
}

struct LegacyObservation {
    // One entry per source item. A resolved item is captured before inference.
    resolved: Vec<Item>,
    stopped: Option<LegacyStop>,
}

#[derive(Debug)]
enum LegacyStop {
    Resolve(Error),
    Infer(Error),
    Register(Error),
}

impl std::fmt::Display for LegacyStop {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Resolve(error) => write!(f, "resolve: {error}"),
            Self::Infer(error) => write!(f, "infer: {error}"),
            Self::Register(error) => write!(f, "register: {error}"),
        }
    }
}

fn observe_legacy(engine: &mut PhoxEngine, items: &[Item]) -> LegacyObservation {
    let module = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut observation = LegacyObservation {
        resolved: Vec::new(),
        stopped: None,
    };
    for mut item in items.iter().cloned() {
        if let Err(error) = engine.resolve_item(&module, &mut item) {
            observation.stopped = Some(LegacyStop::Resolve(error));
            break;
        }
        observation.resolved.push(item.clone());
        if let Err(error) = engine.infer_item(&module, &mut item) {
            observation.stopped = Some(LegacyStop::Infer(error));
            break;
        }
        if let Err(error) = crate::typesys::register_item(engine, &module, &mut item) {
            observation.stopped = Some(LegacyStop::Register(error));
            break;
        }
    }
    observation
}

// Fixtures select a specific expression rather than traversing arbitrary ASTs.
fn expression(body: &ItemBody) -> &Expr {
    match body {
        ItemBody::Expr(expr) => expr,
        ItemBody::Stmt(Stmt::Let(_, expr) | Stmt::LetRec(_, expr)) => expr,
        _ => panic!("fixture has no expression"),
    }
}

fn resolved_expression(body: &ResolvedItemBody) -> &Expr {
    match body {
        ResolvedItemBody::Expr(expr) => expr,
        ResolvedItemBody::Stmt(Stmt::Let(_, expr) | Stmt::LetRec(_, expr)) => expr,
        _ => panic!("fixture has no expression"),
    }
}

fn variable(expr: &Expr) -> Symbol {
    match &expr.body {
        ExprBody::Var(symbol) => symbol.clone(),
        _ => panic!("fixture has no variable"),
    }
}

fn lambda_body(expr: &Expr) -> Symbol {
    match &expr.body {
        ExprBody::Abs(_, body) => variable(body),
        _ => panic!("fixture has no lambda"),
    }
}

fn compare(source: &str, item: usize, select: fn(&Expr) -> Symbol) -> (Symbol, Symbol) {
    let mut engine = PhoxEngine::new_legacy();
    let items = parse_items(source).unwrap();
    let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let (declarations, imports, modules) = index_input(&engine, &root, &items);
    let mut types = TypeContext::new();
    let resolved = TypeResolver::new(&declarations, &imports, &root, &mut types)
        .resolve_module_tree(&items, &modules)
        .unwrap();
    let legacy = observe_legacy(&mut engine, &items);
    let old = legacy
        .resolved
        .get(item)
        .unwrap_or_else(|| panic!("item {item} unobservable: {:?}", legacy.stopped));
    (
        select(expression(&old.body)),
        select(resolved_expression(&resolved[item].body)),
    )
}

fn compare_module(source: &str) -> (LegacyObservation, Vec<ResolvedItem>, DeclarationIndex) {
    let mut engine = PhoxEngine::new_legacy();
    let items = parse_items(source).unwrap();
    let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let (declarations, imports, modules) = index_input(&engine, &root, &items);
    let mut types = TypeContext::new();
    let resolved = TypeResolver::new(&declarations, &imports, &root, &mut types)
        .resolve_module_tree(&items, &modules)
        .unwrap();
    let legacy = observe_legacy(&mut engine, &items);
    (legacy, resolved, declarations)
}

fn compare_variable_at(
    legacy: &LegacyObservation,
    resolved: &[ResolvedItem],
    item: usize,
) -> (Symbol, Symbol) {
    let old = legacy
        .resolved
        .get(item)
        .unwrap_or_else(|| panic!("item {item} unobservable: {:?}", legacy.stopped));
    (
        variable(expression(&old.body)),
        variable(resolved_expression(&resolved[item].body)),
    )
}

#[test]
fn imports_reexports_and_shadowing_agree() {
    let (legacy, resolved, _) = compare_module(
        r#"
        mod probe_source { let probe_value = 42; };
        mod probe_facade { use ::__main__::probe_source::probe_value as forwarded; };
        use probe_facade::forwarded as imported;
        use probe_source as provider;
        let probe_a = imported;
        let probe_b = provider::probe_value;
        let probe_f = \imported. imported;
        type ProbeBox = ProbeBoxValue Int;
        let probe_unpack = \ProbeBoxValue x. x;
        mod probe_wild { use ::__main__::probe_source::*; };
        use probe_wild::*;
        let probe_wild_ref = probe_value;
    "#,
    );
    let expected = Symbol::Unique(Path::absolute(vec![
        "__main__",
        "probe_source",
        "probe_value",
    ]));
    for item in [4, 5, 11] {
        let (old, new) = compare_variable_at(&legacy, &resolved, item);
        assert_eq!(old, expected);
        assert_eq!(old, new);
    }
    let old = legacy.resolved.get(6).expect("lambda unobservable");
    let old = lambda_body(expression(&old.body));
    let new = lambda_body(resolved_expression(&resolved[6].body));
    assert_eq!(old, Symbol::Local("imported".into()));
    assert_eq!(old, new);
    fn constructor(expr: &Expr) -> Symbol {
        match &expr.body {
            ExprBody::Abs(Pat::Con(symbol, _), _) => symbol.clone(),
            _ => panic!("fixture has no constructor pattern"),
        }
    }
    let old = constructor(expression(&legacy.resolved[8].body));
    let new = constructor(resolved_expression(&resolved[8].body));
    assert_eq!(
        old,
        Symbol::Unique(Path::absolute(vec!["__main__", "ProbeBoxValue"]))
    );
    assert_eq!(old, new);
}

#[test]
fn repl_redefinition_compares_paths_and_checks_occurrences_separately() {
    let mut engine = PhoxEngine::new_legacy();
    let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let mut previous = None;
    for source in [
        "let shadow_repl_probe = 1;",
        "let shadow_repl_probe = 2;",
        "shadow_repl_probe",
    ] {
        let items = parse_items(source).unwrap();
        let (declarations, imports, modules) = index_input(&engine, &root, &items);
        let mut types = TypeContext::new();
        let resolved = TypeResolver::new(&declarations, &imports, &root, &mut types)
            .resolve_module_tree(&items, &modules)
            .unwrap();
        let ids =
            declarations.ids_in_namespace(&root, DeclarationNamespace::Value, "shadow_repl_probe");
        assert_eq!(ids.len(), 1);
        if source.starts_with("let") {
            if let Some(old) = &previous {
                assert_ne!(old, &ids[0]);
                assert!(declarations.get(old).is_some());
            }
            previous = Some(ids[0].clone());
        } else {
            assert_eq!(previous.as_ref(), Some(&ids[0]));
        }
        engine.declaration_index = declarations;
        engine.import_index = imports;
        let legacy = observe_legacy(&mut engine, &items);
        assert!(legacy.stopped.is_none(), "{:?}", legacy.stopped);
        if !source.starts_with("let") {
            let (old, new) = compare_variable_at(&legacy, &resolved, 0);
            assert_eq!(old, Symbol::Unique(root.concat_str(&["shadow_repl_probe"])));
            assert_eq!(old, new);
        }
    }
}

#[test]
fn explicit_import_precedes_wildcard_even_when_legacy_rejects_alias() {
    let mut engine = PhoxEngine::new_legacy();
    let items = parse_items(
        r#"
        mod probe_explicit { let probe_shared = 1; };
        mod probe_wildcard { let probe_shared = 2; };
        use probe_explicit::probe_shared;
        use probe_wildcard::*;
        probe_shared
    "#,
    )
    .unwrap();
    let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let (declarations, imports, modules) = index_input(&engine, &root, &items);
    let mut types = TypeContext::new();
    let resolved = TypeResolver::new(&declarations, &imports, &root, &mut types)
        .resolve_module_tree(&items, &modules)
        .unwrap();
    assert_eq!(
        variable(resolved_expression(&resolved[4].body)),
        Symbol::Unique(root.concat_str(&["probe_explicit", "probe_shared"]))
    );
    let legacy = observe_legacy(&mut engine, &items);
    assert_eq!(legacy.resolved.len(), 3);
    assert!(
        matches!(
            legacy.stopped,
            Some(LegacyStop::Resolve(Error::ConflictAlias { ref name, ref other }))
                if name == "probe_shared"
                    && *other == root.concat_str(&["probe_explicit", "probe_shared"])
        ),
        "{:?}",
        legacy.stopped
    );
    // The legacy alias registration stops before the reference is observed.
}

#[test]
fn unknown_name_legacy_symbol_does_not_prove_a_declaration_exists() {
    let mut engine = PhoxEngine::new_legacy();
    let items = parse_items("shadow_missing_d4_probe").unwrap();
    let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let (declarations, imports, modules) = index_input(&engine, &root, &items);
    let mut types = TypeContext::new();
    let result = TypeResolver::new(&declarations, &imports, &root, &mut types)
        .resolve_module_tree(&items, &modules);
    assert_eq!(
        result,
        Err(crate::reference_resolution::ResolutionError::Unknown(
            Path::relative(vec!["shadow_missing_d4_probe"])
        ))
    );

    let module = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut legacy = items[0].clone();
    engine.resolve_item(&module, &mut legacy).unwrap();
    assert_eq!(
        variable(expression(&legacy.body)),
        Symbol::Unique(root.concat_str(&["shadow_missing_d4_probe"]))
    );
    // The legacy relative lookup has not checked the declaration or inferred it.
}

#[test]
fn type_and_trait_names_and_parameter_sharing_agree() {
    use crate::typesys::{Type, TypeExpr};

    let mut engine = PhoxEngine::new_legacy();
    let items = parse_items(
        r#"
        type ProbePair a = ProbePairValue a a;
        trait ProbeEcho a {
            probe_echo : ProbePair a -> a;
            probe_other : a -> a;
        };
    "#,
    )
    .unwrap();
    let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let (declarations, imports, modules) = index_input(&engine, &root, &items);
    let mut types = TypeContext::new();
    let resolved = TypeResolver::new(&declarations, &imports, &root, &mut types)
        .resolve_module_tree(&items, &modules)
        .unwrap();

    let module = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut old = items.clone();
    engine.resolve_item(&module, &mut old[0]).unwrap();
    let ItemBody::Decl(Decl::NamedType(old_type)) = &old[0].body else {
        panic!("legacy type")
    };
    let ResolvedItemBody::Type(new_type) = &resolved[0].body else {
        panic!("resolved type")
    };
    assert_eq!(old_type.name, new_type.name);
    for def in [old_type, new_type] {
        let Variant::Tuple(name, args) = &def.variants[0] else {
            panic!("variant")
        };
        assert_eq!(name, &Symbol::Unique(root.concat_str(&["ProbePairValue"])));
        assert_eq!(
            args,
            &vec![Type::Var(def.params[0]), Type::Var(def.params[0])]
        );
    }

    engine.resolve_item(&module, &mut old[1]).unwrap();
    let ResolvedItemBody::Trait(new_trait) = &resolved[1].body else {
        panic!("resolved trait")
    };
    let pair = Symbol::Unique(root.concat_str(&["ProbePair"]));
    for (index, name) in ["probe_echo", "probe_other"].iter().enumerate() {
        // Legacy trait declarations store resolved heads and types in the
        // member environment, leaving the declaration itself as raw syntax.
        let schemes = engine
            .get_infer_ctx(&module)
            .get_trait_member_schemes(&Symbol::trait_member(*name))
            .unwrap();
        assert_eq!(schemes.len(), 1);
        let scheme = schemes.first().unwrap().scheme_ref();
        let head = scheme.constraints.primary.as_ref().unwrap();
        assert_eq!(head.name, new_trait.name);
        let Type::Var(old_id) = head.params[0] else {
            panic!("legacy parameter")
        };
        let new_id = new_trait.params[0];
        let expected = |id| {
            let a = Type::Var(id);
            let arg = if index == 0 {
                Type::app(
                    TypeExpr::Ty(Type::Con(pair.clone())),
                    TypeExpr::Ty(a.clone()),
                )
            } else {
                a.clone()
            };
            Type::fun(arg, a)
        };
        assert_eq!(scheme.target, expected(old_id));
        assert_eq!(new_trait.members[index].1, expected(new_id));
    }
}

#[test]
fn method_and_starlet_compare_legacy_symbols_and_new_candidates() {
    let (legacy, resolved, declarations) = compare_module(
        r#"
        trait ProbeTrait a { probe_method : a -> a; };
        impl ProbeTrait Int { probe_method = \x. x; };
        *let probe_over = \x. x;
        let probe_method_ref = probe_method;
        let probe_starlet_ref = probe_over;
    "#,
    );
    let (old, new) = compare_variable_at(&legacy, &resolved, 3);
    assert_eq!(old, Symbol::Local("probe_method".into()));
    let Symbol::WithCandidates {
        symbol,
        declarations: ids,
    } = new
    else {
        panic!("method candidates missing")
    };
    assert_eq!(*symbol, Symbol::Method("probe_method".into()));
    assert_eq!(ids.len(), 1);
    assert_eq!(
        declarations.get(&ids[0]).unwrap().owner,
        Some(Symbol::Unique(Path::absolute(vec![
            "__main__",
            "ProbeTrait"
        ])))
    );
    let (old_starlet, new) = compare_variable_at(&legacy, &resolved, 4);
    let Symbol::WithCandidates {
        symbol,
        declarations: ids,
    } = new
    else {
        panic!("Starlet candidates missing")
    };
    assert_eq!(old_starlet, *symbol);
    assert_eq!(ids.len(), 1);
    assert_eq!(
        declarations.get(&ids[0]).unwrap().namespace,
        DeclarationNamespace::Starlet
    );
}

#[test]
fn basic_global_and_lexical_references_agree() {
    let (old, new) = compare("let answer = 42; answer", 1, variable);
    assert_eq!(
        old,
        Symbol::Unique(Path::absolute(vec!["__main__", "answer"]))
    );
    assert_eq!(old, new);

    let (old, new) = compare("let x = 1; \\x. x", 1, lambda_body);
    assert_eq!(old, Symbol::Local("x".into()));
    assert_eq!(old, new);
}

#[test]
fn forward_reference_is_observed_before_inference_stops() {
    let mut engine = PhoxEngine::new_legacy();
    let items = parse_items(
        "let shadow_probe_early = shadow_probe_late; let shadow_probe_late = 1; shadow_probe_early",
    )
    .unwrap();
    let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let (declarations, imports, modules) = index_input(&engine, &root, &items);
    let mut types = TypeContext::new();
    let resolved = TypeResolver::new(&declarations, &imports, &root, &mut types)
        .resolve_module_tree(&items, &modules)
        .unwrap();
    let legacy = observe_legacy(&mut engine, &items);
    assert_eq!(legacy.resolved.len(), 1);
    assert!(
        matches!(legacy.stopped, Some(LegacyStop::Infer(_))),
        "{:?}",
        legacy.stopped
    );
    let expected = Symbol::Unique(root.concat_str(&["shadow_probe_late"]));
    assert_eq!(variable(expression(&legacy.resolved[0].body)), expected);
    assert_eq!(variable(resolved_expression(&resolved[0].body)), expected);
    // Later legacy items are unobservable after the inference failure.
}
