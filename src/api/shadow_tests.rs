//! Small, test-only observations of the two name-resolution paths.
use super::*;
use crate::reference_resolution::{ResolvedItemBody, TypeResolver};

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
    stopped: Option<String>,
}

fn observe_legacy(engine: &mut PhoxEngine, items: &[Item]) -> LegacyObservation {
    let module = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut observation = LegacyObservation {
        resolved: Vec::new(),
        stopped: None,
    };
    for mut item in items.iter().cloned() {
        if let Err(error) = engine.resolve_item(&module, &mut item) {
            observation.stopped = Some(format!("resolve: {error}"));
            break;
        }
        observation.resolved.push(item.clone());
        if let Err(error) = engine.infer_item(&module, &mut item) {
            observation.stopped = Some(format!("infer: {error}"));
            break;
        }
        if let Err(error) = crate::typesys::register_item(engine, &module, &mut item) {
            observation.stopped = Some(format!("register: {error}"));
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
    let mut engine = PhoxEngine::new();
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
    let mut engine = PhoxEngine::new();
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
    assert!(legacy.stopped.as_deref().unwrap().starts_with("infer:"));
    let expected = Symbol::Unique(root.concat_str(&["shadow_probe_late"]));
    assert_eq!(variable(expression(&legacy.resolved[0].body)), expected);
    assert_eq!(variable(resolved_expression(&resolved[0].body)), expected);
    // Later legacy items are unobservable after the inference failure.
}
