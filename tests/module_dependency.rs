use phox::error::Error;
use phox::module::{ModuleGraph, Path};

fn module(name: &str) -> Path {
    Path::absolute(vec![name])
}

#[test]
fn dependency_order_places_dependencies_first() {
    let a = module("a");
    let b = module("b");
    let c = module("c");
    let d = module("d");

    let mut graph = ModuleGraph::new();
    graph.add_module(a.clone());
    graph.add_dependency(a.clone(), b.clone());
    graph.add_dependency(a.clone(), c.clone());
    graph.add_dependency(b.clone(), d.clone());

    let order = graph.topological_order().unwrap();
    let position = |path: &Path| order.iter().position(|item| item == path).unwrap();

    assert!(position(&d) < position(&b));
    assert!(position(&b) < position(&a));
    assert!(position(&c) < position(&a));
}

#[test]
fn isolated_modules_are_included_in_order() {
    let a = module("a");
    let b = module("b");

    let mut graph = ModuleGraph::new();
    graph.add_module(a.clone());
    graph.add_module(b.clone());

    assert_eq!(graph.topological_order().unwrap(), vec![a, b]);
}

#[test]
fn duplicate_dependency_is_only_recorded_once() {
    let a = module("a");
    let b = module("b");

    let mut graph = ModuleGraph::new();
    graph.add_dependency(a.clone(), b.clone());
    graph.add_dependency(a.clone(), b.clone());

    assert_eq!(graph.dependencies_of(&a).unwrap().len(), 1);
    assert_eq!(graph.topological_order().unwrap(), vec![b, a]);
}

#[test]
fn self_dependency_is_reported_as_cycle() {
    let a = module("a");

    let mut graph = ModuleGraph::new();
    graph.add_dependency(a.clone(), a.clone());

    assert_eq!(
        graph.topological_order(),
        Err(Error::ModuleDependencyCycle(vec![a.clone(), a]))
    );
}

#[test]
fn multi_module_cycle_reports_closed_path() {
    let a = module("a");
    let b = module("b");
    let c = module("c");

    let mut graph = ModuleGraph::new();
    graph.add_module(a.clone());
    graph.add_module(b.clone());
    graph.add_module(c.clone());
    graph.add_dependency(a.clone(), b.clone());
    graph.add_dependency(b.clone(), c.clone());
    graph.add_dependency(c.clone(), a.clone());

    assert_eq!(
        graph.topological_order(),
        Err(Error::ModuleDependencyCycle(vec![a, b, c, module("a")]))
    );
}

#[test]
fn cycle_error_displays_dependency_path() {
    let a = module("a");
    let b = module("b");

    let mut graph = ModuleGraph::new();
    graph.add_module(a.clone());
    graph.add_module(b.clone());
    graph.add_dependency(a, b.clone());
    graph.add_dependency(b, module("a"));

    let error = graph.topological_order().unwrap_err();
    assert!(error.to_string().contains("module dependency cycle:"));
    assert!(error.to_string().contains("::a -> ::b -> ::a"));
}
