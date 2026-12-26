use std::collections::HashMap;

use indexmap::{IndexMap, IndexSet};

use crate::error::Error;

use super::Path;

/// Directed module dependency graph.
///
/// Edges point from a dependent module to the module it depends on. Therefore,
/// `topological_order` returns dependencies before their dependents.
#[derive(Clone, Debug, Default)]
pub struct ModuleGraph {
    dependencies: IndexMap<Path, IndexSet<Path>>,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
enum VisitState {
    Visiting,
    Complete,
}

impl ModuleGraph {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn add_module(&mut self, module: Path) {
        self.dependencies.entry(module).or_default();
    }

    /// Add an edge from `module` to one of its dependencies.
    ///
    /// Both endpoints are added to the graph if they are not present yet.
    pub fn add_dependency(&mut self, module: Path, dependency: Path) {
        self.dependencies.entry(dependency.clone()).or_default();
        self.dependencies
            .entry(module)
            .or_default()
            .insert(dependency);
    }

    pub fn dependencies_of(&self, module: &Path) -> Option<&IndexSet<Path>> {
        self.dependencies.get(module)
    }

    /// Return modules in dependency-first order, or the cycle that prevents it.
    pub fn topological_order(&self) -> Result<Vec<Path>, Error> {
        let mut states = HashMap::new();
        let mut stack = Vec::new();
        let mut ordered = Vec::with_capacity(self.dependencies.len());

        for module in self.dependencies.keys() {
            self.visit(module, &mut states, &mut stack, &mut ordered)?;
        }

        Ok(ordered)
    }

    fn visit(
        &self,
        module: &Path,
        states: &mut HashMap<Path, VisitState>,
        stack: &mut Vec<Path>,
        ordered: &mut Vec<Path>,
    ) -> Result<(), Error> {
        match states.get(module) {
            Some(VisitState::Complete) => return Ok(()),
            Some(VisitState::Visiting) => {
                let start = stack.iter().position(|entry| entry == module).unwrap();
                let mut cycle = stack[start..].to_vec();
                cycle.push(module.clone());
                return Err(Error::ModuleDependencyCycle(cycle));
            }
            None => {}
        }

        states.insert(module.clone(), VisitState::Visiting);
        stack.push(module.clone());

        if let Some(dependencies) = self.dependencies.get(module) {
            for dependency in dependencies {
                self.visit(dependency, states, stack, ordered)?;
            }
        }

        stack.pop();
        states.insert(module.clone(), VisitState::Complete);
        ordered.push(module.clone());
        Ok(())
    }
}
