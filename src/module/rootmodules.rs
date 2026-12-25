use std::collections::HashMap;
use super::*;

pub struct RootModules {
    map: HashMap<String, RefModule>,
}

impl RootModules {
    #[cfg(feature = "indexed-regression")]
    pub(crate) fn snapshot(&self) -> Vec<ModuleSnapshot> {
        self.values().map(ModuleSnapshot::capture).collect()
    }

    #[cfg(feature = "indexed-regression")]
    pub(crate) fn restore(snapshots: &[ModuleSnapshot]) -> Self {
        let mut roots = Self::new();
        for snapshot in snapshots { roots.add(snapshot.restore(None)); }
        roots
    }

    pub fn new() -> Self {
        RootModules { map: HashMap::new() }
    }

    pub fn add(&mut self, module: RefModule) {
        let name = module.borrow().name.clone();
        self.map.insert(name, module);
    }

    pub fn get(&self, name: &str) -> Option<RefModule> {
        self.map.get(name).cloned()
    }

    pub fn keys(&self) -> std::collections::hash_map::Keys<'_, String, RefModule> {
        self.map.keys()
    }

    pub fn values(&self) -> std::collections::hash_map::Values<'_, String, RefModule> {
        self.map.values()
    }

    /// Collect the paths of all registered roots and their current submodules.
    pub fn module_paths(&self) -> Vec<Path> {
        fn collect(module: &RefModule, paths: &mut Vec<Path>) {
            paths.push(module.borrow().path());
            for submodule in module.submods() {
                collect(&submodule, paths);
            }
        }

        let mut paths = Vec::new();
        for root in self.values() {
            collect(root, &mut paths);
        }
        paths
    }

    pub fn iter(&self) -> std::collections::hash_map::Iter<'_, String, RefModule> {
        self.map.iter()
    }
}
