use std::collections::{HashMap, HashSet};
use std::rc::{Rc, Weak};
use std::cell::RefCell;

use super::*;

pub type RefModule = Rc<RefCell<Module>>;
pub type WeakRefModule = Weak<RefCell<Module>>;

pub struct Module {
    pub name: String,
    pub trait_members: HashMap<String, Vec<String>>, // ex. `{"Eq": ["==", "!="]}`
    pub(crate) trait_arities: HashMap<String, usize>,
    submods: HashMap<String, RefModule>,
    _exports: HashSet<String>,     // for `pub ...`
    pub using: HashMap<String, Path>, // for `use ... [as ...]`
    parent: Option<WeakRefModule>,
}

// Detached boot fixture for the indexed regression suite. Parent links are
// rebuilt when restoring, so submissions never share mutable module trees.
#[cfg(feature = "indexed-regression")]
#[derive(Clone)]
pub(crate) struct ModuleSnapshot {
    name: String,
    trait_members: HashMap<String, Vec<String>>,
    trait_arities: HashMap<String, usize>,
    exports: HashSet<String>,
    using: HashMap<String, Path>,
    children: Vec<ModuleSnapshot>,
}

#[cfg(feature = "indexed-regression")]
impl ModuleSnapshot {
    pub(crate) fn capture(module: &RefModule) -> Self {
        let m = module.borrow();
        Self {
            name: m.name.clone(), trait_members: m.trait_members.clone(),
            trait_arities: m.trait_arities.clone(), exports: m._exports.clone(),
            using: m.using.clone(), children: m.submods.values().map(Self::capture).collect(),
        }
    }

    pub(crate) fn restore(&self, parent: Option<&RefModule>) -> RefModule {
        let module = match parent {
            Some(parent) => parent.add_submod(&self.name),
            None => Module::new_root(&self.name),
        };
        {
            let mut m = module.borrow_mut();
            m.trait_members = self.trait_members.clone();
            m.trait_arities = self.trait_arities.clone();
            m._exports = self.exports.clone();
            m.using = self.using.clone();
        }
        for child in &self.children { child.restore(Some(&module)); }
        module
    }
}

pub trait ModuleExt {
    fn add_submod(&self, name: &str) -> RefModule;
    fn get_submod(&self, name: &str) -> Option<RefModule>;
    fn submods(&self) -> Vec<RefModule>;
}

impl ModuleExt for RefModule {
    fn add_submod(&self, name: &str) -> RefModule {
        let child = Rc::new(RefCell::new(Module {
            name: name.to_string(),
            trait_members: HashMap::new(),
            trait_arities: HashMap::new(),
            submods: HashMap::new(),
            _exports: HashSet::new(),
            using: HashMap::new(),
            parent: Some(Rc::downgrade(self)),
        }));
        self.borrow_mut().submods.insert(name.to_string(), child.clone());
        child
    }
    fn get_submod(&self, name: &str) -> Option<RefModule> {
        self.borrow().submods.get(name).cloned()
    }
    fn submods(&self) -> Vec<RefModule> {
        self.borrow().submods.values().cloned().collect()
    }
}

impl Module {
    pub fn new_root(name: &str) -> RefModule {
        Rc::new(RefCell::new(Module {
            name: name.to_string(),
            trait_members: HashMap::new(),
            trait_arities: HashMap::new(),
            submods: HashMap::new(),
            _exports: HashSet::new(),
            using: HashMap::new(),
            parent: None,
        }))
    }

    pub fn path(&self) -> Path {
        if let Some(parent) = self.parent() {
            parent.borrow().path().concat(&[PathComponent::Name(self.name.clone())])
        }
        else {
            Path::absolute(vec![self.name.clone()])
        }
    }
}

impl Module {
    pub fn add_alias(&mut self, name: &str, path: &Path) -> Result<(), Error> {
        if let Some(other) = self.using.get(name) {
            if other == path {
                Ok(())
            }
            else {
                Err(Error::ConflictAlias { name: name.to_string(), other: other.clone() })
            }
        }
        else {
            self.using.insert(name.to_string(), path.clone());
            Ok(())
        }
    }
}

impl Module {
    pub fn resolve_alias(&self, path: &Path) -> Option<Path> {
        match path {
            Path::Absolute(_) => Some(path.clone()),
            Path::Relative(xs) => {
                if let Some(alias) = self.using.get(&xs[0].to_string()) {
                    Some(alias.concat(&xs[1..]))
                }
                else {
                    None
                }
            }
        }
    }
}

impl Module {
    pub fn parent(&self) -> Option<RefModule> {
        self.parent.as_ref().and_then(|w| w.upgrade())
    }
}
