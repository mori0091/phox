use indexmap::IndexMap;
use std::{cmp::Ordering, fmt, hash::{Hash, Hasher}, sync::Arc};

use crate::syntax::ast::*;
use crate::module::*;
use super::*;

/// Identity of one registered impl. Clones retain the same immutable template.
#[derive(Clone)]
pub struct ImplHandle(Arc<ImplTemplate>);

impl ImplHandle {
    fn new(template: ImplTemplate) -> Self {
        Self(Arc::new(template))
    }

    pub fn template(&self) -> &ImplTemplate {
        &self.0
    }

    fn identity(&self) -> usize {
        Arc::as_ptr(&self.0) as usize
    }
}

impl fmt::Debug for ImplHandle {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_tuple("ImplHandle").field(&self.identity()).finish()
    }
}
impl PartialEq for ImplHandle {
    fn eq(&self, other: &Self) -> bool { Arc::ptr_eq(&self.0, &other.0) }
}
impl Eq for ImplHandle {}
impl PartialOrd for ImplHandle {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> { Some(self.cmp(other)) }
}
impl Ord for ImplHandle {
    fn cmp(&self, other: &Self) -> Ordering { self.identity().cmp(&other.identity()) }
}
impl Hash for ImplHandle {
    fn hash<H: Hasher>(&self, state: &mut H) { self.identity().hash(state); }
}

// ===== Impl Environment =====
// set of typed impls.
pub struct ImplEnv {
    map: IndexMap<String, ImplHandle>,
    method_map: IndexMap<Symbol, Vec<SchemeTemplate<Type>>>,
}

impl ImplEnv {
    pub fn new() -> Self {
        ImplEnv {
            map: IndexMap::new(),
            method_map: IndexMap::new(),
        }
    }
    pub fn insert(&mut self, tmpl: SchemeTemplate<TypedImpl>) -> bool {
        let key = tmpl.scheme_ref().pretty();
        if self.map.contains_key(&key) {
            return false;
        }
        for (sym, _e, _ty) in tmpl.scheme_ref().target.members.iter() {
            let member_sch = tmpl.scheme_ref().get_member_scheme(sym).unwrap();
            let member_sch_tmpl = SchemeTemplate::new(member_sch);
            self.method_map.entry(sym.clone()).or_insert(vec![]);
            self.method_map.entry(sym.clone()).and_modify(|xs| xs.push(member_sch_tmpl));
        }
        self.map.insert(key, ImplHandle::new(tmpl));
        true
    }
    pub fn iter(&self) -> impl Iterator<Item = &SchemeTemplate<TypedImpl>> {
        self.map.values().map(ImplHandle::template)
    }
    pub fn handles_by_name(&self, trait_name: &Symbol) -> Vec<ImplHandle> {
        self.map.values().filter(|handle|
            handle.template().scheme_ref().target.head.name == *trait_name
        ).cloned().collect()
    }
    pub fn get_by_name(&self, trait_name: &Symbol) -> Vec<SchemeTemplate<TypedImpl>> {
        let mut tmpls = Vec::new();
        for tmpl in self.iter() {
            if tmpl.scheme_ref().target.head.name == *trait_name {
                tmpls.push(tmpl.clone());
            }
        }
        tmpls
    }
    pub fn get_by_head(&self, head: &TraitHead) -> Vec<SchemeTemplate<TypedImpl>> {
        let mut tmpls = Vec::new();
        for tmpl in self.iter() {
            if tmpl.scheme_ref().target.head.pretty() == head.pretty() {
                tmpls.push(tmpl.clone());
            }
        }
        tmpls
    }

    /// Check head overlap independently of residual requirements. Each
    /// candidate gets fresh variables and a private unification context.
    pub fn conflicting_head(&self, head: &TraitHead, ctx: &UnifiedContext) -> Option<TraitHead> {
        for template in self.iter() {
            let scheme = template.scheme_ref();
            if scheme.target.head.name != head.name {
                continue;
            }
            let mut trial = ctx.clone();
            trial.clear_non_touchable();
            let head = head.repr(&mut trial);
            let mut vars = indexmap::IndexSet::new();
            head.free_vars(&mut trial, &mut vars);
            let incoming = Scheme::poly(vars.into_iter().collect(), head).fresh_copy(&mut trial);
            let existing = Scheme::poly(scheme.vars.clone(), scheme.target.head.clone())
                .fresh_copy(&mut trial);
            if incoming.target.unify(&mut trial.ty, &existing.target).is_ok() {
                return Some(scheme.target.head.clone());
            }
        }
        None
    }
    pub fn get_by_member_name(&self, member_name: &Symbol) -> Vec<SchemeTemplate<Type>> {
        match self.method_map.get(member_name) {
            Some(xs) => xs.to_vec(),
            None => vec![],
        }
    }
}
