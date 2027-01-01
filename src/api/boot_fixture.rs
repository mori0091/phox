//! Detached boot fixtures used by explicit regression-test construction.
//! Each fixture is produced by a real boot. Restoring it creates independent
//! mutable module trees and inference contexts for every test engine.
use super::*;
use std::sync::OnceLock;

struct BootFixture {
    sources: crate::source::SourceMapFixture,
    ctx: UnifiedContext,
    roots: Vec<ModuleSnapshot>,
    extern_symbol_envs: IndexMap<Path, (IndexMap<Path, Symbol>, bool)>,
    module_symbol_envs: IndexMap<Path, (IndexMap<Path, Symbol>, bool)>,
    module_infer_ctxs: IndexMap<Path, InferSnapshot>,
    starlet_env: StarletEnv,
    impl_env: ImplEnv,
    globals: vm::GlobalEnv,
    discovered_module_items: HashMap<Path, Vec<Item>>,
    declaration_index: DeclarationIndex,
    import_index: ImportIndex,
    starlet_candidates: StarletCandidates,
}

impl BootFixture {
    fn capture(engine: &PhoxEngine) -> Self {
        assert!(engine.inference_overloads.is_none());
        assert!(engine.pending_type_kinds.is_empty());
        Self {
            sources: engine.sources.capture_fixture(),
            ctx: engine.ctx.clone(),
            roots: engine.roots.snapshot(),
            extern_symbol_envs: engine.extern_symbol_envs.iter().map(|(p, env)| (p.clone(), env.snapshot())).collect(),
            module_symbol_envs: engine.module_symbol_envs.iter().map(|(p, env)| (p.clone(), env.snapshot())).collect(),
            module_infer_ctxs: engine.module_infer_ctxs.iter()
                .map(|(path, ctx)| (path.clone(), ctx.snapshot())).collect(),
            starlet_env: engine.starlet_env.clone(),
            impl_env: engine.impl_env.clone(),
            globals: engine.globals.clone(),
            discovered_module_items: engine.discovered_module_items.clone(),
            declaration_index: engine.declaration_index.clone(),
            import_index: engine.import_index.clone(),
            starlet_candidates: engine.starlet_candidates.clone(),
        }
    }

    fn restore(&self) -> PhoxEngine {
        PhoxEngine {
            sources: self.sources.restore(),
            ctx: self.ctx.clone(),
            roots: RootModules::restore(&self.roots),
            extern_symbol_envs: self.extern_symbol_envs.iter().map(|(p, env)| (p.clone(), SymbolEnv::restore(env))).collect(),
            module_symbol_envs: self.module_symbol_envs.iter().map(|(p, env)| (p.clone(), SymbolEnv::restore(env))).collect(),
            module_infer_ctxs: self.module_infer_ctxs.iter()
                .map(|(path, ctx)| (path.clone(), InferCtx::restore(ctx))).collect(),
            starlet_env: self.starlet_env.clone(),
            impl_env: self.impl_env.clone(),
            globals: self.globals.clone(),
            discovered_module_items: self.discovered_module_items.clone(),
            declaration_index: self.declaration_index.clone(),
            import_index: self.import_index.clone(),
            starlet_candidates: self.starlet_candidates.clone(),
            inference_overloads: None,
            pending_type_kinds: HashMap::new(),
            specialization_cache: Some(SpecializationCache::new()),
        }
    }
}

pub(super) fn engine() -> PhoxEngine {
    static FIXTURE: OnceLock<BootFixture> = OnceLock::new();
    FIXTURE.get_or_init(|| BootFixture::capture(&PhoxEngine::boot_real())).restore()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::source::{SourceOrigin, Span};
    use std::rc::Rc;
    use std::thread;

    #[test]
    fn fixture_restores_source_ids_across_threads_with_independent_maps() {
        let mut engine = PhoxEngine::unbooted();
        let origin = SourceOrigin::Builtin { name: "fixture" };
        let id = engine.sources.register(origin.clone(), Rc::from("猫")).unwrap();
        let at = engine.sources.span(id, Span::new(0, 3).unwrap()).unwrap();
        let fixture = BootFixture::capture(&engine);

        let new_ids: Vec<_> = thread::scope(|scope| {
            let workers: Vec<_> = (0..2)
                .map(|_| {
                    scope.spawn(|| {
                        let mut restored = fixture.restore();
                        assert_eq!(restored.source_map().get(id).unwrap().origin(), &origin);
                        assert_eq!(restored.source_map().slice(at), Some("猫"));
                        restored.sources.remove(id).unwrap();
                        assert!(restored.source_map().slice(at).is_none());
                        restored.sources.register(origin.clone(), Rc::from("猫")).unwrap()
                    })
                })
                .collect();
            workers.into_iter().map(|worker| worker.join().unwrap()).collect()
        });

        assert_ne!(new_ids[0], new_ids[1]);
        assert!(new_ids.iter().all(|&new_id| new_id != id));
        assert!(new_ids.iter().all(|&new_id| engine.source_map().get(new_id).is_none()));
        assert_eq!(engine.source_map().slice(at), Some("猫"));
        assert_eq!(fixture.restore().source_map().slice(at), Some("猫"));
        assert!(PhoxEngine::unbooted().source_map().get(id).is_none());
    }
}
