//! Detached boot fixtures used only by the indexed regression feature.
//! Each fixture is produced by a real boot. Restoring it creates independent
//! mutable module trees and inference contexts for every test engine.
use super::*;
use std::sync::OnceLock;

struct BootFixture {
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
    compiled_modules: Vec<Path>,
}

impl BootFixture {
    fn capture(engine: &PhoxEngine) -> Self {
        assert!(engine.inference_overloads.is_none());
        assert!(engine.pending_type_kinds.is_empty());
        Self {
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
            compiled_modules: engine.compiled_modules.clone(),
        }
    }

    fn restore(&self) -> PhoxEngine {
        PhoxEngine {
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
            compiled_modules: self.compiled_modules.clone(),
        }
    }
}

pub(super) fn engine() -> PhoxEngine {
    static INDEXED: OnceLock<BootFixture> = OnceLock::new();
    INDEXED.get_or_init(|| BootFixture::capture(&PhoxEngine::boot_real())).restore()
}
