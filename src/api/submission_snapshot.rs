//! Checkpoint mutable compiler state while preserving public shared handles.
use super::*;
use std::cell::RefCell;

type SavedSymbols = IndexMap<Path, (SymbolEnv, (IndexMap<Path, Symbol>, bool))>;

pub(super) struct SubmissionSnapshot {
    module: Option<Module>,
    symbols: SavedSymbols,
    extern_symbols: SavedSymbols,
    inference_contexts: IndexMap<Path, (InferCtx, Option<InferSnapshot>)>,
    ctx: UnifiedContext,
    declarations: DeclarationIndex,
    impls: ImplEnv,
    starlets: StarletEnv,
    candidates: StarletCandidates,
    globals: vm::GlobalEnv,
}

impl SubmissionSnapshot {
    pub(super) fn capture(engine: &PhoxEngine, module: &RefModule) -> Self {
        fn symbols(envs: &IndexMap<Path, SymbolEnv>) -> SavedSymbols {
            envs.iter()
                .map(|(path, env)| (path.clone(), (env.clone(), env.snapshot())))
                .collect()
        }

        Self {
            // Imports and trait registration write to their compilation target.
            // Preflight rejects existing direct children, and recursion compiles
            // fresh children only. Existing descendants can serve as providers.
            module: snapshot_if_writable(module, || module.borrow().clone()),
            symbols: symbols(&engine.module_symbol_envs),
            extern_symbols: symbols(&engine.extern_symbol_envs),
            inference_contexts: engine
                .module_infer_ctxs
                .iter()
                .map(|(path, ctx)| {
                    let contents = snapshot_if_writable(&ctx.inner, || ctx.snapshot());
                    (path.clone(), (ctx.clone(), contents))
                })
                .collect(),
            ctx: engine.ctx.clone(),
            declarations: engine.declaration_index.clone(),
            impls: engine.impl_env.clone(),
            starlets: engine.starlet_env.clone(),
            candidates: engine.starlet_candidates.clone(),
            globals: engine.globals.clone(),
        }
    }

    pub(super) fn restore(self, engine: &mut PhoxEngine, module: &RefModule) {
        fn symbols(saved: SavedSymbols) -> IndexMap<Path, SymbolEnv> {
            saved
                .into_iter()
                .map(|(path, (mut env, contents))| {
                    env.restore_in_place(contents);
                    (path, env)
                })
                .collect()
        }

        if let Some(saved) = self.module {
            *module.borrow_mut() = saved;
        }
        engine.module_symbol_envs = symbols(self.symbols);
        engine.extern_symbol_envs = symbols(self.extern_symbols);
        engine.module_infer_ctxs = self
            .inference_contexts
            .into_iter()
            .map(|(path, (mut ctx, contents))| {
                if let Some(contents) = contents {
                    ctx.restore_in_place(contents);
                }
                (path, ctx)
            })
            .collect();
        engine.ctx = self.ctx;
        engine.declaration_index.rollback(self.declarations);
        engine.impl_env = self.impls;
        engine.starlet_env = self.starlets;
        engine.starlet_candidates = self.candidates;
        engine.globals = self.globals;
    }
}

// Submission runs synchronously on the caller's thread, without callbacks
// into the host. A read guard at entry therefore stays live through rollback
// and prevents writes to its cell. All other captured cells must be restored.
fn snapshot_if_writable<T, S>(cell: &RefCell<T>, capture: impl FnOnce() -> S) -> Option<S> {
    let writable = cell.try_borrow_mut().is_ok();
    if writable {
        Some(capture())
    } else {
        // Verify that the conflicting guard is a reader. A mutable borrow at
        // entry is incompatible with reading the submission's initial state.
        drop(cell.borrow());
        None
    }
}
