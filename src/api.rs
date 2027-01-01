use std::collections::HashMap;
use std::rc::Rc;
use crate::source::{SourceId, SourceMap, SourceOrigin};

use indexmap::IndexMap;

use crate::error::Error;
use crate::syntax::ast::*;

use crate::module::*;
use crate::typesys::*;
pub use crate::typesys::Pretty;

use crate::coreir::CoreIR;
use crate::vmir::VMIR;
use crate::vm;

mod bootstrap;
use bootstrap::*;

mod discovery;
mod candidate_application;
mod overload_candidates;
mod provider_types;
mod compilation;
mod submission_snapshot;
mod submission_sources;
pub(crate) mod source_positions;
pub(crate) mod parsing;
pub use parsing::{parse, parse_items, parse_expr, parse_type, LocatedParseError, ParseSourceError, ParserActionError, RelativeParseError};
pub use submission_sources::{SubmissionError, SubmissionErrorKind};
pub(crate) use submission_sources::SubmissionSources;
mod validation;
pub(crate) mod module_compilation;
#[cfg(feature = "test-fixtures")]
mod boot_fixture;
pub use discovery::{
    validate_module_declarations, Declaration, DeclarationConflict, DeclarationConflictKind,
    DeclarationId, DeclarationIndex, DeclarationNamespace, DeclarationOrigin, DeclarationSite,
    ImportBinding, ImportBindingId, ImportConflict, ImportIndex, ImportIssue, ImportIssueKind,
    ImportRoute, ImportTarget, ModuleImportRoute,
};
pub use provider_types::{ProviderTypeError, ProviderTypeInfo};
pub use candidate_application::{AppliedOverload, CandidateApplicationError};
pub use overload_candidates::{
    OverloadCandidate, OverloadCandidateError, StarletCandidates,
};

pub mod loader;
use loader::*;

pub const DEFAULT_USER_ROOT_MODULE_NAME: &str = "__main__";

pub struct PhoxEngine {
    pub(crate) sources: SourceMap,
    pub ctx: UnifiedContext,
    pub roots: RootModules,
    pub extern_symbol_envs: IndexMap<Path, SymbolEnv>, // extern symbol table for each modules
    pub module_symbol_envs: IndexMap<Path, SymbolEnv>, // local symbol table for each modules
    pub module_infer_ctxs: IndexMap<Path, InferCtx>,   // kind_env, type_env, and trait_member_env for each modules
    pub(crate) starlet_env: StarletEnv,                      // starlet_env ; the set of `SchemeTeamplate<TypedStarlet>`s for each defined `*let`.
    pub(crate) impl_env: ImplEnv,                            // impl_env ; the set of `SchemeTeamplate<TypedImpl>`s for each defined `impl`.
    pub globals: vm::GlobalEnv,
    pub(crate) discovered_module_items: HashMap<Path, Vec<Item>>,
    declaration_index: DeclarationIndex,
    import_index: ImportIndex,
    starlet_candidates: StarletCandidates,
    inference_overloads: Option<compilation::InferenceOverloads>,
    pending_type_kinds: HashMap<DeclarationId, Kind>,
    // None while compiling a declaration-bearing submission with item-local caches.
    pub(crate) specialization_cache: Option<SpecializationCache>,
}

impl PhoxEngine {
    /// Access the source snapshots retained by this engine.
    pub fn source_map(&self) -> &crate::source::SourceMap {
        &self.sources
    }

    /// Inspect the registered implementations.
    pub fn impl_env(&self) -> &ImplEnv {
        &self.impl_env
    }

    /// Inspect the registered Starlet templates.
    pub fn starlet_env(&self) -> &StarletEnv {
        &self.starlet_env
    }

    /// Register source for a caller-managed parse and later AST submission.
    pub fn register_source(&mut self, origin: SourceOrigin, text: Rc<str>)
        -> Result<SourceId, crate::source::SourceIdExhausted>
    {
        self.sources.register(origin, text)
    }

    /// Construct an engine by booting the standard library.
    pub fn new() -> Self {
        Self::boot_real()
    }

    /// Restore an independent engine from the shared regression-test boot fixture.
    #[cfg(feature = "test-fixtures")]
    pub fn with_boot_fixture() -> Self {
        boot_fixture::engine()
    }

    /// Infer a parser-equivalent expression using this engine's environment.
    pub fn infer_expr_scheme(&mut self, ast: &Expr) -> Result<TypeScheme, SubmissionError> {
        let module = self.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let item = Item::expr(ast.clone());
        let (_, scheme) = self.run_items(&module, &mut vec![item])?;
        Ok(scheme)
    }

    /// Parse a source expression and infer its type scheme.
    pub fn check_expr_scheme(&mut self, src: &str) -> Result<TypeScheme, SubmissionError> {
        let module = self.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let mut sources = SubmissionSources::default();
        let result = sources.parse(&mut self.sources, SourceOrigin::Api, src.into(), parse_expr)
            .and_then(|ast| self.submit(&module, Submission::Module(&mut vec![Item::expr(ast)]), &mut sources));
        sources.finish(&mut self.sources, result).map(|(_, scheme)| scheme)
    }

    fn boot_real() -> Self {
        let mut phox = Self::unbooted();
        match phox.boot() {
            Ok(_) => {}
            Err(e) => {
                eprintln!("error occurred during starting up Phox...");
                eprintln!("{}", e);
                std::process::exit(1);
            }
        }
        phox
    }

    fn unbooted() -> Self {
        PhoxEngine {
            sources: crate::source::SourceMap::default(),
            ctx: UnifiedContext::new(),
            roots: RootModules::new(),
            extern_symbol_envs: IndexMap::new(),
            module_symbol_envs: IndexMap::new(),
            module_infer_ctxs: IndexMap::new(),
            starlet_env: StarletEnv::new(),
            impl_env: ImplEnv::new(),
            globals: vm::GlobalEnv::new(),
            discovered_module_items: HashMap::new(),
            declaration_index: DeclarationIndex::default(),
            import_index: ImportIndex::default(),
            starlet_candidates: StarletCandidates::default(),
            inference_overloads: None,
            pending_type_kinds: HashMap::new(),
            specialization_cache: Some(SpecializationCache::new()),
        }
    }

    fn boot(&mut self) -> Result<(), SubmissionError> {
        self.new_core()?;

        self.load_root("prelude")?;

        self.load_root("std")?;

        self.new_root(DEFAULT_USER_ROOT_MODULE_NAME,
                      SourceOrigin::Builtin { name: "user-root imports" },
                      "use ::prelude::*; use ::std::*;".into())?;
        self.import_index.mark_implicit(&Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]));

        Ok(())
    }

    // Bootstrap and register "::core" module.
    fn new_core(&mut self) -> Result<(), SubmissionError> {
        let (file, src) = self.load_root_source("core")?;
        let root = Module::new_root("core");
        let mut sources = SubmissionSources::default();
        let result = bootstrap(self, &root, &mut sources);
        if let Err(error) = sources.finish(&mut self.sources, result) {
            match error.kind() {
                SubmissionErrorKind::Compile(cause) => panic!("fatal error: {cause:?}"),
                _ => panic!("fatal error: {:?}", Error::Message(error.to_string())),
            }
        }
        self.roots.add(root.clone());
        self.run_mod_source(&root, SourceOrigin::File(file), src.into())?;
        Ok(())
    }

    fn load_root_source(&mut self, name: &str) -> Result<(std::path::PathBuf, String), SubmissionError> {
        let result = load_module_src(&Path::absolute(vec![name])).map_err(Into::into);
        SubmissionSources::default().finish(&mut self.sources, result)
    }

    fn load_root(&mut self, name: &str) -> Result<(), SubmissionError> {
        let (file, src) = self.load_root_source(name)?;
        self.new_root(name, SourceOrigin::File(file), src.into())
    }

    fn new_root(&mut self, name: &str, origin: SourceOrigin, src: Rc<str>) -> Result<(), SubmissionError> {
        let root = Module::new_root(name);
        self.roots.add(root.clone());
        self.run_mod_source(&root, origin, src)?;
        Ok(())
    }
}

// -------------------------------------------------------------
/// Parse, infer type scheme, and evaluate of a program.
pub fn eval(src: &str) -> Result<RunOutput, SubmissionError> {
    eval_source(SourceOrigin::Api, src.into())
}

pub type RunOutput = (vm::Term, TypeScheme);

pub fn eval_source(origin: SourceOrigin, text: Rc<str>) -> Result<RunOutput, SubmissionError> {
    PhoxEngine::new().run_source(origin, text)
}

impl PhoxEngine {
    /// Number of retained specializations, for development measurements.
    #[cfg(any(test, feature = "performance-tools"))]
    pub fn specialization_cache_entries(&self) -> usize {
        self.specialization_cache.as_ref().map_or(0, SpecializationCache::len)
    }

    /// Discard specialized expressions. Call this before modifying the public
    /// low-level environments directly. Source compilation handles this itself.
    pub fn clear_specialization_cache(&mut self) {
        if let Some(cache) = &mut self.specialization_cache { cache.clear(); }
    }

    /// Get "extern" SymbolEnv of the module.
    pub fn get_extern_symbol_env(&mut self, module: &RefModule) -> SymbolEnv {
        let path = module.borrow().path();
        self.extern_symbol_envs
            .entry(path)
            .or_insert_with(SymbolEnv::new)
            .clone()
    }
    /// Get top-level SymbolEnv of the module.
    pub fn get_symbol_env(&mut self, module: &RefModule) -> SymbolEnv {
        let path = module.borrow().path();
        self.module_symbol_envs
            .entry(path)
            .or_insert_with(SymbolEnv::new)
            .clone()
    }
    /// Get top-level InferCtx of the module.
    pub fn get_infer_ctx(&mut self, module: &RefModule) -> InferCtx {
        let path = module.borrow().path();
        self.module_infer_ctxs
            .entry(path)
            .or_insert_with(InferCtx::new)
            .clone()
    }
}

pub(crate) enum Submission<'a> {
    Module(&'a mut Vec<Item>),
    Host(Expr),
}

#[derive(Clone, Copy)]
enum PreparedInput {
    Module,
    HostEntry,
}

impl PhoxEngine {
    // Internal phases receive resolved or indexed input from the submission pipeline.
    fn infer_item(&mut self, module: &RefModule, item: &mut Item) -> Result<Type, Error> {
        let icx = &mut self.get_infer_ctx(module);
        let (ty, cs) = infer_item(self, module, icx, item)?;
        item.constraints = cs;
        Ok(ty)
    }

    fn solve_items(&mut self, items: &mut [Item]) -> Result<(), Error> {
        for item in items { solve_item(self, item)?; }
        Ok(())
    }

    fn apply_items(&mut self, module: &RefModule, items: &mut [Item]) -> Result<(), Error> {
        apply_items_cached(self, module, items)
    }

    fn compile_prepared_items(&mut self, module: &RefModule, items: &mut [Item], input: PreparedInput) -> Result<TypeScheme, Error> {
        #[cfg(feature = "debug-log")]
        {
            let mod_path = module.borrow().path();
            let indent = " | ".repeat(mod_path.len() - 1);
            let mod_path = mod_path.pretty();
            // log for debug
            eprintln!("{indent}mod {mod_path}");
        }

        #[cfg(feature = "debug-log")]
        use std::time::Instant;

        #[cfg(feature = "debug-log")]
        let t0 = Instant::now();

        // -------------------------------------------------------------------
        // === resolve, infer, register ===
        let ty = self.infer_module_items(module, items, input)?;

        // -------------------------------------------------------------------
        #[cfg(feature = "debug-log")]
        let t1 = Instant::now();

        // -------------------------------------------------------------------
        // === solve ===
        self.solve_items(items)?;
        self.freeze_overload_items(items)?;

        #[cfg(test)]
        if self.inference_overloads.as_ref().is_some_and(|state|
            state.stop == compilation::CompilationStop::AfterSelection
        ) {
            let icx = &mut self.get_infer_ctx(module);
            return Ok(generalize(&mut self.ctx, icx, &ty));
        }

        // -------------------------------------------------------------------
        #[cfg(feature = "debug-log")]
        let t2 = Instant::now();

        // -------------------------------------------------------------------
        // === apply ===
        self.apply_items(module, items)?;

        // -------------------------------------------------------------------
        #[cfg(feature = "debug-log")]
        let t3 = Instant::now();

        #[cfg(feature = "debug-log")]
        {
            let mod_path = module.borrow().path();
            let indent = " | ".repeat(mod_path.len() - 1);
            let mod_path = mod_path.pretty();
            // log for debug
            eprintln!("{indent} └- {mod_path} ({:?} = {:?} + {:?} + {:?})",
                      t3.duration_since(t0), // total
                      t1.duration_since(t0), //   resolve, infer, register
                      t2.duration_since(t1), //   solve
                      t3.duration_since(t2)  //   apply
            );
        }

        // -------------------------------------------------------------------
        let icx = &mut self.get_infer_ctx(module);
        let sch = generalize(&mut self.ctx, icx, &ty);
        Ok(sch)
    }

    /// Lower (compiled) items into VM code.
    fn lower_items(&mut self, items: &[Item]) -> Result<vm::Code, Error> {
        let mut core = CoreIR::new();
        core.lower(items)?;
        let mut vmir = VMIR::new();
        vmir.lower(&core)?;
        self.globals.extend(vmir.globals);
        Ok(vmir.code)
    }

    /// Evaluate VM code.
    fn eval_code(&mut self, code: &vm::Code) -> Result<vm::Term, vm::RuntimeError> {
        vm::VM::run(&self.globals, code.clone())
    }

    pub(crate) fn run_prepared_items(&mut self, module: &RefModule, items: &mut [Item]) -> Result<(vm::Term, TypeScheme), Error> {
        self.run_prepared(module, items, PreparedInput::Module)
    }

    fn run_prepared(&mut self, module: &RefModule, items: &mut [Item], input: PreparedInput) -> Result<(vm::Term, TypeScheme), Error> {
        let sch = self.compile_prepared_items(module, items, input)?;
        #[cfg(test)]
        if self.inference_overloads.as_ref().is_some_and(|state| state.inspect_only()) {
            return Ok((vm::Term::Val(vm::Value::Unit), sch));
        }
        let code = self.lower_items(items)?;
        let val = self.eval_code(&code)
                      .map_err(|e| Error::Message(format!("runtime error: {e}")))?;
        Ok((val, sch))
    }

    /// Parse, compile and evaluate a source submission.
    pub fn run_mod(&mut self, module: &RefModule, src: &str) -> Result<RunOutput, SubmissionError> {
        self.run_mod_source(module, SourceOrigin::Api, src.into())
    }

    pub fn run_mod_source(&mut self, module: &RefModule, origin: SourceOrigin, text: Rc<str>)
        -> Result<RunOutput, SubmissionError>
    {
        let mut sources = SubmissionSources::default();
        let result = sources.parse(&mut self.sources, origin, text, parse)
            .and_then(|mut items| self.submit(module, Submission::Module(&mut items), &mut sources));
        sources.finish(&mut self.sources, result)
    }

    /// Publish compiled items only after the submission succeeds.
    pub fn run_items(&mut self, module: &RefModule, items: &mut Vec<Item>)
        -> Result<RunOutput, SubmissionError>
    {
        let validity = source_positions::validate(&self.sources).items(items);
        if let Err(span) = validity {
            return SubmissionSources::default().finish(&mut self.sources, Err(SubmissionErrorKind::InvalidSourceSpan(span)));
        }
        self.finish_submission(module, Submission::Module(items), SubmissionSources::default())
    }

    pub(crate) fn finish_submission(
        &mut self, module: &RefModule, input: Submission<'_>, mut sources: SubmissionSources,
    ) -> Result<RunOutput, SubmissionError> {
        let result = self.submit(module, input, &mut sources);
        sources.finish(&mut self.sources, result)
    }

    fn submit(
        &mut self, module: &RefModule, input: Submission<'_>, sources: &mut SubmissionSources,
    ) -> Result<RunOutput, SubmissionErrorKind> {
        let items = match input {
            Submission::Module(items) => items,
            Submission::Host(body) => {
                let mut entry = [validation::prepare_host_entry(body)?];
                return self.with_submission_state(module, false, |engine| {
                    engine.run_prepared(module, &mut entry, PreparedInput::HostEntry)
                }).map_err(Into::into);
            }
        };
        // Discovery can register sources before semantic state is checkpointed.
        self.validate_new_declarations(module, items)?;
        let root_path = module.borrow().path();
        let mut discovered = discovery::discover_module_items(&root_path, items, &mut self.sources, sources)?;
        let mut compiled_items = items.clone();
        validation::analyze_submission(&mut compiled_items, &mut discovered)?;
        let local_cache = compiled_items.iter().any(Self::invalidates_specializations);
        let result = self.with_submission_state(module, local_cache, |engine| {
            let previous_discovered = std::mem::replace(&mut engine.discovered_module_items, discovered);
            let mut previous_imports = None;
            let result = (|| {
                for path in engine.discovered_module_items.keys() {
                    engine.declaration_index.retire_module_tree(path);
                }
                engine.declaration_index.index_source_items(&root_path, &compiled_items);
                for (path, module_items) in &engine.discovered_module_items {
                    engine.declaration_index.index_source_items(path, module_items);
                }
                let mut known_modules = engine.roots.module_paths();
                known_modules.extend(engine.discovered_module_items.keys().cloned());
                known_modules.push(root_path.clone());
                known_modules.sort();
                known_modules.dedup();
                let imports = discovery::build_import_index(
                    &root_path, &compiled_items, &engine.discovered_module_items, &known_modules,
                    &engine.declaration_index, &engine.import_index,
                )?;
                previous_imports = Some(std::mem::replace(&mut engine.import_index, imports));
                // Record kinds before compiling any module, including forward references.
                for (path, source) in std::iter::once((&root_path, &compiled_items))
                    .chain(engine.discovered_module_items.iter())
                {
                    for item in source {
                        if let ItemBody::Decl(Decl::RawType(raw)) = &item.body {
                            let ids = engine.declaration_index.ids_in_namespace(
                                path, DeclarationNamespace::TypeConstructor, &raw.name);
                            if let [id] = ids.as_slice() {
                                engine.pending_type_kinds.insert(
                                    id.clone(), Kind::for_type_parameters(raw.params.len()));
                            }
                        }
                    }
                }
                engine.run_prepared_items(module, &mut compiled_items)
            })();
            engine.discovered_module_items = previous_discovered;
            if result.is_err() {
                if let Some(imports) = previous_imports {
                    engine.import_index = imports;
                }
            }
            result
        });
        if result.is_ok() {
            *items = compiled_items;
        }
        result.map_err(Into::into)
    }

    fn with_submission_state<T>(
        &mut self,
        module: &RefModule,
        local_cache: bool,
        run: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        let snapshot = submission_snapshot::SubmissionSnapshot::capture(self, module);
        // Declaration-changing submissions specialize against item-local caches.
        // Keep the old engine cache available for rollback until commit.
        let mut saved_cache = if local_cache {
            self.specialization_cache.take()
        } else {
            self.specialization_cache.clone()
        };
        let result = if self.inference_overloads.is_none() {
            self.with_compilation_state(run)
        } else {
            let overloads = self.inference_overloads.clone();
            let kinds = self.pending_type_kinds.clone();
            let result = run(self);
            if result.is_err() {
                self.inference_overloads = overloads;
                self.pending_type_kinds = kinds;
            }
            result
        };
        if result.is_err() {
            snapshot.restore(self, module);
            self.specialization_cache = saved_cache;
        } else if local_cache {
            if let Some(cache) = &mut saved_cache {
                cache.clear();
            }
            self.specialization_cache = saved_cache;
        }
        result
    }

    fn validate_new_declarations(&self, module: &RefModule, items: &[Item]) -> Result<(), Error> {
        let path = module.borrow().path();
        for item in items {
            if let ItemBody::Decl(Decl::Mod(ModuleDecl { name, .. })) = &item.body {
                if module.get_submod(name).is_some() {
                    return Err(Error::Message(format!("duplicate module `{}`", path.concat_str(&[name]))));
                }
            }
            if let Some(conflict) = self.declaration_index.existing_conflict(&path, item) {
                return Err(Error::Message(conflict));
            }
        }
        Ok(())
    }

    fn invalidates_specializations(item: &Item) -> bool {
        matches!(item.body, ItemBody::Decl(Decl::Mod(..) | Decl::RawType(_) |
            Decl::NamedType(_) | Decl::Trait(_) | Decl::RawImpl(_) |
            Decl::NamedImpl(_) | Decl::SchImpl(_) | Decl::RawStarlet(_) |
            Decl::NamedStarlet(_) | Decl::SchStarlet(_)))
    }

    pub fn declaration_index(&self) -> &DeclarationIndex {
        &self.declaration_index
    }

    pub fn import_index(&self) -> &ImportIndex {
        &self.import_index
    }

    fn with_compilation_state<T, E>(&mut self, compile: impl FnOnce(&mut Self) -> Result<T, E>) -> Result<T, E> {
        let previous_overloads = self.inference_overloads.replace(Default::default());
        let previous_kinds = std::mem::take(&mut self.pending_type_kinds);
        let result = compile(self);
        self.pending_type_kinds = previous_kinds;
        self.inference_overloads = previous_overloads;
        result
    }

    /// Parse, resolve, infer type scheme, and evaluate a program source code in "::__main__" module.
    pub fn run(&mut self, src: &str) -> Result<RunOutput, SubmissionError> {
        self.run_source(SourceOrigin::Api, src.into())
    }

    pub fn run_source(&mut self, origin: SourceOrigin, text: Rc<str>) -> Result<RunOutput, SubmissionError> {
        let module = self.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        self.run_mod_source(&module, origin, text)
    }
}

// -------------------------------------------------------------
/// Infer the type scheme of an expression with parser-equivalent AST invariants.
/// The input is expected to be untyped and suitable for name resolution.
pub fn infer_expr_scheme(ast: &mut Expr) -> Result<TypeScheme, SubmissionError> {
    PhoxEngine::new().infer_expr_scheme(ast)
}

/// Infer the type of an expression under the same input contract as
/// `infer_expr_scheme`.
pub fn infer_expr_type(ast: &mut Expr) -> Result<Type, SubmissionError> {
    let sch = infer_expr_scheme(ast)?;
    Ok(sch.target)
}

/// Parse and infer type scheme of an expression. (for test)
pub fn check_expr_scheme(src: &str) -> Result<TypeScheme, SubmissionError> {
    PhoxEngine::new().check_expr_scheme(src)
}

/// Parse and infer type of an expression. (for test)
pub fn check_expr_type(src: &str) -> Result<Type, SubmissionError> {
    let sch = check_expr_scheme(src)?;
    Ok(sch.target)
}

#[cfg(test)]
pub(crate) fn test_engine() -> PhoxEngine {
    #[cfg(feature = "test-fixtures")]
    return PhoxEngine::with_boot_fixture();
    #[cfg(not(feature = "test-fixtures"))]
    PhoxEngine::new()
}

#[cfg(test)]
mod compilation_boot_tests {
    use super::*;

    #[cfg(not(feature = "test-fixtures"))]
    #[test]
    fn default_public_api_compiles_modules() {
        let mut engine = PhoxEngine::new();
        for root in ["core", "prelude", "std", DEFAULT_USER_ROOT_MODULE_NAME] {
            assert!(engine.roots.get(root).is_some());
        }
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let (value, ty) = engine.run_mod(&root, "mod child_e6c { let x = 41; }; child_e6c::x").unwrap();
        assert_eq!(value.to_string(), "41");
        assert_eq!(ty.to_string(), "Int");
        assert!(engine.run("unknown_e6c").is_err());
        assert!(engine.inference_overloads.is_none());
        assert_eq!(engine.run("child_e6c::x + 1").unwrap().0.to_string(), "42");
        assert_eq!(eval("1 + 2").unwrap().0.to_string(), "3");
        assert_eq!(check_expr_type("1 + 2").unwrap().to_string(), "Int");
    }

    #[cfg(feature = "test-fixtures")]
    #[test]
    fn regression_fixture_isolates_submissions() {
        let mut first = test_engine();
        let mut second = test_engine();
        first.run("*let fixture_id = \\x. x; let fixture_value = fixture_id 7; 0").unwrap();
        assert_eq!(first.run("fixture_id true").unwrap().0.to_string(), "true");
        assert!(second.run("fixture_value").is_err());
        assert!(first.run("unknown_fixture_name").is_err());
        assert_eq!(first.run("fixture_value").unwrap().0.to_string(), "7");
    }
}

#[cfg(test)]
mod trait_scope_review_tests {
    use super::*;
    use crate::reference_resolution::TypeResolver;

    #[test]
    fn impl_owner_is_visible_alongside_imports_and_shadowed_by_locals() {
        let root = Path::absolute(vec!["__main__"]);
        let items = parse_test::parse(r#"
            mod aa { trait Own a { same : a -> a; }; };
            mod bb { trait Other a { same : a -> a; }; };
            mod bridge { use ::__main__::bb::Other; };
            mod direct { use ::__main__::bb::Other; };
            mod indirect { use ::__main__::bridge::*; };
            mod both { use ::__main__::aa::Own; use ::__main__::bb::Other; };
        "#).unwrap();
        let modules = discovery::discover_module_items(&root, &items, &mut SourceMap::default(), &mut SubmissionSources::default()).unwrap();
        let mut declarations = DeclarationIndex::default();
        declarations.index_source_items(&root, &items);
        for (path, items) in &modules { declarations.index_source_items(path, items); }
        let mut known: Vec<_> = modules.keys().cloned().collect();
        known.push(root.clone());
        let imports = discovery::build_import_index(
            &root, &items, &modules, &known, &declarations, &ImportIndex::default(),
        ).unwrap();

        for (module, expected_count) in [("direct", 2), ("indirect", 2), ("both", 2)] {
            let module = root.concat_str(&[module]);
            for (source, shadow) in [
                (r"impl ::__main__::aa::Own a { same = \x. same x; };", false),
                (r"impl ::__main__::aa::Own a { same = \same. same; };", true),
            ] {
                let items = parse_test::parse(source).unwrap();
                let ItemBody::Decl(Decl::RawImpl(raw)) = &items[0].body else { panic!() };
                let mut ctx = TypeContext::new();
                let mut resolver = TypeResolver::new(&declarations, &imports, &module, &mut ctx);
                let implementation = resolver.resolve_impl(raw).unwrap();
                let ExprBody::Abs(_, body) = &implementation.members[0].expr.body else { panic!() };
                if shadow {
                    assert!(matches!(&body.body, ExprBody::Var(NameOccurrence { value: Symbol::Local(name), .. }) if name == "same"));
                } else {
                    let ExprBody::App(function, _) = &body.body else { panic!() };
                    let ExprBody::Var(NameOccurrence { value: Symbol::WithCandidates { declarations: ids, .. }, .. }) = &function.body else { panic!() };
                    assert_eq!(ids.len(), expected_count);
                    assert!(ids.iter().any(|id| id.module == root.concat_str(&["aa"])));
                    assert!(ids.iter().any(|id| id.module == root.concat_str(&["bb"])));
                }
            }
        }
    }

}

#[cfg(test)]
pub(crate) mod parse_test {
    use super::*;

    pub(crate) fn offsets(span: Option<crate::source::SourceSpan>) -> (usize, usize) {
        let range = span.expect("expected source position").range();
        (range.start(), range.end())
    }

    pub(crate) fn parse(source: &str) -> Result<Program, ParseSourceError> {
        let mut map = SourceMap::default();
        let id = map.register(SourceOrigin::Api, source.into()).unwrap();
        super::parse(&map, id)
    }

    pub(crate) fn parse_in(engine: &mut PhoxEngine, source: &str) -> Result<Program, ParseSourceError> {
        let id = engine.register_source(SourceOrigin::Api, source.into()).unwrap();
        super::parse(engine.source_map(), id)
    }
}
