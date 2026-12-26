use std::collections::HashMap;

use indexmap::IndexMap;
use lalrpop_util::ParseError;

use crate::grammar::*;

use crate::error::Error;
use crate::syntax::ast::*;
use crate::syntax::lexer::*;
use crate::syntax::token::*;

use crate::module::*;
use crate::resolve::*;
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
mod indexed_compilation;
pub(crate) mod module_compilation;
#[cfg(feature = "indexed-regression")]
mod indexed_regression;
#[cfg(test)]
mod shadow_tests;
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

#[cfg_attr(feature = "indexed-regression", derive(Clone))]
pub struct SpecializedCache {
    cache: HashMap<String, ExprBody>,
}

impl SpecializedCache {
    pub fn new() -> Self {
        Self { cache: HashMap::new() }
    }

    pub fn make_key(name: &Symbol, ty: &Type) -> String {
        format!("{} : {}", name.qual(), ty.qual())
    }

    pub fn query(&self, key: &String) -> Option<&ExprBody> {
        self.cache.get(key)
    }

    pub fn register(&mut self, key: String, expr: ExprBody) {
        self.cache.insert(key, expr);
    }
}

pub struct PhoxEngine {
    pub ctx: UnifiedContext,
    pub roots: RootModules,
    pub extern_symbol_envs: IndexMap<Path, SymbolEnv>, // extern symbol table for each modules
    pub module_symbol_envs: IndexMap<Path, SymbolEnv>, // local symbol table for each modules
    pub module_infer_ctxs: IndexMap<Path, InferCtx>,   // kind_env, type_env, and trait_member_env for each modules
    pub starlet_env: StarletEnv,                      // starlet_env ; the set of `SchemeTeamplate<TypedStarlet>`s for each defined `*let`.
    pub impl_env: ImplEnv,                            // impl_env ; the set of `SchemeTeamplate<TypedImpl>`s for each defined `impl`.
    pub globals: vm::GlobalEnv,
    pub cache: SpecializedCache,
    pub(crate) discovered_module_items: HashMap<Path, Vec<Item>>,
    declaration_index: DeclarationIndex,
    import_index: ImportIndex,
    indexed_resolution: bool,
    indexed_starlet_candidates: StarletCandidates,
    indexed_overloads: Option<indexed_compilation::IndexedOverloads>,
    indexed_type_kinds: HashMap<DeclarationId, Kind>,
    #[cfg(any(test, feature = "indexed-regression"))]
    indexed_compilations: Vec<Path>,
}

impl PhoxEngine {
    pub fn new() -> Self {
        Self::new_with_mode(true)
    }

    /// Explicit legacy boot for comparison and migration checks.
    pub fn new_legacy() -> Self {
        Self::new_with_mode(false)
    }

    /// Perform a real boot for the release performance probe, without fixtures.
    #[cfg(feature = "performance-probe")]
    pub fn new_uncached_for_performance(indexed: bool) -> Self {
        Self::boot_with_mode(indexed)
    }

    fn new_with_mode(indexed: bool) -> Self {
        #[cfg(feature = "indexed-regression")]
        return indexed_regression::engine(indexed);
        #[cfg(not(feature = "indexed-regression"))]
        Self::boot_with_mode(indexed)
    }

    fn boot_with_mode(indexed: bool) -> Self {
        let mut phox = Self::unbooted();
        phox.indexed_resolution = indexed;

        match phox.boot() {
            Ok(_) => {}
            Err(e) => {
                eprintln!("error occurred during starting up Phox...");
                eprintln!("{}", e);
                std::process::exit(1);
            }
        }
        #[cfg(feature = "indexed-regression")]
        if indexed {
            for root in ["core", "prelude", "std", DEFAULT_USER_ROOT_MODULE_NAME] {
                assert!(phox.indexed_compilations.contains(&Path::absolute(vec![root])),
                    "root {root} did not use indexed compilation");
            }
        }
        phox
    }

    fn unbooted() -> Self {
        PhoxEngine {
            ctx: UnifiedContext::new(),
            roots: RootModules::new(),
            extern_symbol_envs: IndexMap::new(),
            module_symbol_envs: IndexMap::new(),
            module_infer_ctxs: IndexMap::new(),
            starlet_env: StarletEnv::new(),
            impl_env: ImplEnv::new(),
            globals: vm::GlobalEnv::new(),
            cache: SpecializedCache::new(),
            discovered_module_items: HashMap::new(),
            declaration_index: DeclarationIndex::default(),
            import_index: ImportIndex::default(),
            indexed_resolution: false,
            indexed_starlet_candidates: StarletCandidates::default(),
            indexed_overloads: None,
            indexed_type_kinds: HashMap::new(),
            #[cfg(any(test, feature = "indexed-regression"))]
            indexed_compilations: Vec::new(),
        }
    }

    fn boot(&mut self) -> Result<(), Error> {
        self.new_core()?;

        let (_file, src) = load_module_src(&Path::absolute(vec!["prelude"]))?;
        self.new_root("prelude", &src)?;

        let (_file, src) = load_module_src(&Path::absolute(vec!["std"]))?;
        self.new_root("std", &src)?;

        // self.new_root(DEFAULT_USER_ROOT_MODULE_NAME, "use ::prelude::*;")?;
        self.new_root(DEFAULT_USER_ROOT_MODULE_NAME,
                      "use ::prelude::*; use ::std::*;")?;
        self.import_index.mark_implicit(&Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]));

        Ok(())
    }

    // Bootstrap and register "::core" module.
    fn new_core(&mut self) -> Result<(), Error> {
        let (_file, src) = &load_module_src(&Path::absolute(vec!["core"]))?;
        let root = Module::new_root("core");
        bootstrap(self, &root).expect("fatal error");
        self.roots.add(root.clone());
        self.run_mod(&root, src)?;
        Ok(())
    }

    // Create and register new root module.
    fn new_root(&mut self, name: &str, src: &str) -> Result<(), Error> {
        let root = Module::new_root(name);
        self.roots.add(root.clone());
        self.run_mod(&root, src)?;
        Ok(())
    }
}

// -------------------------------------------------------------
/// Parse list of items.
pub fn parse_items(src: &str) -> Result<Vec<Item>, ParseError<usize, Token, LexicalError>> {
    let mut lexer = Lexer::new(src);
    ItemListParser::new().parse(&mut lexer)
}

/// Parse a program.
pub fn parse(src: &str) -> Result<Program, ParseError<usize, Token, LexicalError>> {
    parse_items(src)
}

/// Parse, infer type scheme, and evaluate of a program.
pub fn eval(src: &str) -> Result<(vm::Term, TypeScheme), Error> {
    let mut phox = PhoxEngine::new();
    phox.run(src)
}

impl PhoxEngine {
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

impl PhoxEngine {
    /// Resolve an item.
    pub fn resolve_item(&mut self, module: &RefModule, item: &mut Item) -> Result<(), Error> {
        let symbol_env = &mut self.get_symbol_env(module);
        let param_map = &mut IndexMap::new();
        resolve_item(self, module, symbol_env, param_map, item)
    }

    /// Infer type scheme of an item.
    pub fn infer_item(&mut self, module: &RefModule, item: &mut Item) -> Result<Type, Error> {
        let icx = &mut self.get_infer_ctx(module);
        let (ty, cs) = infer_item(self, module, icx, item)?;
        item.constraints = cs;
        Ok(ty)
    }

    pub fn apply_item(&mut self, module: &RefModule, item: &mut Item) -> Result<(), Error> {
        apply_trait_impls_item(self, module, item)
    }

    // ---------------------------------------------------------

    /// Infer type scheme for each items.
    pub fn infer_items(&mut self, module: &RefModule, items: &mut Vec<Item>) -> Result<Type, Error> {
        validate_module_declarations(&module.borrow().path(), items)
            .map_err(|conflict| Error::Message(conflict.to_string()))?;
        if self.indexed_resolution {
            return self.infer_indexed_items(module, items);
        }
        // Capture occurrence identity before the legacy resolver changes the AST.
        // This metadata is only used by subsequent indexed submissions.
        let starlet_ids = match self.source_starlet_ids(module, items) {
            Ok(ids) => Some(ids),
            Err(error) => {
                self.indexed_starlet_candidates.note_registration_error(error.to_string());
                None
            }
        };
        let mut last = None;
        for (position, item) in items.iter_mut().enumerate() {
            self.resolve_item(module, item)?;

            let ty = self
                .infer_item(module, item)
                .map_err(|e| Error::Message(format!("infer error: {e}")))?;
            if let Some(id) = starlet_ids.as_ref().and_then(|ids| ids[position].as_ref()) {
                // Legacy compilation does not depend on indexed metadata.
                if let Err(error) = self.record_starlet_template(id, item) {
                    self.indexed_starlet_candidates.note_registration_error(error.to_string());
                }
            }
            last = Some(ty);

            register_item(self, module, item)?;
        }
        last.ok_or_else(|| Error::Message(format!("program contained no item")))
    }

    pub fn solve_items(&mut self, _module: &RefModule, items: &mut Vec<Item>) -> Result<(), Error> {
        for item in items {
            solve_item(self, item)?;
        }
        Ok(())
    }

    pub fn apply_items(&mut self, module: &RefModule, items: &mut Vec<Item>) -> Result<(), Error> {
        for item in items {
            self.apply_item(module, item)?;
        }
        Ok(())
    }

    /// Resolve and infer type scheme for each items.
    pub fn compile_items(&mut self, module: &RefModule, items: &mut Vec<Item>) -> Result<TypeScheme, Error> {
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
        let ty = self.infer_items(module, items)?;

        // -------------------------------------------------------------------
        #[cfg(feature = "debug-log")]
        let t1 = Instant::now();

        // -------------------------------------------------------------------
        // === solve ===
        self.solve_items(module, items)?;
        self.freeze_overload_items(items)?;

        #[cfg(test)]
        if self.indexed_overloads.as_ref().is_some_and(|state| state.inspect_only()) {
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
    pub fn lower_items(&mut self, items: &mut Vec<Item>) -> Result<vm::Code, Error> {
        let mut core = CoreIR::new();
        core.lower(items)?;
        let mut vmir = VMIR::new();
        vmir.lower(&core)?;
        self.globals.extend(vmir.globals);
        Ok(vmir.code)
    }

    /// Evaluate VM code.
    pub fn eval_code(&mut self, code: &vm::Code) -> Result<vm::Term, vm::RuntimeError> {
        vm::VM::run(&self.globals, code.clone())
    }

    /// Resolve and infer type scheme for each items, then evaluate them.
    pub fn run_items(&mut self, module: &RefModule, items: &mut Vec<Item>) -> Result<(vm::Term, TypeScheme), Error> {
        let sch = self.compile_items(module, items)?;
        #[cfg(test)]
        if self.indexed_overloads.as_ref().is_some_and(|state| state.inspect_only()) {
            return Ok((vm::Term::Val(vm::Value::Unit), sch));
        }
        let code = self.lower_items(items)?;
        let val = self.eval_code(&code)
                      .map_err(|e| Error::Message(format!("runtime error: {e}")))?;
        Ok((val, sch))
    }

    /// Parse, resolve, infer type scheme, and evaluate a program source code.
    pub fn run_mod(&mut self, module: &RefModule, src: &str) -> Result<(vm::Term, TypeScheme), Error> {
        if self.indexed_resolution && self.indexed_overloads.is_none() {
            return self.with_indexed_resolution(|engine| engine.run_mod_inner(module, src));
        }
        self.run_mod_inner(module, src)
    }

    fn run_mod_inner(&mut self, module: &RefModule, src: &str) -> Result<(vm::Term, TypeScheme), Error> {
        let mut items = parse(src)
            .map_err(|e| Error::Message(format!("parse error: {e:?}")))?;
        let root_path = module.borrow().path();
        self.discovered_module_items = discovery::discover_module_items(&root_path, &items)?;
        for path in self.discovered_module_items.keys() {
            self.declaration_index.retire_module_tree(path);
        }
        self.declaration_index.index_source_items(&root_path, &items);
        for (path, module_items) in &self.discovered_module_items {
            self.declaration_index.index_source_items(path, module_items);
        }
        let mut known_modules = self.roots.module_paths();
        known_modules.extend(self.discovered_module_items.keys().cloned());
        known_modules.push(root_path.clone());
        known_modules.sort();
        known_modules.dedup();
        self.import_index = discovery::build_import_index(
            &root_path,
            &items,
            &self.discovered_module_items,
            &known_modules,
            &self.declaration_index,
            &self.import_index,
        )?;
        if self.indexed_resolution {
            // Type constructor kinds depend only on the declaration's parameter
            // count. Record this input's occurrences before any module runs so
            // a forward reference cannot read an older REPL kind by symbol.
            for (path, source) in std::iter::once((&root_path, &items))
                .chain(self.discovered_module_items.iter())
            {
                for item in source {
                    if let ItemBody::Decl(Decl::RawType(raw)) = &item.body {
                        let ids = self.declaration_index.ids_in_namespace(
                            path, DeclarationNamespace::TypeConstructor, &raw.name);
                        if let [id] = ids.as_slice() {
                            self.indexed_type_kinds.insert(
                                id.clone(), Kind::for_type_parameters(raw.params.len()));
                        }
                    }
                }
            }
        }
        let result = self.run_items(module, &mut items);
        self.discovered_module_items.clear();
        result
    }

    pub(crate) fn take_discovered_module_items(&mut self, path: &Path) -> Option<Vec<Item>> {
        self.discovered_module_items.remove(path)
    }

    pub fn declaration_index(&self) -> &DeclarationIndex {
        &self.declaration_index
    }

    pub fn import_index(&self) -> &ImportIndex {
        &self.import_index
    }

    /// Return indexed candidates for a global reference in `module`.
    /// Local bindings remain the responsibility of lexical scope resolution.
    /// Keeping every candidate lets the resolver retain existing ambiguity
    /// behavior instead of imposing a selection rule during indexing.
    pub fn indexed_reference_candidates(&self, module: &Path, path: &Path) -> Vec<&Declaration> {
        if let Path::Relative(parts) = path {
            if let [PathComponent::Name(name)] = parts.as_slice() {
                let imported =
                    self.import_index
                        .imported_declarations(module, name, &self.declaration_index);
                if !imported.is_empty() {
                    return imported;
                }
                return self
                    .declaration_index
                    .ids_named(module, name)
                    .iter()
                    .filter_map(|id| self.declaration_index.get(id))
                    .collect();
            }
        }

        let canonical = self
            .import_index
            .expand_module_alias_prefix(module, path)
            .unwrap_or_else(|| module.concat_path(path));
        self.declaration_index.at_path(&canonical)
    }

    /// Compile with indexed resolution for one submission.
    pub fn run_with_indexed_resolution(&mut self, src: &str) -> Result<(vm::Term, TypeScheme), Error> {
        self.with_indexed_resolution(|engine| engine.run(src))
    }

    /// Compile one submission with the legacy resolver for comparison.
    pub fn run_with_legacy_resolution(&mut self, src: &str) -> Result<(vm::Term, TypeScheme), Error> {
        let previous = std::mem::replace(&mut self.indexed_resolution, false);
        let result = self.run(src);
        self.indexed_resolution = previous;
        result
    }

    fn with_indexed_resolution<T>(&mut self, compile: impl FnOnce(&mut Self) -> Result<T, Error>) -> Result<T, Error> {
        let previous = self.indexed_resolution;
        let previous_overloads = self.indexed_overloads.replace(Default::default());
        let previous_kinds = std::mem::take(&mut self.indexed_type_kinds);
        self.indexed_resolution = true;
        let result = compile(self);
        self.indexed_type_kinds = previous_kinds;
        self.indexed_overloads = previous_overloads;
        self.indexed_resolution = previous;
        result
    }

    /// Parse, resolve, infer type scheme, and evaluate a program source code in "::__main__" module.
    pub fn run(&mut self, src: &str) -> Result<(vm::Term, TypeScheme), Error> {
        let module = self.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        self.run_mod(&module, src)
    }
}

// -------------------------------------------------------------
/// Parse an expression. (for test)
pub fn parse_expr(src: &str) -> Result<Expr, Error> {
    let mut lexer = Lexer::new(src);
    ExprParser::new()
        .parse(&mut lexer)
        .map_err(|e| Error::Message(format!("parse error: {e:?}")))
}

/// Parse a type signature.
pub fn parse_type(src: &str) -> Result<RawType, Error> {
    let mut lexer = Lexer::new(src);
    TypeParser::new()
        .parse(&mut lexer)
        .map_err(|e| Error::Message(format!("parse error: {e:?}")))
}

// -------------------------------------------------------------
/// Infer type scheme of Expr AST. (for test)
pub fn infer_expr_scheme(ast: &mut Expr) -> Result<TypeScheme, Error> {
    let mut phox = PhoxEngine::new();
    let module = phox.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let item = Item::expr(ast.clone());
    let run = |engine: &mut PhoxEngine| engine.run_items(&module, &mut vec![item]);
    let (_val, sch) = if phox.indexed_resolution {
        phox.with_indexed_resolution(run)?
    } else {
        run(&mut phox)?
    };
    Ok(sch)
}

/// Infer type of Expr AST. (for test)
pub fn infer_expr_type(ast: &mut Expr) -> Result<Type, Error> {
    let sch = infer_expr_scheme(ast)?;
    Ok(sch.target)
}

/// Parse and infer type scheme of an expression. (for test)
pub fn check_expr_scheme(src: &str) -> Result<TypeScheme, Error> {
    let mut ast = parse_expr(src)?;
    infer_expr_scheme(&mut ast)
}

/// Parse and infer type of an expression. (for test)
pub fn check_expr_type(src: &str) -> Result<Type, Error> {
    let sch = check_expr_scheme(src)?;
    Ok(sch.target)
}

#[cfg(test)]
mod indexed_boot_tests {
    use super::*;

    #[test]
    fn default_public_api_uses_indexed_compilation() {
        let mut engine = PhoxEngine::new();
        for path in [
            vec!["core"], vec!["prelude"], vec!["std"],
            vec![DEFAULT_USER_ROOT_MODULE_NAME], vec!["core", "parser", "text_parser"],
        ] {
            let path = Path::absolute(path);
            assert!(engine.indexed_compilations.contains(&path), "{path}");
        }
        assert!(engine.indexed_resolution);
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let child = root.borrow().path().concat_str(&["default_child_e5d"]);
        let (value, ty) = engine.run_mod(
            &root, "mod default_child_e5d { let x = 41; }; default_child_e5d::x"
        ).unwrap();
        assert_eq!(value.to_string(), "41");
        assert_eq!(ty.to_string(), "Int");
        assert!(engine.indexed_compilations.contains(&child));
        assert!(engine.run("unknown_default_e5d").is_err());
        assert!(engine.indexed_overloads.is_none());
        assert_eq!(engine.run("default_child_e5d::x").unwrap().0.to_string(), "41");
        let count = engine.indexed_compilations.len();
        assert_eq!(engine.run_with_legacy_resolution("default_child_e5d::x").unwrap().0.to_string(), "41");
        assert_eq!(engine.indexed_compilations.len(), count);
        assert!(engine.indexed_resolution);
        assert_eq!(engine.run("default_child_e5d::x + 1").unwrap().0.to_string(), "42");
        assert!(engine.indexed_compilations.len() > count);

        assert_eq!(eval("1 + 2").unwrap().0.to_string(), "3");
        assert_eq!(check_expr_type("1 + 2").unwrap().to_string(), "Int");
    }

    #[cfg(feature = "indexed-regression")]
    #[test]
    fn regression_fixture_isolates_submissions_and_switches_modes() {
        let mut first = PhoxEngine::new();
        let mut second = PhoxEngine::new();
        let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
        let count = first.indexed_compilations.len();
        first.run("*let fixture_id = \\x. x; let fixture_value = fixture_id 7; 0").unwrap();
        assert!(first.indexed_compilations[count..].contains(&root));
        assert_eq!(first.run("fixture_id true").unwrap().0.to_string(), "true");
        assert!(second.run("fixture_value").is_err());
        assert!(first.run("unknown_fixture_name").is_err());
        assert_eq!(first.run("fixture_value").unwrap().0.to_string(), "7");
        let count = first.indexed_compilations.len();
        assert_eq!(first.run_with_legacy_resolution("fixture_value").unwrap().0.to_string(), "7");
        assert_eq!(first.indexed_compilations.len(), count);
        assert_eq!(first.run("fixture_id 8").unwrap().0.to_string(), "8");
    }

    #[test]
    fn indexed_boot_and_entry_points() {
        let mut engine = PhoxEngine::unbooted();
        engine.indexed_resolution = true;
        engine.boot().expect("indexed boot");
        for root in ["core", "prelude", "std", DEFAULT_USER_ROOT_MODULE_NAME] {
            assert!(engine.indexed_compilations.contains(&Path::absolute(vec![root])),
                    "root {root} did not use indexed compilation");
        }
        assert!(engine.indexed_overloads.is_none());

        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let child_path = root.borrow().path().concat_str(&["e5a_child"]);
        let (indexed, indexed_ty) = engine.run_mod(&root, "mod e5a_child { let x = 41; }; e5a_child::x").unwrap();
        assert_eq!(indexed.to_string(), "41");
        assert!(engine.indexed_compilations.contains(&child_path));
        assert!(engine.indexed_overloads.is_none());

        let error = engine.run_mod(&root, "let bad_e5a = unknown_e5a; 0");
        assert!(error.is_err());
        assert!(engine.indexed_overloads.is_none());
        assert!(engine.indexed_type_kinds.is_empty());

        engine.indexed_resolution = false;
        let count = engine.indexed_compilations.len();
        let (legacy, legacy_ty) = engine.run("e5a_child::x").unwrap();
        assert_eq!(legacy.to_string(), indexed.to_string());
        assert_eq!(legacy_ty.to_string(), indexed_ty.to_string());
        assert_eq!(engine.indexed_compilations.len(), count);
        assert!(engine.indexed_overloads.is_none());
    }

    #[test]
    fn indexed_entry_points_after_legacy_boot() {
        let mut engine = PhoxEngine::new_legacy();
        assert!(!engine.indexed_resolution);
        let (value, _) = engine.run_with_indexed_resolution(
            "mod e5a_child { let x = 41; }; e5a_child::x"
        ).unwrap();
        assert_eq!(value.to_string(), "41");
        let child = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME, "e5a_child"]);
        assert!(engine.indexed_compilations.contains(&child));
        assert!(engine.indexed_overloads.is_none());
        assert!(engine.run_with_indexed_resolution("unknown_e5a").is_err());
        assert!(!engine.indexed_resolution);
        assert!(engine.indexed_overloads.is_none());
        let (legacy, _) = engine.run("e5a_child::x").unwrap();
        assert_eq!(legacy.to_string(), "41");

        engine.run_with_indexed_resolution(r#"
            trait HigherE5 a { higher_e5 : a -> b -> b; };
            impl HigherE5 Int { higher_e5 = \x. \y. y; };
            0
        "#).unwrap();
        let root = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
        let ids = engine.declaration_index.ids_in_namespace(
            &root, DeclarationNamespace::TraitMember, "higher_e5",
        );
        let head = TraitHead {
            name: Symbol::Unique(root.concat_str(&["HigherE5"])),
            params: vec![Type::int()],
        };
        for local_type in [Type::bool_(), Type::int()] {
            let expected = Type::fun(Type::int(), Type::fun(local_type.clone(), local_type));
            let expression = engine.apply_indexed_reference(&ids, Some(&head), &expected).unwrap();
            assert_eq!(expression.ty.unwrap().repr(&mut engine.ctx), expected);
        }
    }
}

#[cfg(test)]
mod trait_scope_review_tests {
    use super::*;
    use crate::reference_resolution::TypeResolver;

    #[test]
    fn impl_owner_is_visible_alongside_imports_and_shadowed_by_locals() {
        let root = Path::absolute(vec!["__main__"]);
        let items = parse_items(r#"
            mod aa { trait Own a { same : a -> a; }; };
            mod bb { trait Other a { same : a -> a; }; };
            mod bridge { use ::__main__::bb::Other; };
            mod direct { use ::__main__::bb::Other; };
            mod indirect { use ::__main__::bridge::*; };
            mod both { use ::__main__::aa::Own; use ::__main__::bb::Other; };
        "#).unwrap();
        let modules = discovery::discover_module_items(&root, &items).unwrap();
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
                let items = parse_items(source).unwrap();
                let ItemBody::Decl(Decl::RawImpl(raw)) = &items[0].body else { panic!() };
                let mut ctx = TypeContext::new();
                let mut resolver = TypeResolver::new(&declarations, &imports, &module, &mut ctx);
                let implementation = resolver.resolve_impl(raw).unwrap();
                let ExprBody::Abs(_, body) = &implementation.members[0].1.body else { panic!() };
                if shadow {
                    assert!(matches!(&body.body, ExprBody::Var(Symbol::Local(name)) if name == "same"));
                } else {
                    let ExprBody::App(function, _) = &body.body else { panic!() };
                    let ExprBody::Var(Symbol::WithCandidates { declarations: ids, .. }) = &function.body else { panic!() };
                    assert_eq!(ids.len(), expected_count);
                    assert!(ids.iter().any(|id| id.module == root.concat_str(&["aa"])));
                    assert!(ids.iter().any(|id| id.module == root.concat_str(&["bb"])));
                }
            }
        }
    }

}
