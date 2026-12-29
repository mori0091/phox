use crate::error::Error;

mod module;
pub use module::{Module, ModuleExt, RefModule};
#[cfg(feature = "test-fixtures")]
pub(crate) use module::ModuleSnapshot;

mod rootmodules;
pub use rootmodules::RootModules;

mod dependency;
pub use dependency::ModuleGraph;

mod path;
pub use path::{PathComponent, Path};

mod path_glob;
pub use path_glob::{ImportAlias, PathGlob, PathGlobLeaf, PathGlobNode, PathGlobNodeBody};

mod symbol;
pub use symbol::{DeclarationId, Symbol};

mod symbol_env;
pub use symbol_env::SymbolEnv;
