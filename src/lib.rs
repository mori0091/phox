pub mod api;
pub mod syntax;
pub mod source;
pub mod typesys;
pub mod repl;
pub mod reference_resolution;

use lalrpop_util::lalrpop_mod;
lalrpop_mod!(pub(crate) grammar); // grammar.lalrpop を読み込む

pub mod module;
pub mod error;

pub mod runtime;
pub mod coreir;
pub mod vmir;
pub mod vm;

pub mod collection;
