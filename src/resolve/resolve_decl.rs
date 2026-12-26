use super::*;

// -------------------------------------------------------------
// === decl ===
pub fn resolve_decl(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbol_env: &mut SymbolEnv,
    decl: &mut Decl,
) -> Result<(), Error> {
    match decl {
        Decl::Mod(name, opt_items) => crate::api::module_compilation::compile_module(phox, module, name, opt_items),
        Decl::Use(pathglob) => crate::api::module_compilation::register_import(phox, module, symbol_env, pathglob),

        Decl::RawType(raw) => {
            let named = resolve_decl_type_def(phox, module, symbol_env, raw)?;
            *decl = Decl::NamedType(named);
            Ok(())
        }
        Decl::NamedType(_) => {
            Ok(())
        }

        Decl::Trait(raw) => {
            resolve_decl_trait(phox, module, symbol_env, raw)
        }

        Decl::RawImpl(raw) => {
            let named = resolve_decl_impl(phox, module, symbol_env, raw)?;
            *decl = Decl::NamedImpl(named);
            Ok(())
        }
        Decl::NamedImpl(_named) => {
            Ok(())
        }
        Decl::SchImpl(_) => {
            Ok(())
        }

        Decl::RawStarlet(raw) => {
            let named = resolve_decl_starlet(phox, module, symbol_env, raw)?;
            *decl = Decl::NamedStarlet(named);
            Ok(())
        }
        Decl::NamedStarlet(_named) => {
            Ok(())
        }
        Decl::SchStarlet(_) => {
            Ok(())
        }
    }
}
