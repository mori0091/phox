use super::*;

// -------------------------------------------------------------
// === pat ===
pub fn resolve_pat(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbol_env: &mut SymbolEnv,
    pat: &mut Pat,
) -> Result<(), Error> {
    if let Some(name) = pat.repeated_binding() {
        return Err(Error::DuplicatePatternBinding(name));
    }
    resolve_pattern_parts(phox, module, symbol_env, pat)
}

fn resolve_pattern_parts(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbol_env: &mut SymbolEnv,
    pat: &mut Pat,
) -> Result<(), Error> {
    match pat {
        Pat::Wildcard | Pat::Lit(_) => Ok(()),
        Pat::Var(symbol) => {
            if symbol_env.is_local() {
                if let Symbol::Unresolved(path) = symbol {
                    let name = path.to_string();
                    let sym = Symbol::local(&name);
                    symbol_env.insert(path.clone(), sym.clone());
                    *symbol = sym;
                    return Ok(())
                }
            }
            resolve_symbol(phox, module, symbol_env, symbol)
        }
        Pat::Con(symbol, args) => {
            resolve_symbol(phox, module, symbol_env, symbol)?;
            for p in args.iter_mut() {
                resolve_pattern_parts(phox, module, symbol_env, p)?;
            }
            Ok(())
        }
        Pat::Tuple(ps) => {
            for p in ps.iter_mut() {
                resolve_pattern_parts(phox, module, symbol_env, p)?;
            }
            Ok(())
        }
        Pat::Record(fields) => {
            for (_, p) in fields.iter_mut() {
                resolve_pattern_parts(phox, module, symbol_env, p)?;
            }
            Ok(())
        }
        Pat::Array(ps, rest) => {
            for p in ps.iter_mut() {
                resolve_pattern_parts(phox, module, symbol_env, p)?;
            }
            if let Some(PatRest::Named(s)) = rest {
                resolve_symbol(phox, module, symbol_env, s)?;
            }
            Ok(())
        }
    }
}
