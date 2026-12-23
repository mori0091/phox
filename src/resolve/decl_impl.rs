use super::*;

// -------------------------------------------------------------
// === impl ===
pub fn resolve_decl_impl(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbol_env: &mut SymbolEnv,
    raw: &RawImpl,
) -> Result<NamedImpl, Error> {
    let mut param_map = TyParMap::new();
    let head = resolve_impl_head(phox, module, symbol_env, &mut param_map, &raw.head())?;
    let (arity, expected) = legacy_trait_signature(phox, module, &head.name)
        .ok_or_else(|| Error::UnknownTrait(head.name.clone()))?;
    raw.validate_signature(arity, &expected).map_err(|reason| match reason {
        ImplValidationError::Arity { expected, actual } => Error::TraitArityMismatch {
            trait_name: head.name.clone(), expected, actual,
        },
        ImplValidationError::UnknownMember(name) => Error::UnknownTraitMember(name),
        reason => Error::InvalidImpl { trait_name: head.name.clone(), reason },
    })?;
    if let Some(existing) = phox.impl_env.conflicting_head(&head, &phox.ctx) {
        return Err(Error::OverlappingImpl { it: head, existing });
    }

    let mut members = Vec::new();
    for RawImplMember {name, expr} in raw.members.iter() {
        let sym = Symbol::trait_member(name);
        let mut expr = expr.as_ref().clone();
        resolve_expr(phox, module, symbol_env, &mut param_map, &mut expr)?;
        members.push((sym, expr));
    };

    Ok(NamedImpl { head, members })
}

// Legacy resolve_item can also be used independently of source discovery.
// Read the signature recorded when the trait was declared.
fn legacy_trait_signature(
    phox: &mut PhoxEngine,
    module: &RefModule,
    name: &Symbol,
) -> Option<(usize, Vec<String>)> {
    let Symbol::Unique(path) = name else { return None };
    let (provider, Some(member_path)) = path.resolve(module, &phox.roots)? else { return None };
    if member_path.len() != 1 { return None; }
    let provider = provider.borrow();
    let key = member_path.to_string();
    let members = provider.trait_members.get(&key)?.clone();
    let arity = *provider.trait_arities.get(&key)?;
    Some((arity, members))
}

// -------------------------------------------------------------
// === impl head ===
/// \NOTE:
/// - To resolve the head of an `impl` declaration:
///   You must pass an empty `param_map`.
///   This function updates it, and it is used by the caller.
/// - When resolving a trait record expression like `@{T a}`:
///   You must pass an empty or non-empty `param_map` initialized within the context.
///   This function updates it, and it is used by the caller and shared throughout the context.
pub fn resolve_impl_head(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbol_env: &mut SymbolEnv,
    param_map: &mut TyParMap,
    raw: &RawTraitHead,
) -> Result<TraitHead, Error> {
    let mut symbol = raw.name.clone();
    resolve_symbol(phox, module, symbol_env, &mut symbol)?;
    let mut params = Vec::new();
    for t in raw.params.iter() {
        let ty = resolve_raw_type(phox, module, symbol_env, t, param_map)?;
        params.push(ty);
    }
    Ok(TraitHead { name: symbol, params })
}
