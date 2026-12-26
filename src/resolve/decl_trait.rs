use super::*;

pub fn resolve_decl_trait(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbol_env: &mut SymbolEnv,
    raw: &RawTrait,
) -> Result<(), Error> {
    let parameters = raw.missing_parameters();
    if !parameters.is_empty() {
        return Err(Error::UnusedTraitParameters { trait_name: raw.name.clone(), parameters });
    }
    let name = make_symbol(phox, module, symbol_env, &raw.name)?;
    let mut params = Vec::new();
    let mut param_map = TyParMap::new();
    for p in &raw.params {
        let id = phox.ctx.ty.fresh_var_id();
        params.push(id);
        param_map.insert(p.clone(), id);
    }
    let mut members = Vec::new();
    for member in &raw.members {
        let ty = resolve_raw_type(phox, module, symbol_env, &member.ty, &mut param_map.clone())?;
        members.push((Symbol::Method(member.name.clone()), ty));
    }
    crate::typesys::register_named_trait(phox, module, &crate::reference_resolution::NamedTrait { name, params, members });
    Ok(())
}
