use std::collections::BTreeSet;

use super::*;
use crate::reference_resolution::NamedTrait;

/// Register an already resolved trait. Both resolution paths use the same
/// head variables and member scheme construction.
pub(crate) fn register_named_trait(phox: &mut PhoxEngine, module: &RefModule, named: &NamedTrait) {
    let vars: Vec<_> = named.params.iter().copied().map(Var::Ty).collect();
    let head = TraitHead {
        name: named.name.clone(),
        params: named.params.iter().copied().map(Type::Var).collect(),
    };
    let Symbol::Unique(path) = &named.name else { unreachable!() };
    let name = path.last().unwrap().to_string();
    {
        let mut module = module.borrow_mut();
        module.trait_arities.insert(name.clone(), named.params.len());
        module.trait_members.insert(name, named.members.iter().map(|(s, _)| s.to_string()).collect());
    }
    let icx = &mut phox.get_infer_ctx(module);
    for (symbol, ty) in &named.members {
        let Symbol::Method(name) = symbol else { unreachable!() };
        // Member-local polymorphic variables are quantified together with
        // the head, but remain independent between member declarations.
        let mut member_vars: indexmap::IndexSet<Var> = vars.iter().copied().collect();
        ty.free_vars(&mut phox.ctx, &mut member_vars);
        let scheme = TypeScheme {
            vars: member_vars.into_iter().collect(),
            constraints: ConstraintSet { primary: Some(Box::new(head.clone())), requires: BTreeSet::new() },
            target: ty.clone(),
        };
        icx.put_trait_member_scheme(Symbol::trait_member(name), SchemeTemplate::new(scheme));
    }
}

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
    register_named_trait(phox, module, &NamedTrait { name, params, members });
    Ok(())
}
