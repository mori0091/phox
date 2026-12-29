use crate::api::PhoxEngine;
use crate::syntax::ast::*;
use crate::module::*;
use super::*;

pub fn register_item(
    phox: &mut PhoxEngine,
    module: &RefModule,
    item: &mut Item,
) -> Result<(), Error> {
    match &mut item.body {
        ItemBody::Decl(decl) => {
            register_decl(phox, module, decl)
        }
        ItemBody::Stmt(_stmt) => {
            Ok(())
        }
        ItemBody::Expr(_expr) => {
            Ok(())
        }
    }
}

pub fn register_decl(
    phox: &mut PhoxEngine,
    module: &RefModule,
    decl: &mut Decl,
) -> Result<(), Error> {
    match decl {
        Decl::Mod(_, _) |
        Decl::Use(_)    |
        Decl::Trait(_) => {
            Ok(())
        }

        Decl::RawType(_) => {
            unreachable!();
        }
        Decl::NamedType(named) => {
            let icx = &mut phox.get_infer_ctx(module);

            // kind を構築
            let kind = Kind::for_type_parameters(named.params.len());
            icx.put_kind(named.name.clone(), kind);

            // 各コンストラクタの型スキームを登録
            let params: Vec<_> = named.params.iter().map(|param| param.id).collect();
            for v in named.variants.iter() {
                // Type scheme of the data constructor `v`.
                icx.put_type_scheme(
                    v.name(),
                    v.as_scheme(&named.name, &params)
                );
            }

            Ok(())
        }

        Decl::RawImpl(_) => {
            unreachable!();
        }
        Decl::NamedImpl(_) => {
            unreachable!();
        }
        Decl::SchImpl(scheme) => {
            if let Some(existing) = phox.impl_env.conflicting_head(&scheme.target.head.head, &phox.ctx) {
                return Err(Error::OverlappingImpl { it: scheme.target.head.head.clone(), existing });
            }
            let sch_tmpl = SchemeTemplate::new(scheme.clone());
            if !phox.impl_env.insert(sch_tmpl.clone()) {
                let it = sch_tmpl.scheme_ref().target.head.head.clone();
                return Err(Error::ConflictImpl { it });
            }
            Ok(())
        }

        Decl::RawStarlet(_) => {
            unreachable!();
        }
        Decl::NamedStarlet(_) => {
            unreachable!();
        }
        Decl::SchStarlet(scheme) => {
            let sch_tmpl = SchemeTemplate::new(scheme.clone());
            if !phox.starlet_env.insert(sch_tmpl.clone()) {
                let it = sch_tmpl.scheme_ref().clone();
                return Err(Error::ConflictStarlet { it });
            }
            Ok(())
        }
    }
}

use std::collections::BTreeSet;
use crate::reference_resolution::NamedTrait;

/// Register an already resolved trait. Both resolution paths use the same
/// head variables and member scheme construction.
pub(crate) fn register_named_trait(phox: &mut PhoxEngine, module: &RefModule, named: &NamedTrait) {
    let vars: Vec<_> = named.params.iter().map(|param| Var::Ty(param.id)).collect();
    let head = TraitHead {
        name: named.name.clone(),
        params: named.params.iter().map(|param| Type::Var(param.id)).collect(),
    };
    let Symbol::Unique(path) = &named.name else { unreachable!() };
    let name = path.last().unwrap().to_string();
    {
        let mut module = module.borrow_mut();
        module.trait_arities.insert(name.clone(), named.params.len());
        module.trait_members.insert(name, named.members.iter().map(|member| member.name.to_string()).collect());
    }
    let icx = &mut phox.get_infer_ctx(module);
    for member in &named.members {
        let ty = &member.ty;
        let Symbol::Method(name) = &member.name else { unreachable!() };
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
