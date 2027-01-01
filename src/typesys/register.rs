use crate::api::{source_positions, PhoxEngine};
use crate::syntax::ast::*;
use crate::module::*;
use super::*;

/// Register a resolved item after checking all retained source positions.
pub fn register_item(
    phox: &mut PhoxEngine,
    module: &RefModule,
    item: &mut Item,
) -> Result<(), Error> {
    source_positions::validate(phox.source_map()).items(std::slice::from_ref(item))
        .map_err(Error::InvalidSourceSpan)?;
    match &item.body {
        ItemBody::Decl(decl) => {
            register_validated_decl(phox, module, decl)
        }
        ItemBody::Stmt(_stmt) => {
            Ok(())
        }
        ItemBody::Expr(_expr) => {
            Ok(())
        }
    }
}

/// Register a resolved declaration after checking all retained source positions.
pub fn register_decl(
    phox: &mut PhoxEngine,
    module: &RefModule,
    decl: &mut Decl,
) -> Result<(), Error> {
    source_positions::validate(phox.source_map()).decl(decl)
        .map_err(Error::InvalidSourceSpan)?;
    register_validated_decl(phox, module, decl)
}

fn register_validated_decl(
    phox: &mut PhoxEngine,
    module: &RefModule,
    decl: &Decl,
) -> Result<(), Error> {
    match decl {
        Decl::Mod(_) |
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

#[cfg(all(test, feature = "test-fixtures"))]
mod tests {
    use super::*;
    use crate::api::{parse_expr, PhoxEngine, DEFAULT_USER_ROOT_MODULE_NAME};
    use crate::source::{SourceMap, SourceOrigin, Span};

    #[test]
    fn low_level_registration_rejects_foreign_template_positions_atomically() {
        let mut engine = PhoxEngine::with_boot_fixture();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        engine.run(r"
            trait Boundary a { boundary : a; };
            *let boundary_cached = \x. x;
        ").unwrap();
        engine.run("boundary_cached 42").unwrap();

        let mut foreign = SourceMap::default();
        let foreign_id = foreign.register(SourceOrigin::Api, "42".into()).unwrap();
        let foreign_expr = parse_expr(&foreign, foreign_id).unwrap();
        let foreign_span = foreign_expr.span.unwrap();
        let local_id = engine.register_source(SourceOrigin::Api, "42".into()).unwrap();
        let empty = engine.source_map().span(local_id, Span::new(0, 0).unwrap());
        let head = ResolvedTraitHead {
            span: empty,
            name_span: empty,
            head: TraitHead {
                name: Symbol::Unique(root.borrow().path().concat_str(&["Boundary"])),
                params: vec![Type::int()],
            },
            arg_spans: vec![empty],
        };
        let mut member = TypedImplMember::new(Symbol::trait_member("boundary"), foreign_expr.clone(), Type::int());
        member.name_span = empty;
        let mut implementation = TypedImpl { head, members: vec![member] };
        let mut starlet = TypedStarlet {
            name: Symbol::Unique(root.borrow().path().concat_str(&["boundary_input"])),
            name_span: empty,
            expr: foreign_expr,
            ty: Type::int(),
        };
        let scope = root.borrow().path();
        let index = engine.declaration_index().declarations_in(&scope).to_vec();
        let ctx = engine.get_infer_ctx(&root).clone_inner();
        let impls = engine.impl_env.iter().cloned().collect::<Vec<_>>();
        let starlets = engine.starlet_env.iter().cloned().collect::<Vec<_>>();
        let cached = engine.specialization_cache_entries();
        assert!(cached > 0);

        let mut wrong_head = implementation.clone();
        wrong_head.members[0].expr = Expr::int(42);
        wrong_head.head.arg_spans[0] = Some(foreign_span);
        let mut wrong_name = starlet.clone();
        wrong_name.expr = Expr::int(42);
        wrong_name.name_span = Some(foreign_span);
        let invalid = [
            Decl::SchImpl(Scheme::mono(implementation.clone())),
            Decl::SchImpl(Scheme::mono(wrong_head)),
            Decl::SchStarlet(Scheme::mono(starlet.clone())),
            Decl::SchStarlet(Scheme::mono(wrong_name)),
        ];
        for mut decl in invalid {
            let err = register_decl(&mut engine, &root, &mut decl).unwrap_err();
            assert_eq!(err, Error::InvalidSourceSpan(foreign_span));
        }
        let mut item = Item::expr(Expr::int(42));
        item.span = Some(foreign_span);
        assert_eq!(
            register_item(&mut engine, &root, &mut item),
            Err(Error::InvalidSourceSpan(foreign_span))
        );
        assert_eq!(engine.impl_env.iter().cloned().collect::<Vec<_>>(), impls);
        assert_eq!(engine.starlet_env.iter().cloned().collect::<Vec<_>>(), starlets);
        assert_eq!(engine.declaration_index().declarations_in(&scope), index);
        let current = engine.get_infer_ctx(&root).clone_inner();
        assert_eq!(current.kind_env, ctx.kind_env);
        assert_eq!(current.type_env, ctx.type_env);
        assert_eq!(current.trait_member_env, ctx.trait_member_env);
        assert_eq!(engine.specialization_cache_entries(), cached);
        assert_eq!(engine.source_map().slice(foreign_span), None);

        // The same declarations are accepted with registered spans and no spans.
        let local_expr = parse_expr(engine.source_map(), local_id).unwrap();
        implementation.members[0].expr = local_expr.clone();
        starlet.expr = local_expr;
        starlet.name_span = None;
        register_decl(&mut engine, &root, &mut Decl::SchImpl(Scheme::mono(implementation))).unwrap();
        register_item(&mut engine, &root, &mut Item::decl(Decl::SchStarlet(Scheme::mono(starlet)))).unwrap();
    }
}
