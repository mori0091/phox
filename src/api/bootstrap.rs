use crate::api::*;
use crate::reference_resolution::TypeResolver;
use crate::runtime::*;

pub(super) fn bootstrap(phox: &mut PhoxEngine, module: &RefModule, sources: &mut SubmissionSources) -> Result<(), SubmissionErrorKind> {
    add_primitive_type(phox, module, "()")?;
    add_primitive_type(phox, module, "Bool")?;
    add_primitive_type(phox, module, "Int")?;
    add_primitive_type(phox, module, "u8")?;
    add_primitive_type(phox, module, "u16")?;
    add_primitive_type(phox, module, "u32")?;
    add_primitive_type(phox, module, "u64")?;
    add_primitive_tycon1(phox, module, "@[]")?;
    add_primitive_tycon1(phox, module, "Str")?;

    for b in ALL_BUILTINS {
        add_builtin(phox, module, b, sources)?;
    }

    Ok(())
}

fn add_primitive_tycon1(phox: &mut PhoxEngine, module: &RefModule, name: &str) -> Result<(), Error> {
    let symbol = register_bootstrap_symbol(phox, module, name, DeclarationNamespace::TypeConstructor);
    phox.get_infer_ctx(module).put_kind(symbol, Kind::Fun(Box::new(Kind::Type), Box::new(Kind::Type)));
    Ok(())
}

fn add_primitive_type(phox: &mut PhoxEngine, module: &RefModule, name: &str) -> Result<(), Error> {
    let symbol = register_bootstrap_symbol(phox, module, name, DeclarationNamespace::TypeConstructor);
    phox.get_infer_ctx(module).put_kind(symbol, Kind::Type);
    Ok(())
}

fn add_builtin(phox: &mut PhoxEngine, module: &RefModule, b: &Builtin, sources: &mut SubmissionSources) -> Result<(), SubmissionErrorKind> {
    let (name, _arity, sig) = b.signature();
    let ty = {
        let raw_ty = sources.parse(&mut phox.sources, SourceOrigin::Builtin { name }, sig.into(), parse_type_signature)?;
        let path = module.borrow().path();
        let mut resolver = TypeResolver::new(
            &phox.declaration_index, &phox.import_index, &path, &mut phox.ctx.ty,
        );
        resolver.resolve_type(&raw_ty, &mut Default::default())
            .map_err(|error| Error::Message(format!("invalid builtin signature `{name}`: {error:?}")))?
    };
    let symbol = register_bootstrap_symbol(phox, module, name, DeclarationNamespace::Value);
    let icx = &mut phox.get_infer_ctx(module);
    let sch = generalize(&mut phox.ctx, icx, &ty);
    icx.put_type_scheme(symbol, sch);
    Ok(())
}

// Bootstrap declarations have no source AST or imports. Register their known
// canonical names directly before resolving builtin signatures against the index.
fn register_bootstrap_symbol(
    phox: &mut PhoxEngine,
    module: &RefModule,
    name: &str,
    namespace: DeclarationNamespace,
) -> Symbol {
    let path = module.borrow().path();
    let symbol = Symbol::Unique(path.concat_str(&[name]));
    phox.get_symbol_env(module).insert(Path::relative(vec![name]), symbol.clone());
    phox.declaration_index.register_bootstrap(&path, name, namespace);
    symbol
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn builtins_use_core_schemes_without_local_imports() {
        let mut engine = PhoxEngine::unbooted();
        let core = Module::new_root("core");
        bootstrap(&mut engine, &core, &mut SubmissionSources::default()).unwrap();
        engine.roots.add(core.clone());
        let other = Module::new_root("other");
        let mut other_ctx = engine.get_infer_ctx(&other);

        for builtin in ALL_BUILTINS {
            let symbol = Symbol::Unique(Path::absolute(vec!["core", builtin.name()]));
            let ids = engine.declaration_index.ids_in_namespace(
                &core.borrow().path(), DeclarationNamespace::Value, builtin.name(),
            );
            assert_eq!(ids.len(), 1);
            let scheme = engine.get_infer_ctx(&core).get_type_scheme(&symbol).unwrap();
            let (_, expected) = scheme.instantiate(&mut engine.ctx);
            let mut expr = Expr::builtin(builtin.clone());
            let (actual, constraints) = infer_expr(&mut engine, &other, &mut other_ctx, &mut expr).unwrap();
            assert!(constraints.is_empty());
            engine.ctx.ty.unify(&actual, &expected).unwrap();
            assert!(engine.get_symbol_env(&other).get(&Path::relative(vec![builtin.name()])).is_none());
        }
    }
}
