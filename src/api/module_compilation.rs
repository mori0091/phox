use super::*;

pub(crate) fn register_import(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbol_env: &mut SymbolEnv,
    pathglob: &PathGlob,
) -> Result<(), Error> {
    for (alias, path) in pathglob.flatten().iter() {
        match path.resolve(module, &phox.roots) {
            None => {
                return Err(Error::UnknownPath(path.clone()))
            }
            Some((m, None)) => {
                let p = m.borrow().path();
                module.borrow_mut().add_alias(&alias, &p)?;
            }
            Some((m, Some(rem))) => {
                if rem.len() > 1 {
                    return Err(Error::UnknownPath(rem.clone()))
                }
                match rem.first().unwrap() {
                    PathComponent::Wildcard => {
                        let other_symbol_env = phox.get_symbol_env(&m);
                        for (p, _sym) in other_symbol_env.clone_map().iter() {
                            let elem = p.first().cloned().unwrap(); // PathComponent::Name(name)
                            let alias = &elem.to_string();
                            let path = &m.borrow().path().concat(&[elem]);
                            module.borrow_mut().add_alias(alias, path)?;
                            register_import_symbol(phox, module, symbol_env, alias)?;
                        }
                        for (alias, p) in m.borrow().using.iter() {
                            let path = &m.borrow().path().concat_path(p);
                            module.borrow_mut().add_alias(&alias, path)?;
                            register_import_symbol(phox, module, symbol_env, &alias)?;
                        }
                    }
                    PathComponent::Name(name) => {
                        let other_symbol_env = phox.get_symbol_env(&m);
                        if let Some(_sym) = other_symbol_env.get(&rem) {
                            let path = &m.borrow().path().concat_path(&rem); // normalize to absolute path
                            module.borrow_mut().add_alias(&alias, path)?;
                            register_import_symbol(phox, module, symbol_env, &alias)?;
                        }
                        else if let Some(p) = m.borrow().using.get(name) {
                            let path = &m.borrow().path().concat_path(p);
                            module.borrow_mut().add_alias(&alias, path)?;
                            register_import_symbol(phox, module, symbol_env, &alias)?;
                        }
                        else {
                            return Err(Error::UnknownPath(rem.clone()))
                        }
                    }
                }
            }
        }
    }
    Ok(())
}

// Register the symbol and its exported type information after add_alias.
// Existing local bindings take precedence, as in the original import path.
fn register_import_symbol(
    phox: &mut PhoxEngine,
    module: &RefModule,
    symbols: &SymbolEnv,
    name: &str,
) -> Result<(), Error> {
    let relative = Path::relative(vec![name]);
    if symbols.get(&relative).is_none() {
        let target = module.borrow().resolve_alias(&relative)
            .expect("import alias was just registered");
        register_import_target(phox, module, target)?;
    }
    Ok(())
}

/// Execute a module declaration in source order. Child items use the active
/// compilation path through run_items, including for discovered file modules.
pub(crate) fn compile_module(
    phox: &mut PhoxEngine,
    module: &RefModule,
    name: &str,
    children: &mut Option<Vec<Item>>,
) -> Result<(), Error> {
    let sub = module.add_submod(name);
    if is_prelude_required_by(&sub) {
        register_synthetic_use(phox, &sub, "use ::prelude::*;")?;
    }
    let mut items = if let Some(items) = phox.take_discovered_module_items(&sub.borrow().path()) {
        items
    } else if let Some(items) = children {
        items.clone()
    } else {
        let (file, src) = loader::load_module_src(&sub.borrow().path())?;
        parse(&src).map_err(|e| Error::Message(format!("parse error `{}` {:?}", file.display(), e)))?
    };
    phox.run_items(&sub, &mut items)?;
    register_synthetic_use(phox, module, &format!("use {name};"))?;
    *children = Some(items);
    Ok(())
}

fn register_synthetic_use(phox: &mut PhoxEngine, module: &RefModule, source: &str) -> Result<(), Error> {
    for item in parse(source).unwrap() {
        if let ItemBody::Decl(Decl::Use(glob)) = item.body {
            let mut symbols = phox.get_symbol_env(module);
            register_import(phox, module, &mut symbols, &glob)?;
        }
    }
    Ok(())
}

fn is_prelude_required_by(module: &RefModule) -> bool {
    !matches!(module.borrow().path().first(), Some(PathComponent::Name(name)) if name == "core" || name == "prelude")
}


/// Transfer the metadata of a known provider into the importing module.
pub(crate) fn register_external_provider(
    phox: &mut PhoxEngine,
    module: &RefModule,
    provider: &RefModule,
    rem: &Path,
    target_sym: Symbol,
    path: Path,
) -> Option<Symbol> {
    let extern_sym = target_sym.clone();

    // is Starlet (`*let`) ?
    if phox.starlet_env.is_starlet(&target_sym) {
        phox.get_extern_symbol_env(module).insert(path, extern_sym.clone());
        return Some(extern_sym)
    }

    // is Data constructor or Variable ?
    if let Some(ty_sch) = phox.get_infer_ctx(provider).get_type_scheme(&target_sym) {
        phox.get_infer_ctx(module).put_type_scheme(extern_sym.clone(), ty_sch);
        phox.get_extern_symbol_env(module).insert(path, extern_sym.clone());
        return Some(extern_sym)
    }

    // is Trait name ?
    if let Some(xs) = provider.borrow().trait_members.get(&rem.to_string()) {
        module.borrow_mut().trait_members.insert(rem.to_string(), xs.clone());
        for member_name in xs.iter() {
            let member_sym = Symbol::trait_member(member_name);
            if let Some(member_schemes) = phox.get_infer_ctx(provider).get_trait_member_schemes(&member_sym) {
                phox.get_infer_ctx(module).extend_trait_member_schemes(&member_sym, member_schemes);
            }
            // \TODO import `impl_member_env`
        }

        phox.get_extern_symbol_env(module).insert(path, extern_sym.clone());
        return Some(extern_sym)
    }

    // is Type constructor ?
    if let Some(k) = phox.get_infer_ctx(provider).get_kind(&target_sym) {
        phox.get_infer_ctx(module).put_kind(extern_sym.clone(), k.clone());

        phox.get_extern_symbol_env(module).insert(path, extern_sym.clone());
        return Some(extern_sym)
    }
    None
}

// Follow an import target through registered module aliases. This only
// materializes import bindings and their metadata; expression lookup uses
// ReferenceResolution.
fn register_import_target(phox: &mut PhoxEngine, module: &RefModule, path: Path) -> Result<Symbol, Error> {
    if let Some(symbol) = phox.get_extern_symbol_env(module).get(&path) {
        return Ok(symbol);
    }
    match path.resolve(module, &phox.roots) {
        Some((provider, None)) => Ok(Symbol::Unique(provider.borrow().path())),
        Some((provider, Some(rem))) if rem.len() == 1 => {
            if let Some(symbol) = phox.get_symbol_env(&provider).get(&rem) {
                if let Some(symbol) = register_external_provider(
                    phox, module, &provider, &rem, symbol, path.clone(),
                ) {
                    return Ok(symbol);
                }
            } else if let Some(alias) = provider.borrow().using.get(&rem.to_string()).cloned() {
                let target = provider.borrow().path().concat_path(&alias);
                let symbol = register_import_target(phox, module, target)?;
                phox.get_extern_symbol_env(module).insert(path.clone(), symbol.clone());
                return Ok(symbol);
            }
            Err(Error::UnknownPath(path))
        }
        _ => Err(Error::UnknownPath(path)),
    }
}
