use phox::api::{DeclarationNamespace as Ns};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{resolve_expression, TypeParameters, TypeResolver};
use phox::syntax::ast::{ExprBody, RawTraitHead, NameOccurrence, RawType, RawTypeBody};
use phox::typesys::{Kind, Type, TypeContext};

#[test]
fn ordinary_declarations_use_existing_type_environment_symbols() {
    let mut engine = test_support::engine();
    engine
        .run("type Boxed a = WrapBox a; let boxed = WrapBox 1; trait EchoBox a { echo : a -> a; };")
        .unwrap();
    let module = engine.roots.get("__main__").unwrap();
    let path = Path::absolute(vec!["__main__"]);
    let context = engine.get_infer_ctx(&module);
    let declarations = engine.declaration_index();
    let imports = engine.import_index();

    for (name, namespace) in [
        ("Boxed", Ns::TypeConstructor),
        ("WrapBox", Ns::ValueConstructor),
        ("boxed", Ns::Value),
    ] {
        let entries = declarations.lookup(&path, namespace, name);
        assert_eq!(entries.len(), 1);
        let symbol = &entries[0].symbol;
        assert_eq!(symbol, &Symbol::Unique(path.concat_str(&[name])));
        match namespace {
            Ns::TypeConstructor => assert!(context.get_kind(symbol).is_some()),
            _ => assert!(context.get_type_scheme(symbol).is_some()),
        }
    }

    let expr =
        resolve_expression(declarations, imports, &path, &test_support::parse_expr("boxed").unwrap()).unwrap();
    let ExprBody::Var(symbol) = expr.body else {
        panic!("expected a variable reference");
    };
    assert!(context.get_type_scheme(&symbol.value).is_some());

    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(declarations, imports, &path, &mut types);
    let mut params = TypeParameters::new();

    // The constructor reference resolves to the key used by the existing
    // type environment.
    let constructor = resolve_expression(
        declarations,
        imports,
        &path,
        &test_support::parse_expr("WrapBox").unwrap(),
    )
    .unwrap();
    let constructor_symbol = match constructor.body {
        ExprBody::Var(symbol) | ExprBody::Con(symbol, _) => symbol.value,
        _ => panic!("expected a constructor reference"),
    };
    assert_eq!(
        constructor_symbol,
        Symbol::Unique(path.concat_str(&["WrapBox"]))
    );
    assert!(context.get_type_scheme(&constructor_symbol).is_some());

    let resolved = resolver
        .resolve_type(&test_support::parse_type("Boxed Int").unwrap(), &mut params)
        .unwrap();
    let Type::App(function, argument) = resolved else {
        panic!("expected type application")
    };
    let (Type::Con(head), Type::Con(arg)) = (function.as_ref_type(), argument.as_ref_type()) else {
        panic!("expected type constructors")
    };
    assert_eq!(head, &Symbol::Unique(path.concat_str(&["Boxed"])));
    let Some(Kind::Fun(input, output)) = context.get_kind(head) else {
        panic!("expected a unary type constructor kind");
    };
    assert_eq!(context.get_kind(arg), Some(*input));
    assert_eq!(*output, Kind::Type);

    let trait_head = resolver
        .resolve_head(
            &RawTraitHead::new(Symbol::unresolved("EchoBox"), vec![RawType::new(RawTypeBody::ConName(NameOccurrence::new(Symbol::unresolved("Int"))))]),
            &mut params,
        )
        .unwrap();
    assert_eq!(
        trait_head.head.name,
        Symbol::Unique(path.concat_str(&["EchoBox"]))
    );
    // Traits are registered by name in the module; member schemes carry
    // the canonical trait head in their primary constraint.
    assert_eq!(
        module.borrow().trait_members.get("EchoBox"),
        Some(&vec!["echo".to_owned()])
    );
    let schemes = context
        .get_trait_member_schemes(&Symbol::trait_member("echo"))
        .unwrap();
    assert!(schemes.iter().any(|scheme| {
        scheme
            .scheme_ref()
            .constraints
            .primary
            .as_ref()
            .is_some_and(|head| head.name == trait_head.head.name)
    }));

    // A type and its constructor may share a name. Their canonical symbol
    // is shared, while kind and value schemes live in separate environments.
    engine.run("type SameBox a = SameBox a;").unwrap();
    engine.run("let another = SameBox true;").unwrap();
    let context = engine.get_infer_ctx(&module);
    let declarations = engine.declaration_index();
    let type_decl = declarations.lookup(&path, Ns::TypeConstructor, "SameBox");
    let value_decl = declarations.lookup(&path, Ns::ValueConstructor, "SameBox");
    assert_eq!(type_decl.len(), 1);
    assert_eq!(value_decl.len(), 1);
    assert_eq!(type_decl[0].symbol, value_decl[0].symbol);
    assert_eq!(
        context.get_kind(&type_decl[0].symbol),
        Some(Kind::Fun(Box::new(Kind::Type), Box::new(Kind::Type)))
    );
    assert!(context.get_type_scheme(&value_decl[0].symbol).is_some());
    assert!(context.get_type_scheme(&symbol.value).is_some());
    let constructor = resolve_expression(
        declarations,
        engine.import_index(),
        &path,
        &test_support::parse_expr("SameBox").unwrap(),
    )
    .unwrap();
    let (ExprBody::Con(constructor_symbol, _) | ExprBody::Var(constructor_symbol)) =
        constructor.body
    else {
        panic!("expected a constructor")
    };
    let mut resolver = TypeResolver::new(declarations, engine.import_index(), &path, &mut types);
    let ty = resolver
        .resolve_type(&test_support::parse_type("SameBox").unwrap(), &mut TypeParameters::new())
        .unwrap();
    let Type::Con(type_symbol) = ty else {
        panic!("expected a type constructor")
    };
    assert_eq!(type_symbol, constructor_symbol.value);
    assert!(context.get_kind(&type_symbol).is_some());
    assert!(context.get_type_scheme(&constructor_symbol.value).is_some());
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
