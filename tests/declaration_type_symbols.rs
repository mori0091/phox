use phox::api::{parse_expr, parse_type, DeclarationNamespace as Ns, PhoxEngine};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{resolve_expression, TypeParameters, TypeResolver};
use phox::syntax::ast::{ExprBody, RawTraitHead, RawType};
use phox::typesys::{Kind, Type, TypeContext};

#[test]
fn ordinary_declarations_use_existing_type_environment_symbols() {
    let mut engine = PhoxEngine::new();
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
        resolve_expression(declarations, imports, &path, &parse_expr("boxed").unwrap()).unwrap();
    let ExprBody::Var(symbol) = expr.body else {
        panic!("expected a variable reference");
    };
    assert!(context.get_type_scheme(&symbol).is_some());

    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(declarations, imports, &path, &mut types);
    let mut params = TypeParameters::new();

    // The constructor reference resolves to the key used by the existing
    // type environment.
    let constructor = resolve_expression(
        declarations,
        imports,
        &path,
        &parse_expr("WrapBox").unwrap(),
    )
    .unwrap();
    let constructor_symbol = match constructor.body {
        ExprBody::Var(symbol) | ExprBody::Con(symbol, _) => symbol,
        _ => panic!("expected a constructor reference"),
    };
    assert_eq!(
        constructor_symbol,
        Symbol::Unique(path.concat_str(&["WrapBox"]))
    );
    assert!(context.get_type_scheme(&constructor_symbol).is_some());

    let resolved = resolver
        .resolve_type(&parse_type("Boxed Int").unwrap(), &mut params)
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
            &RawTraitHead {
                name: Symbol::unresolved("EchoBox"),
                params: vec![RawType::ConName(Symbol::unresolved("Int"))],
            },
            &mut params,
        )
        .unwrap();
    assert_eq!(
        trait_head.name,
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
            .is_some_and(|head| head.name == trait_head.name)
    }));
}
