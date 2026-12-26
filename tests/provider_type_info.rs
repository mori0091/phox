use phox::api::{
    DeclarationId, DeclarationNamespace as Ns, ProviderTypeError, ProviderTypeInfo,
};
use phox::module::Path;
use phox::reference_resolution::{lookup_path, ReferenceLookup};
use phox::typesys::Kind;

#[test]
fn imported_types_are_read_from_the_final_provider() {
    let mut engine = test_support::engine();
    engine
        .run(
            r#"
        mod e2_origin {
            type E2Box a = E2Wrap a;
            let e2_number = 42;
            trait E2Trait a { e2_member : a -> a; };
        };
        mod e2_facade {
            use ::__main__::e2_origin::E2Box as RenamedBox;
            use ::__main__::e2_origin::E2Wrap as RenamedWrap;
            use ::__main__::e2_origin::e2_number as renamed_number;
        };
        use e2_facade::RenamedBox as LocalBox;
        use e2_facade::RenamedWrap as LocalWrap;
        use e2_facade::renamed_number as local_number;
        0
    "#,
        )
        .unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let origin = root.concat_str(&["e2_origin"]);
    let old_number = engine
        .declaration_index()
        .ids_in_namespace(&origin, Ns::Value, "e2_number")[0]
        .clone();
    for (alias, namespace, original) in [
        ("LocalBox", Ns::TypeConstructor, "E2Box"),
        ("LocalWrap", Ns::ValueConstructor, "E2Wrap"),
        ("local_number", Ns::Value, "e2_number"),
    ] {
        let ReferenceLookup::Declaration(id) = lookup_path(
            engine.declaration_index(),
            engine.import_index(),
            &root,
            &Path::relative(vec![alias]),
            namespace,
        ) else {
            panic!("expected a provider for {alias}")
        };
        assert_eq!(id.module, origin);
        let declaration = engine.declaration_index().get(&id).unwrap();
        assert_eq!(declaration.name, original);
        let info = engine.provider_type_info(&id).unwrap();
        let context = engine.module_infer_ctxs.get(&origin).unwrap();
        match info {
            ProviderTypeInfo::Kind(kind) => {
                assert_eq!(namespace, Ns::TypeConstructor);
                assert_eq!(kind, Kind::Fun(Box::new(Kind::Type), Box::new(Kind::Type)));
                assert_eq!(Some(kind), context.get_kind(&declaration.symbol));
            }
            ProviderTypeInfo::Scheme(scheme) => {
                assert_ne!(namespace, Ns::TypeConstructor);
                assert_eq!(Some(scheme), context.get_type_scheme(&declaration.symbol));
            }
        }
    }
    let trait_id = engine
        .declaration_index()
        .ids_in_namespace(&origin, Ns::Trait, "E2Trait")[0]
        .clone();
    assert_eq!(
        engine.provider_type_info(&trait_id),
        Err(ProviderTypeError::UnsupportedNamespace(Ns::Trait))
    );
    let missing = DeclarationId {
        module: root,
        occurrence: usize::MAX,
    };
    assert_eq!(
        engine.provider_type_info(&missing),
        Err(ProviderTypeError::UnknownDeclaration(missing))
    );

    // A replaced module's old ID must not read the new symbol's scheme.
    engine
        .run("mod e2_origin { let e2_number = true; }; 0")
        .unwrap();
    assert_eq!(
        engine.provider_type_info(&old_number),
        Err(ProviderTypeError::InactiveDeclaration(old_number))
    );
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
