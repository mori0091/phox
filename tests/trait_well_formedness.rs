use phox::api::{SubmissionError, SubmissionErrorKind};
use phox::api::{parse_items};
use phox::error::Error;
use phox::module::{Path, Symbol};
use phox::reference_resolution::{ResolutionError, TypeResolver};
use phox::syntax::ast::{Decl, ItemBody, NameOccurrence, RawTrait, RawTraitMember, RawType, RawTypeBody, RawTypeField, RawTypeParam};
use phox::typesys::TypeContext;

fn raw_trait(source: &str) -> RawTrait {
    let items = parse_items(source).unwrap();
    let ItemBody::Decl(Decl::Trait(raw)) = &items[0].body else {
        panic!("expected trait")
    };
    raw.clone()
}

#[test]
fn parameters_may_be_distributed_across_members_and_nested_types() {
    let a = || RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into())));
    let b = || RawType::new(RawTypeBody::VarName(NameOccurrence::new("b".into())));
    let c = || RawType::new(RawTypeBody::VarName(NameOccurrence::new("c".into())));
    let raw = RawTrait {
        name: "Nested".into(),
        name_span: (0, 0),
        params: ["a", "b", "c"].map(|name| RawTypeParam::new(name.into())).into(),
        members: vec![
            RawTraitMember::new(
                "first".into(), Box::new(RawType::new(RawTypeBody::Fun(
                    Box::new(RawType::new(RawTypeBody::App(
                        Box::new(RawType::new(RawTypeBody::ConName(NameOccurrence::new(Symbol::Local("Box".into()))))),
                        Box::new(a()),
                    ))),
                    Box::new(RawType::new(RawTypeBody::Array(Box::new(b())))),
                ))),
            ),
            RawTraitMember::new(
                "second".into(), Box::new(RawType::new(RawTypeBody::Record(vec![RawTypeField::new(
                    "field".into(),
                    RawType::new(RawTypeBody::Tuple(vec![c()])),
                )]))),
            ),
        ],
    };
    assert!(raw.missing_parameters().is_empty());
    let mut missing = raw;
    missing.params.extend(["d", "e"].map(|name| RawTypeParam::new(name.into())));
    assert_eq!(missing.missing_parameters(), ["d", "e"]);
}

#[test]
fn new_resolver_checks_trait_parameters_before_resolving() {
    let declarations = Default::default();
    let imports = Default::default();
    let module = Path::absolute(vec!["test"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &module, &mut context);
    let valid = raw_trait("trait Split a b { first : a -> a; second : b -> b; };");
    assert!(resolver.resolve_trait_definition(&valid).is_ok());
    let invalid = raw_trait("trait Bad a { foo : Int; };");
    assert!(matches!(
        resolver.resolve_trait_definition(&invalid),
        Err(ResolutionError::UnusedTraitParameters { trait_name, parameters })
            if trait_name == "Bad" && parameters == ["a"]
    ));
}

#[test]
fn rejects_unused_trait_parameters_but_accepts_phantom_adt() {
    let mut engine = test_support::engine();
    engine
        .run("type PhantomE3 a = PhantomE3; trait SplitE3 a b { first_e3 : a -> a; second_e3 : b -> b; }; 0")
        .unwrap();
    let result = engine.run("trait BadE3 a b { bad_e3 : Int; }; 0");
    assert!(matches!(
        result.as_ref().map_err(SubmissionError::kind),
        Err(SubmissionErrorKind::Compile(Error::UnusedTraitParameters { trait_name, parameters }))
            if trait_name == "BadE3" && parameters.as_slice() == ["a", "b"]
    ));
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
