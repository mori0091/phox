use phox::api::{SubmissionError, SubmissionErrorKind};

use phox::error::Error;
use phox::module::Path;
use phox::reference_resolution::{ResolutionError, TypeResolver};
use phox::syntax::ast::{Decl, ImplValidationError, ItemBody, RawImpl};
use phox::typesys::TypeContext;

fn raw_impl(source: &str) -> RawImpl {
    let items = test_support::parse_items(source).unwrap();
    let ItemBody::Decl(Decl::RawImpl(raw)) = &items[0].body else {
        panic!("expected impl")
    };
    raw.clone()
}

#[test]
fn trait_syntax_requires_at_least_one_member() {
    assert!(test_support::parse_items("trait EmptyE3 a { };").is_err());
}

#[test]
fn trait_declarations_require_type_parameters() {
    assert!(test_support::parse_items("trait NoParamsE3 { value_e3 : Int; };").is_err());
    assert!(test_support::parse_items("trait OneE3 a { value_e3 : a; };").is_ok());
    assert!(test_support::parse_items("trait TwoE3 a b { value_e3 : a -> b; };").is_ok());
    assert!(test_support::parse_items("type FlagE3 = OnE3 | OffE3;").is_ok());
    assert!(test_support::parse_items("impl NoParamsE3 { value_e3 = 1; };").is_err());
    assert!(test_support::parse_items("impl OneE3 { value_e3 = 1; };").is_err());
}

#[test]
fn trait_heads_require_at_least_one_type_argument() {
    assert!(test_support::parse_items("@{Foo}").is_err());
    assert!(test_support::parse_items("impl Foo { value = 1; };").is_err());
    for args in ["Int", "Int Bool"] {
        assert!(test_support::parse_items(&format!("@{{Foo {args}}}")).is_ok());
        assert!(test_support::parse_items(&format!("impl Foo {args} {{ value = 1; }};")).is_ok());
    }
}

#[test]
fn signatures_and_head_overlap_follow_the_same_rules() {
    let mut engine = test_support::engine();
    engine.run(r#"
        trait CheckE3 a { check_e3 : a -> a; other_e3 : a -> a; };
        trait ForwardE3 a { forward_e3 : a -> a; };
        trait ReverseE3 a { reverse_e3 : a -> a; };
        trait ConstrainedE3 a { compare_e3 : a -> a -> Bool; };
        type PairE3 a b = PairE3 a b;
        trait PairCheckE3 a { pair_e3 : a -> a; };
        mod signatures_e3 {
            trait ImportedE3 a b { shared_e3 : a -> b; };
            trait OtherE3 a { shared_e3 : a -> a; };
        };
        use signatures_e3::ImportedE3;
        0
    "#).unwrap();

    for (source, reason) in [
        ("impl CheckE3 Int { check_e3 = \\x. x; };",
         ImplValidationError::MissingMembers(vec!["other_e3".into()])),
        ("impl CheckE3 Int { check_e3 = \\x. x; check_e3 = \\x. x; };",
         ImplValidationError::DuplicateMember("check_e3".into())),
    ] {
        assert!(matches!(engine.run(source).as_ref().map_err(SubmissionError::kind),
            Err(SubmissionErrorKind::Compile(Error::InvalidImpl { reason: actual, .. })) if *actual == reason));
        let module = Path::absolute(vec!["__main__"]);
        let mut types = TypeContext::new();
        let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &module, &mut types);
        assert!(matches!(resolver.resolve_impl(&raw_impl(source)),
            Err(ResolutionError::InvalidImpl { reason: actual, .. }) if actual == reason));
    }
    let unknown = "impl CheckE3 Int { nonexistent_e3 = \\x. x; };";
    assert!(matches!(engine.run(unknown).as_ref().map_err(SubmissionError::kind), Err(SubmissionErrorKind::Compile(Error::UnknownTraitMember(_)))));
    let arity = "impl CheckE3 Int Bool { check_e3 = \\x. x; other_e3 = \\x. x; };";
    assert!(matches!(engine.run(arity).as_ref().map_err(SubmissionError::kind), Err(SubmissionErrorKind::Compile(Error::TraitArityMismatch { expected: 1, actual: 2, .. }))));
    let module = Path::absolute(vec!["__main__"]);
    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &module, &mut types);
    assert!(matches!(resolver.resolve_impl(&raw_impl(unknown)), Err(ResolutionError::UnknownTraitMember { .. })));
    assert!(matches!(resolver.resolve_impl(&raw_impl(arity)),
        Err(ResolutionError::InvalidImpl { reason: ImplValidationError::Arity { expected: 1, actual: 2 }, .. })));
    let short = "impl ImportedE3 Int { shared_e3 = \\x. x; };";
    let long = "impl ImportedE3 Int Bool Int { shared_e3 = \\x. x; };";
    for (source, actual) in [(short, 1), (long, 3)] {
        assert!(matches!(engine.run(source).as_ref().map_err(SubmissionError::kind),
            Err(SubmissionErrorKind::Compile(Error::TraitArityMismatch { expected: 2, actual: n, .. })) if *n == actual));
        let mut types = TypeContext::new();
        let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &module, &mut types);
        assert!(matches!(resolver.resolve_impl(&raw_impl(source)),
            Err(ResolutionError::InvalidImpl { reason: ImplValidationError::Arity { expected: 2, actual: n }, .. }) if n == actual));
    }

    engine.run(r#"impl ForwardE3 (Option a) { forward_e3 = \x. x; }; 0"#).unwrap();
    assert!(matches!(engine.run(r#"impl ForwardE3 (Option Int) { forward_e3 = \x. x; }; 0"#).as_ref().map_err(SubmissionError::kind),
        Err(SubmissionErrorKind::Compile(Error::OverlappingImpl { .. }))));
    engine.run(r#"impl ReverseE3 (Option Int) { reverse_e3 = \x. x; }; 0"#).unwrap();
    assert!(matches!(engine.run(r#"impl ReverseE3 (Option a) { reverse_e3 = \x. x; }; 0"#).as_ref().map_err(SubmissionError::kind),
        Err(SubmissionErrorKind::Compile(Error::OverlappingImpl { .. }))));
    engine.run(r#"impl ConstrainedE3 (Option a) {
        compare_e3 = \x. \y. @{Eq (Option a)}.(==) x y;
    }; 0"#).unwrap();
    assert!(matches!(engine.run(r#"impl ConstrainedE3 (Option Int) {
        compare_e3 = \x. \y. true;
    }; 0"#).as_ref().map_err(SubmissionError::kind), Err(SubmissionErrorKind::Compile(Error::OverlappingImpl { .. }))));
    // Repeated variables must remain shared during unification.
    engine.run(r#"
        impl PairCheckE3 (PairE3 a a) { pair_e3 = \x. x; };
        impl PairCheckE3 (PairE3 Int Bool) { pair_e3 = \x. x; };
        0
    "#).unwrap();
    assert!(matches!(engine.run(r#"impl PairCheckE3 (PairE3 b b) { pair_e3 = \x. x; }; 0"#).as_ref().map_err(SubmissionError::kind),
        Err(SubmissionErrorKind::Compile(Error::OverlappingImpl { .. }))));

}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
