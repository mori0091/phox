use phox::api::{SubmissionError, SubmissionErrorKind};
use phox::error::Error;

#[test]
fn checks_declarations_before_discovery_and_compilation() {
    let mut engine = test_support::engine();

    for (source, diagnostic) in [
        ("let x = 1; let x = true;", "duplicate Declaration(Value)"),
        ("mod missing; mod missing;", "duplicate Module"),
        (
            "mod nested { let x = 1; let x = 2; };",
            "duplicate Declaration(Value)",
        ),
        (
            "trait Echo a { same : a; same : a -> a; };",
            "in trait ::__main__::Echo",
        ),
        (
            "let (x, (y, x)) = (1, (2, 3));",
            "duplicate Declaration(Value)",
        ),
    ] {
        let error = engine.run(source).unwrap_err().to_string();
        assert!(error.contains(diagnostic), "{source}: {error}");
    }

    for source in [
        r"\(x, (y, x)). x",
        r"{ let (x, x) = (1, 2); x }",
        r"match ((1, 2)) { (x, x) => x }",
    ] {
        assert!(
            matches!(
                engine.run(source).as_ref().map_err(SubmissionError::kind),
                Err(SubmissionErrorKind::Compile(Error::DuplicatePatternBinding(name))) if name == "x"
            ),
            "{source}"
        );
    }

    // Distinct submissions and lexical scopes retain their existing behavior.
    engine.run("let previous = 1;").unwrap();
    let (value, _) = engine.run("{ let previous = 2; previous }").unwrap();
    assert_eq!(format!("{value}"), "2");
    let (value, _) = engine.run("previous").unwrap();
    assert_eq!(format!("{value}"), "1");
    engine
        .run("trait First a { shared : a -> a; }; trait Second a { shared : a -> a; };")
        .unwrap();
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
