// Explicit test entry points. Without the fixture feature these perform a real boot.
pub fn engine() -> phox::api::PhoxEngine {
    #[cfg(feature = "test-fixtures")]
    return phox::api::PhoxEngine::with_boot_fixture();
    #[cfg(not(feature = "test-fixtures"))]
    phox::api::PhoxEngine::new()
}

pub fn eval(src: &str) -> Result<(phox::vm::Term, phox::typesys::TypeScheme), phox::api::SubmissionError> {
    engine().run(src)
}

pub fn check_expr_scheme(src: &str) -> Result<phox::typesys::TypeScheme, phox::api::SubmissionError> {
    engine().check_expr_scheme(src)
}

pub fn check_expr_type(src: &str) -> Result<phox::typesys::Type, phox::api::SubmissionError> {
    Ok(check_expr_scheme(src)?.target)
}

pub fn infer_expr_scheme(ast: &mut phox::syntax::ast::Expr) -> Result<phox::typesys::TypeScheme, phox::api::SubmissionError> {
    engine().infer_expr_scheme(ast)
}

macro_rules! parse_helpers {
    ($($name:ident : $ty:ty),* $(,)?) => {$(
        pub fn $name(source: &str) -> Result<$ty, phox::api::ParseSourceError> {
            let mut map = phox::source::SourceMap::default();
            let id = map.register(phox::source::SourceOrigin::Api, source.into()).unwrap();
            phox::api::$name(&map, id)
        }
    )*};
}

parse_helpers! {
    parse: phox::syntax::ast::Program,
    parse_items: Vec<phox::syntax::ast::Item>,
    parse_expr: phox::syntax::ast::Expr,
    parse_type: phox::syntax::ast::RawType,
}

pub fn parse_in(engine: &mut phox::api::PhoxEngine, source: &str) -> Result<phox::syntax::ast::Program, phox::api::ParseSourceError> {
    let id = engine.register_source(phox::source::SourceOrigin::Api, source.into()).unwrap();
    phox::api::parse(engine.source_map(), id)
}

pub fn parse_expr_in(engine: &mut phox::api::PhoxEngine, source: &str) -> Result<phox::syntax::ast::Expr, phox::api::ParseSourceError> {
    let id = engine.register_source(phox::source::SourceOrigin::Api, source.into()).unwrap();
    phox::api::parse_expr(engine.source_map(), id)
}

// Relative comparisons in pre-existing tests. Tests for ownership compare SourceSpan directly.
pub fn offsets(span: Option<phox::source::SourceSpan>) -> (usize, usize) {
    let range = span.expect("expected source position").range();
    (range.start(), range.end())
}
