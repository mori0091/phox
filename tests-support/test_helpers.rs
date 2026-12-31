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
