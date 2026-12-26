// Explicit test entry points. Without the fixture feature these perform a real boot.
pub fn engine() -> phox::api::PhoxEngine {
    #[cfg(feature = "test-fixtures")]
    return phox::api::PhoxEngine::with_boot_fixture();
    #[cfg(not(feature = "test-fixtures"))]
    phox::api::PhoxEngine::new()
}

pub fn eval(src: &str) -> Result<(phox::vm::Term, phox::typesys::TypeScheme), phox::error::Error> {
    engine().run(src)
}

pub fn check_expr_scheme(src: &str) -> Result<phox::typesys::TypeScheme, phox::error::Error> {
    let ast = phox::api::parse_expr(src)?;
    engine().infer_expr_scheme(&ast)
}

pub fn check_expr_type(src: &str) -> Result<phox::typesys::Type, phox::error::Error> {
    Ok(check_expr_scheme(src)?.target)
}

pub fn infer_expr_scheme(ast: &mut phox::syntax::ast::Expr) -> Result<phox::typesys::TypeScheme, phox::error::Error> {
    engine().infer_expr_scheme(ast)
}
