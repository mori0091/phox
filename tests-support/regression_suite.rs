//! Run the existing integration suites with one shared, detached boot fixture.
#[path = "../tests/block.rs"]
mod block;
#[path = "../tests/candidate_application.rs"]
mod candidate_application;
#[path = "../tests/declaration_compilation.rs"]
mod declaration_compilation;
#[path = "../tests/declaration_type_symbols.rs"]
mod declaration_type_symbols;
#[path = "../tests/declaration_uniqueness.rs"]
mod declaration_uniqueness;
#[path = "../tests/eval.rs"]
mod eval;
#[path = "../tests/field_access.rs"]
mod field_access;
#[path = "../tests/impl_validation.rs"]
mod impl_validation;
#[path = "../tests/incremental_index.rs"]
mod incremental_index;
#[path = "../tests/indexed_compilation.rs"]
mod indexed_compilation;
#[path = "../tests/indexed_selected_application.rs"]
mod indexed_selected_application;
#[path = "../tests/indexed_trait_records.rs"]
mod indexed_trait_records;
#[path = "../tests/infer.rs"]
mod infer;
#[path = "../tests/lambda_pat.rs"]
mod lambda_pat;
#[path = "../tests/let_stmt.rs"]
mod let_stmt;
#[path = "../tests/match_expr.rs"]
mod match_expr;
#[path = "../tests/module_declaration_index.rs"]
mod module_declaration_index;
#[path = "../tests/module_dependency.rs"]
mod module_dependency;
#[path = "../tests/module_discovery.rs"]
mod module_discovery;
#[path = "../tests/module_import_index.rs"]
mod module_import_index;
#[path = "../tests/module_resolution_baseline.rs"]
mod module_resolution_baseline;
#[path = "../tests/multi_parameter_application.rs"]
mod multi_parameter_application;
#[path = "../tests/operators.rs"]
mod operators;
#[path = "../tests/overload_candidates.rs"]
mod overload_candidates;
#[path = "../tests/pipeline.rs"]
mod pipeline;
#[path = "../tests/procedure_system.rs"]
mod procedure_system;
#[path = "../tests/provider_type_info.rs"]
mod provider_type_info;
#[path = "../tests/reference_items.rs"]
mod reference_items;
#[path = "../tests/reference_lexical.rs"]
mod reference_lexical;
#[path = "../tests/reference_lookup.rs"]
mod reference_lookup;
#[path = "../tests/reference_module_pipeline.rs"]
mod reference_module_pipeline;
#[path = "../tests/reference_types.rs"]
mod reference_types;
#[path = "../tests/resolved_overload_solver.rs"]
mod resolved_overload_solver;
#[path = "../tests/sanity.rs"]
mod sanity;
#[path = "../tests/trait.rs"]
mod r#trait;
#[path = "../tests/trait_well_formedness.rs"]
mod trait_well_formedness;
#[path = "../tests/unary.rs"]
mod unary;
#[path = "../tests/user_defined_type.rs"]
mod user_defined_type;
#[path = "../tests/vm.rs"]
mod vm;
#[path = "../tests/vm_array.rs"]
mod vm_array;
