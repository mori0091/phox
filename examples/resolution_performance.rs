//! Real-boot comparison. Run via scripts/resolution_performance.py.
use phox::api::PhoxEngine;
use std::time::Instant;

fn run(engine: &mut PhoxEngine, source: &str) -> (String, String) {
    let (value, ty) = engine.run(source).unwrap_or_else(|e| panic!("{source}: {e:?}"));
    (value.to_string(), ty.to_string())
}

fn measure(engine: &mut PhoxEngine, label: &str, source: &str, repeats: usize) {
    for n in 0..=repeats {
        let start = Instant::now();
        let (value, ty) = run(engine, source);
        let elapsed = start.elapsed().as_micros();
        println!(
            "MEASURE\t{label}\t{}\t{elapsed}\t{value:?}\t{ty:?}",
            if n == 0 { "first" } else { "repeat" }
        );
    }
}

fn main() {
    let start = Instant::now();
    let mut engine = PhoxEngine::new_real_for_performance();
    println!("MEASURE\tboot\tfirst\t{}", start.elapsed().as_micros());

    measure(&mut engine, "expression", "1 + 2", 5);
    let definitions = r#"
        mod perf_provider { let id_perf = \x. x; };
        trait PerfTrait a { perf_member : a -> Int; };
        impl PerfTrait Int { perf_member = \x. x + 1; };
        *let perf_id = \x. x;
        *let perf_outer = \x. perf_id x;
        0
    "#;
    let start = Instant::now();
    let (value, ty) = run(&mut engine, definitions);
    println!(
        "MEASURE\tdefinitions\tfirst\t{}\t{value:?}\t{ty:?}",
        start.elapsed().as_micros()
    );
    for n in 0..=5 {
        let start = Instant::now();
        let mut result = (String::new(), String::new());
        for i in 0..8 {
            let source = if i == 0 {
                format!("use perf_provider::id_perf as imported_perf_{n}; imported_perf_{n} 1")
            } else {
                format!("let perf_value_{n}_{i} = imported_perf_{n} {i}; perf_value_{n}_{i}")
            };
            result = run(&mut engine, &source);
        }
        let (value, ty) = result;
        println!(
            "MEASURE\trepl8\t{}\t{}\t{value:?}\t{ty:?}",
            if n == 0 { "first" } else { "repeat" },
            start.elapsed().as_micros()
        );
    }
    measure(&mut engine, "trait_member", "perf_member 7", 5);
    measure(&mut engine, "starlet", "perf_outer 7", 5);
    measure(
        &mut engine,
        "trait_record",
        "(@{PerfTrait Int}).perf_member 7",
        5,
    );
    measure(
        &mut engine,
        "parser",
        r#"::core::parser::parse ::core::parser::text_parser::digit (::core::stream::text "7")"#,
        5,
    );
}
