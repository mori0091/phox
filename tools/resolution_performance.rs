//! Real-boot performance measurement. Run via scripts/resolution_performance.py.
use phox::api::PhoxEngine;
use std::time::Instant;
use phox::typesys::{measure_specializations_mode, CacheMode};

fn run(engine: &mut PhoxEngine, source: &str) -> (String, String) {
    let (value, ty) = engine.run(source).unwrap_or_else(|e| panic!("{source}: {e:?}"));
    (value.to_string(), ty.to_string())
}

fn snapshot(engine: &PhoxEngine, label: &str) {
    let rss = std::fs::read_to_string("/proc/self/status").ok()
        .and_then(|s| s.lines().find(|line| line.starts_with("VmRSS:"))
            .map(|line| line.split_whitespace().nth(1).unwrap_or("0").to_owned()))
        .unwrap_or_else(|| "unknown".into());
    let peak = std::fs::read_to_string("/proc/self/status").ok()
        .and_then(|s| s.lines().find(|line| line.starts_with("VmHWM:"))
            .map(|line| line.split_whitespace().nth(1).unwrap_or("0").to_owned()))
        .unwrap_or_else(|| "unknown".into());
    println!("SNAPSHOT\t{label}\tentries={}\trss_kib={rss}\tpeak_rss_kib={peak}", engine.specialization_cache_entries());
}

fn measure(engine: &mut PhoxEngine, label: &str, source: &str, repeats: usize) {
    for n in 0..=repeats {
        let start = Instant::now();
        let (value, ty) = run(engine, source);
        let elapsed = start.elapsed().as_micros();
        snapshot(engine, label);
        println!(
            "MEASURE\t{label}\t{}\t{elapsed}\t{value:?}\t{ty:?}",
            if n == 0 { "first" } else { "repeat" }
        );
    }
}

fn workloads() {
    let start = Instant::now();
    let mut engine = PhoxEngine::new();
    let boot_micros = start.elapsed().as_micros();
    snapshot(&engine, "boot");
    println!("MEASURE\tboot\tfirst\t{boot_micros}");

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
    run(&mut engine, "use ::core::fmt::*; 0");
    measure(&mut engine, "parse_test",
        r#"::core::parser::parse_test ::core::parser::text_parser::digit (::core::stream::text "7")"#, 1);

    // Distinct concrete types followed by the same inputs reveal retention
    // and reuse across submissions. Snapshots are outside timed sections.
    for round in 0..2 {
        for (i, source) in ["perf_outer 1", "perf_outer true", "perf_outer (1, true)",
            "perf_outer (true, 1)", "perf_outer (1, 2, true)"].iter().enumerate() {
            run(&mut engine, source);
            snapshot(&engine, &format!("growth_{round}_{i}"));
        }
    }

}

fn main() {
    let args: Vec<_> = std::env::args().skip(1).collect();
    let mode = if args.iter().any(|arg| arg == "--cache=off") { CacheMode::Off }
        else if args.iter().any(|arg| arg == "--cache=items") { CacheMode::Items }
        else { CacheMode::Engine };
    let collect = args.iter().any(|arg| arg == "--stats");
    let (_, stats) = measure_specializations_mode(mode, collect, workloads);
    if collect {
        for (name, counters) in [("starlet", stats.starlet), ("method", stats.method), ("record", stats.record)] {
            println!("CACHE\t{name}\tsearches={}\thits={}\tmisses={}\topen_key={}\topen_template={}\topen_result={}\tlexical={}\tpeak={}",
                counters.searches, counters.hits, counters.misses, counters.open_key,
                counters.open_template, counters.open_result, counters.lexical, counters.peak);
        }
    }
}
