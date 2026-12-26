# E5c release performance comparison

## Method

This section records the historical E5c comparison. The former comparison
flags and example target no longer exist. For current single-path measurements
run `python3 scripts/resolution_performance.py --samples 3`. The release binary
is built with `cargo build --release --features performance-tools --bin resolution_performance`.

From the repository root, run

```sh
python3 scripts/resolution_performance.py --samples 3
```

The script builds one release executable with `performance-probe`, without
`indexed-regression`. Each sample launches a fresh process, alternating
legacy/indexed order. The constructor calls the real boot path, including
core, prelude, std and the user root. No BootFixture is used. OS file caches
are not flushed. The input programs and setup are in
[`tools/resolution_performance.rs`](../../tools/resolution_performance.rs).
Boot is timed separately. Submission times include compilation, lowering,
evaluation and conversion of the result to text. The eight-submission REPL
batch includes one import and seven declarations. Later batches use fresh
names on the same engine. Other repeated workloads submit identical source
five times after the first run. Legacy caches remain enabled and may already
contain boot or earlier workload entries. The script checks value and type
strings for all runs against the other samples and modes.

Each entry below is the median across three independent processes in ms,
followed by the minimum and maximum process values. For repeats, each
process contributes the median of its five runs. The ratio is indexed/legacy.
Raw logs are written under `target/resolution-performance`.

| Workload | Phase | Legacy ms [min, max] | Indexed ms [min, max] | Ratio |
|---|---|---:|---:|---:|
| Boot | first | 29579.72 [29325.29, 29770.12] | 43562.76 [42696.28, 43947.20] | 1.47 |
| Expression | first | 162.39 [160.17, 167.66] | 187.16 [183.89, 204.69] | 1.15 |
| Expression | repeat | 165.08 [164.21, 168.54] | 198.06 [192.31, 198.78] | 1.20 |
| Definitions | first | 182.61 [181.17, 184.87] | 190.00 [181.15, 199.78] | 1.04 |
| REPL × 8 | first | 1183.59 [1180.18, 1200.03] | 1141.36 [1116.51, 1176.53] | 0.96 |
| REPL × 8 | repeat | 1205.29 [1191.59, 1223.07] | 1176.00 [1160.61, 1191.09] | 0.98 |
| Trait member | first | 156.96 [152.65, 162.13] | 195.65 [190.71, 197.84] | 1.25 |
| Trait member | repeat | 152.79 [149.72, 155.05] | 194.97 [193.84, 195.89] | 1.28 |
| Starlet | first | 157.88 [149.14, 162.22] | 160.31 [156.85, 166.21] | 1.02 |
| Starlet | repeat | 153.79 [149.80, 167.86] | 168.82 [164.34, 172.27] | 1.10 |
| Trait record | first | 168.86 [165.69, 169.89] | 184.79 [184.47, 191.01] | 1.09 |
| Trait record | repeat | 157.02 [155.53, 158.81] | 188.87 [183.66, 191.40] | 1.20 |
| Parser | first | 160.33 [159.08, 178.57] | 161.97 [161.63, 174.74] | 1.01 |
| Parser | repeat | 154.17 [144.34, 155.12] | 169.73 [166.37, 170.73] | 1.10 |

The parser workload uses `parse`, `text_parser::digit` and
`stream::text "7"` with fully qualified paths. A preliminary legacy
`parse_test` probe failed with `UnboundVariable(Local(pp))`; it is not
included in the timings and was not investigated as part of E5c.

## Diagnostic profiling

One additional boot per mode used temporary nested timers, removed after
measurement. Times below are exclusive of timed child scopes and include
instrumentation overhead. These are diagnostic observations, not the
three-process medians above.

| Phase | Legacy | Indexed |
|---|---:|---:|
| Import index | 1069 ms | 1120 ms |
| Discovery and declaration index | 8 ms | 7 ms |
| Name resolution | 2033 ms | 66 ms |
| Provider transfer | — | 16 ms |
| Inference | 21462 ms | 21102 ms |
| Registration | 1928 ms | 2226 ms |
| Implementation matching | 1656 ms | 14990 ms |
| Implementation specialization | 239 ms | 1408 ms |
| Lowering and evaluation | 10 ms | 10 ms |

The detailed timers subtract matching and specialization from their
enclosing phases. Indexed application repeatedly matches implementations;
matching clones the context and instantiates candidates. Legacy application
can reuse its specialization cache. An earlier coarser profile measured
application at roughly 3 s legacy and 18 s indexed. Import index construction
is similar in both paths, and lowering/evaluation is small in this boot.
The timers do not separate the cost of context cloning from candidate
instantiation or prove the benefit of a particular optimization.

The initial boot gap prompted the cache-disabled comparison below.
No selection-retention mechanism, indexed cache or optimization is added
by E5c.

## Follow-up: legacy cache disabled

E5c is complete. The reviewed measurements support accepting the current
performance for the transition to E5d. Indexed specialization caching is
deferred to an independent improvement after E6.

The same release workload was run three times per condition in fresh
processes, rotating the order. A temporary switch made
`SpecializedCache::query` return `None` and `register` return immediately
in the legacy-no-cache condition. Key construction, matching and
specialization were unchanged. All three conditions used the same binary.
The switch was removed from the source after building the measurement
binary. Indexed still used its existing cache-free application path.
The script checked matching type and value strings across runs.

The table reports median ms and the range of the three process values.
For repeats, each process contributes its median of five executions.
Raw logs are in `target/resolution-cache-comparison`.

| Workload | Phase | Legacy cache | Legacy no cache | Indexed |
|---|---|---:|---:|---:|
| Boot | first | 29317.94 [28568.49, 29651.06] | 44987.99 [44575.13, 45891.69] | 42731.53 [42450.35, 43383.92] |
| Trait member | first | 156.42 [149.29, 164.22] | 193.73 [190.12, 292.11] | 193.96 [177.96, 207.42] |
| Trait member | repeat | 158.60 [151.95, 159.39] | 185.68 [180.98, 260.75] | 192.23 [186.98, 198.93] |
| Starlet | first | 156.04 [153.84, 166.94] | 165.21 [153.00, 187.92] | 168.55 [157.52, 170.60] |
| Starlet | repeat | 142.47 [138.94, 149.39] | 157.56 [152.49, 161.26] | 164.81 [164.68, 168.59] |
| Trait record | first | 155.94 [150.32, 164.92] | 182.46 [172.79, 185.47] | 193.43 [182.14, 200.82] |
| Trait record | repeat | 157.59 [150.71, 159.29] | 186.43 [181.83, 197.23] | 183.05 [181.33, 185.91] |
| Parser | first | 155.53 [149.80, 155.92] | 167.22 [165.50, 177.09] | 163.17 [158.02, 179.78] |
| Parser | repeat | 150.04 [148.82, 158.12] | 157.86 [155.95, 159.80] | 168.25 [167.71, 172.75] |

Boot without the legacy cache took 15.67 s more than with it. Indexed
boot was 2.26 s (5.0%) faster than uncached legacy. The cache therefore
explains the bulk of the original boot gap. At equal cache settings,
indexed ranged from 2.4% faster to 6.6% slower for the listed non-boot
cases. Three samples do not establish
the cause or significance of these smaller differences. In particular,
the trait-member no-cache samples show noticeable variance.

No large indexed-specific boot regression is evident against uncached
legacy in this comparison. Some workloads retain a modest difference,
notably repeated parser and Starlet execution. The measurements do not
isolate every component of those differences. Indexed specialization
caching remains a possible independent improvement after E6.

To repeat the comparison in a disposable worktree, temporarily add this
helper to `impl SpecializedCache` in `src/api.rs`.

```rust
fn disabled_for_measurement() -> bool {
    static DISABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *DISABLED.get_or_init(|| std::env::var_os("PHOX_E5C_DISABLE_LEGACY_CACHE").is_some())
}
```

Add `if Self::disabled_for_measurement() { return None; }` at the start
of `query` and `if Self::disabled_for_measurement() { return; }` at the
start of `register`. Build and run the resulting executable.

```sh
cargo build --release --features performance-probe --example resolution_performance
mkdir -p target/resolution-cache-comparison
exe=target/release/examples/resolution_performance
for n in 1 2 3; do
  env -u PHOX_E5C_DISABLE_LEGACY_CACHE "$exe" legacy > "target/resolution-cache-comparison/legacy-cache-$n.log"
  PHOX_E5C_DISABLE_LEGACY_CACHE=1 "$exe" legacy > "target/resolution-cache-comparison/legacy-no-cache-$n.log"
  env -u PHOX_E5C_DISABLE_LEGACY_CACHE "$exe" indexed > "target/resolution-cache-comparison/indexed-$n.log"
done
```

Rotate the order between samples as in the reported run. Restore the
temporary source changes and rebuild before using the ordinary benchmark.
Each log contains microsecond timings in `MEASURE` lines.
