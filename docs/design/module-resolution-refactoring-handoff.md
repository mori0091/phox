# Module Resolution Refactoring Handoff

## Current roadmap and status

E4a–E4e are complete through `96c7f01` (E4e-4). Stage 0–3 and Stage 4
Steps A–D and E1–E4 are complete. E5a is complete and E5b has passed
indexed regression verification. E5c is complete and approved.
E5d and E6a–E6b are complete and approved.
E6c and E6d are complete and approved.
E6e is complete and approved. E6e.5 was approved and committed as `d673257`. E6f is approved and complete. Indexed compilation is the sole compilation path. The refactoring is complete.
Historical notes below describe the state at each earlier step, including superseded proposals.

## E6f — final verification (complete)

### Release performance

`python3 scripts/resolution_performance.py --samples 3 --stats` ran sequentially
with no regression tests running. Each timing sample performed a real boot;
statistics ran in separate processes. Values are medians of three process
medians. Repeats use five samples per process except parse_test, which has one
repeat. The tool checked matching values and types across modes and processes.
Wall time was 1362.21 s. Raw logs are in
`target/resolution-performance/e65-*.log`. The measurement host and load can
vary between runs.

| Workload | Phase | Off ms | Items ms | Engine ms | Engine range ms |
| --- | --- | ---: | ---: | ---: | ---: |
| boot | first | 39966.65 | 34985.23 | 32590.26 | 30911.90–33832.15 |
| expression | first | 200.95 | 234.88 | 222.25 | 201.13–222.82 |
| expression | repeat | 205.73 | 222.64 | 201.57 | 195.68–217.62 |
| definitions | first | 206.11 | 204.89 | 201.30 | 181.53–202.96 |
| repl8 | first | 1247.64 | 1390.61 | 1257.47 | 1256.06–1291.45 |
| repl8 | repeat | 1302.58 | 1337.87 | 1299.49 | 1269.96–1317.49 |
| trait_member | first | 216.44 | 278.57 | 208.10 | 206.89–221.23 |
| trait_member | repeat | 211.15 | 220.15 | 189.90 | 177.81–198.46 |
| starlet | first | 168.32 | 181.16 | 184.68 | 176.81–230.69 |
| starlet | repeat | 177.66 | 184.40 | 181.51 | 174.56–189.59 |
| trait_record | first | 203.78 | 198.40 | 221.59 | 198.25–226.58 |
| trait_record | repeat | 201.30 | 205.26 | 172.89 | 163.10–175.05 |
| parser | first | 169.22 | 189.01 | 188.89 | 169.82–192.60 |
| parser | repeat | 175.59 | 180.34 | 173.89 | 169.70–185.94 |
| parse_test | first | 46733.00 | 28677.63 | 28394.05 | 24387.09–30464.19 |
| parse_test | repeat | 49845.00 | 26999.49 | 7833.80 | 7403.75–8962.09 |

Engine cache statistics from the separate pass

| Kind | Searches | Hits | Misses | Hit rate | Open key | Peak entries |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Starlet | 109 | 60 | 49 | 55.0% | 8 | 29 |
| Method | 203 | 143 | 60 | 70.4% | 0 | 20 |
| Record | 79 | 25 | 54 | 31.6% | 10 | 26 |

Items hit rates were 39.9%, 59.7%, and 23.6% respectively. Off mode has
no cache searches. Engine retained 54 entries after the distinct-type workload
and still 54 after its repetition. Final RSS across timing runs was
101128–101324 KiB for Engine, 93944–94048 KiB for Items, and
93988–94216 KiB for Off. RSS includes the whole process. This bounded workload
does not establish a long-session memory limit.

The previous E6e.5 comparison found parse_test repeat medians of 7.97 s before
and 8.75 s after cleanup. The new Engine median is 7.83 s with a 7.40–8.96 s
range. The earlier ranges overlap this run. These are separate measurement
sessions, so the results do not isolate a causal difference. The earlier
10% slowdown is not stable in these samples. No optimization was made.

The design permits cycles within a root and forbids cycles across roots. Cycle detection handles re-export paths; dedicated root-boundary enforcement is not implemented. Block-local use is outside the current specification.

The original Stage 5 and Stage 6 goals are covered by Stage 4 / E1–E6.
The compiler resolves declarations and candidate sets before inference.
Inference records the inferred trait head; implementation application selects
within the resolved candidates and specializes using the expected member type.
Trait records use one impl. No persistent inference-time impl selection is kept.
The Engine-scoped cache preserves candidate and constraint checks and is
cleared at declaration-bearing submission boundaries or after mutating failures.

The file-backed conflict regression now checks the actual nested module index
path and a subsequent cache hit. BootFixture remains a detached test fixture;
production boot is exercised separately.

### Deferred work

- Failed declarations may remain indexed. Transactional rollback and REPL reset
  require separate design work.
- Long-session cache memory bounds and further name resolution, indexing and
  application performance work remain independent improvements.
- Global redefinition is rejected, with the established namespace, owner,
  overload and lexical-shadowing rules retained.

### Verification

The final fixture run passed 24 library and 336 integration tests, with one
ignored known-issue test and no failures (112.88 s including build).
A feature-free real-boot public API test passed (137.34 s including build).
The release REPL returned 3, 41, 42 and 43 as expected and recovered from an
unknown name. Both cargo checks passed. The doctest command passed with no
doctests. CI now uses the fixture regression suite and runs doctests separately. The final CI-equivalent release run passed 24 library and 336 integration tests, with one ignored and no failures (126.84 s including build). Release doctests passed with zero tests; cargo check passed. The CI workflow runs the fixture suite and doctests separately.

The original Stage 5 type-environment integration is covered by E1–E4:
provider kinds/schemes and candidate constraints. E5a revises the earlier
selection-retention and indexed cache design. Original Stage 6 activation/removal is assigned to
E5/E6. No original goal is dropped. See the
[roadmap](module-resolution-refactoring-plan.md) for substeps and exit gates.

### E6e — permanent regression and performance tools (approved)

The `test-fixtures` feature exposes explicit fixture construction; it does not
change `PhoxEngine::new()` or normal boot. The regression suite uses detached
restorations of one real boot. The feature-free public API test still boots
normally. The fixture retains independent mutable module and inference state.

Run the full fixture suite and the real-boot smoke test from the repository root.

```sh
CARGO_PROFILE_TEST_OPT_LEVEL=2 cargo test --features test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8
CARGO_PROFILE_TEST_OPT_LEVEL=2 cargo test --lib default_public_api_compiles_modules
cargo check
cargo check --all-targets --all-features
python3 scripts/resolution_performance.py --samples 3
```

The performance tool is a Cargo binary in `tools/`, gated by the
`performance-tools` feature. Normal builds and installs exclude it. Each sample starts a
fresh process and performs a real boot. It measures the current compiler
alone. Historical E5c comparisons below describe the former tool and are
retained as results of that work.

Verification for E6e: 15 library tests and 333 integration tests passed,
zero failures (82.51 s and 86.66 s test time respectively). The fixture
is initialized once per test binary and restores independent engines.
The feature-free real boot/public API test passed (234.71 s). These runs
overlapped with release performance smoke testing, so their times are not
a controlled before/after speed comparison. The suite still avoids a real
boot for each individual test.

The release performance tool completed two independent real boots and all
workloads, checking result/type consistency. Both cargo checks and the
diff check passed. E5c data remains historical. The former comparison target
and performance feature were removed; examples/ remains for Phox samples.
### E6e.5 — engine-scoped specialization cache (pending review)

The engine owns the cache. Source and parser-equivalent AST submissions share
one entry point. Validation and recursive discovery precede engine mutation.
A submission containing type, trait, impl, Starlet or module declarations clears
the retained cache and uses temporary application caches throughout, including
child modules. Expressions, ordinary let/let rec and use retain the cache.
Failures after indexing begins clear the retained cache. Parse and preflight
failures leave it intact. Direct users of the public low-level environments
must call `clear_specialization_cache()` before mutation. BootFixture
restoration starts with an empty, independent cache.

Separately, submissions reject existing declarations in the same module and
namespace before updating the index. Module replacement is rejected. Starlet
overloads, distinct namespaces and trait owners, nonconflicting impls and
lexical shadowing remain permitted. This is a language rule independent of
cache lifetime.

Compilation is not transactional. For example, `let x = unknown;` can index
`x` before resolution fails, so a later `let x = 42;` may be rejected as a
duplicate. This is a known defect, not intended language behavior. The ignored
`corrected_declaration_after_failed_submission` test records the desired
behavior. A complete rollback or reset remains a separate task.

Keys, closed-expression checks, candidate matching and constraint validation
are unchanged. Hits still validate the outer application. No inference-time
selection information is retained.

The performance tool compares off, items and engine modes using real boots.
The following historical measurements precede the submission-entry cleanup.
Use `python3 scripts/resolution_performance.py --samples 2 --stats` for
separate timing and counter passes. The parser workload imports
`::core::fmt::*` before calling `parse_test`. Process RSS and high-water RSS
are sampled outside timed sections. Results and adoption decision follow below.

#### E6e.5 verification and performance

All 22 library and 334 integration tests passed (0 failures). The fixture
suite took 111.92 s wall time including build. The feature-free real-boot
public API test passed (138.20 s wall time). Both cargo checks and the diff
checks passed. Tests cover cross-submission hits, invalidation including
nested modules and failures, independent fixtures, and cache-mode agreement.
The earlier run exposed eight tests expecting redefinition; they now check
rejection while retaining forward-reference, import and type checks.

Release timings below use two independent real boots per mode, alternating
order. Values are medians of process medians in ms. For repeats, each process
uses five samples except parse_test, which uses one repeat. Raw per-process
ranges and result/type checks are available in target/resolution-performance/.
Engine/items below 1 indicates a faster Engine cache.

| Workload | Phase | Off | Items | Engine | Engine/items |
|---|---|---:|---:|---:|---:|
| boot | first | 32326.41 | 27958.94 | 27922.21 | 0.999 |
| expression | first | 173.28 | 189.66 | 181.42 | 0.957 |
| expression | repeat | 172.62 | 180.36 | 181.20 | 1.005 |
| definitions | first | 173.22 | 173.84 | 177.77 | 1.023 |
| repl8 | first | 1094.10 | 1140.81 | 1128.41 | 0.989 |
| repl8 | repeat | 1124.81 | 1151.09 | 1135.11 | 0.986 |
| trait_member | first | 180.08 | 179.17 | 177.50 | 0.991 |
| trait_member | repeat | 176.25 | 181.55 | 156.88 | 0.864 |
| starlet | first | 162.61 | 166.53 | 157.26 | 0.944 |
| starlet | repeat | 157.00 | 159.79 | 153.59 | 0.961 |
| trait_record | first | 174.50 | 181.39 | 170.23 | 0.938 |
| trait_record | repeat | 172.94 | 178.04 | 151.96 | 0.854 |
| parser | first | 154.66 | 160.22 | 152.83 | 0.954 |
| parser | repeat | 154.99 | 158.14 | 154.11 | 0.975 |
| parse_test | first | 35185.13 | 20616.31 | 20432.51 | 0.991 |
| parse_test | repeat | 37206.72 | 21517.97 | 6429.57 | 0.299 |

The parse_test workload first imports `use ::core::fmt::*;` and evaluates
`::core::parser::parse_test ::core::parser::text_parser::digit
(::core::stream::text "7")`. It returns ScalarString in every mode.
The first invocation is similar for items and engine; the repeat falls
from 21.52 s to 6.43 s (0.299x). The short eight-submission workload changes
from 1.151 s to 1.135 s on repeats. Two process samples provide limited
precision for small differences.

Separate statistics passes cover boot and all workloads. Searches count
ground keys only. Open keys are reported separately. Peak is per kind.

| Mode | Kind | Searches | Hits | Misses | Hit rate | Open key | Peak |
|---|---|---:|---:|---:|---:|---:|---:|
| off | starlet | 0 | 0 | 0 | 0.0% | 0 | 0 |
| off | method | 0 | 0 | 0 | 0.0% | 0 | 0 |
| off | record | 0 | 0 | 0 | 0.0% | 0 | 0 |
| items | starlet | 143 | 57 | 86 | 39.9% | 8 | 29 |
| items | method | 226 | 135 | 91 | 59.7% | 0 | 20 |
| items | record | 106 | 25 | 81 | 23.6% | 10 | 26 |
| engine | starlet | 109 | 60 | 49 | 55.0% | 8 | 29 |
| engine | method | 203 | 143 | 60 | 70.4% | 0 | 20 |
| engine | record | 79 | 25 | 54 | 31.6% | 10 | 26 |

The separate Engine pass retained 2 entries after boot, 46 after parse_test,
and 54 after the first five distinct-type inputs. The second pass over the
same inputs stayed at 54. Final process RSS was 101260–101276 KiB for Engine,
93892–93908 KiB for items, and 94180–94192 KiB for off. RSS includes
the entire process and allocator retention. Engine high-water RSS was
101584–101696 KiB. This bounded workload does not establish a long-session
memory bound.

The repeat-heavy parser workload supports adopting the Engine lifetime.
Short submissions show little benefit and the cache retains more memory.
Candidate matching and constraint validation still run on hits. No eviction,
selective invalidation or changes to solver semantics were introduced.
E6f remains pending review.


### E6e.5 submission-entry cleanup — verification

Source and parser-equivalent AST inputs now share preflight, discovery, indexing,
compilation state, evaluation and failure handling. Child modules consume the
already discovered and indexed items. Internal phase methods no longer manage
the cache or expose a separate public inference/solve/application pipeline.
The retained public entry points are `run`, `run_mod`, `run_items` and
`infer_expr_scheme`, alongside the documented low-level environments.

Release comparison used the pre-cleanup E6e.5 executable and the cleaned-up
executable, four real processes each in alternating order. Each value below is
the median of process medians in milliseconds. Ranges are the minimum and
maximum process medians. Both executables returned matching values and types.
The tool was built with `cargo build --release --features performance-tools
--bin resolution_performance` and run with `--cache=engine`. Raw logs are
`/tmp/phox-e65-{before,after}-{1,2,3,4}.log`.

| Workload | Before | After | After/before |
| --- | ---: | ---: | ---: |
| Cold boot | 32510.77 [31860.55–32864.30] | 32904.65 [30915.42–35121.46] | 1.012 |
| Expression repeat | 207.06 | 205.10 | 0.991 |
| REPL 8 repeat | 1291.04 | 1265.09 | 0.980 |
| Method repeat | 174.65 | 172.88 | 0.990 |
| Starlet repeat | 173.29 | 165.39 | 0.954 |
| Record repeat | 172.64 | 169.70 | 0.983 |
| Parser repeat | 173.59 | 179.68 | 1.035 |
| parse_test first | 26956.34 [26102.63–27509.76] | 26469.61 [24102.24–27811.90] | 0.982 |
| parse_test repeat | 7969.23 [7389.43–7988.92] | 8746.31 [7340.61–9507.47] | 1.098 |

Final verification used `CARGO_PROFILE_TEST_OPT_LEVEL=2 cargo test --features
test-fixtures --lib --test regression-suite --no-fail-fast -- --test-threads=8`.
The library passed 23 tests and the suite passed 337, with one ignored known
issue and no failures. Wall time was 115.37 s including build. The feature-free
`default_public_api_compiles_modules` test passed with a real boot in 152.53 s
including build. `cargo check`, `cargo check --all-targets --all-features` and
the diff check passed.

The repeat parse_test sample is slower at the median, with overlapping
process ranges. This comparison does not isolate a cause; no optimization was
added. Cold boot and short submissions show no clear material change. Carry this difference
forward to E6f for final performance review.

Declaration conflicts within a submission are checked by
`validate_module_declarations()` during discovery, before index or cache
mutation. Discovery also checks parsed file-backed children and nested modules.
The existing-submission check runs at the same entry boundary. Regression tests
cover duplicate values, type constructors, data constructors, traits and modules,
legal overloads, distinct owners and lexical shadowing. They verify retained
values and a real cache hit after rejected submissions, including a file-backed
nested conflict. The single-use generic submission callback was removed.

### E6d — AST preflight follow-up

The source path uses the provider-aware resolver for ordinary expressions,
Starlet bodies and impl bodies. Lexical resolution checks raw references and
constructor namespaces and rejects block declarations. Type resolution
converts raw annotations and trait records. Regression tests cover these
rejections through the public expression API and declaration bodies.

The public AST boundary does not establish all of these invariants for
hand-built ASTs. A local symbol in `ExprBody::Con` or `Pat::Con` is accepted
by the lexical resolver and can be inferred as a constructor. A raw type
constructor supplied as an arbitrary `Symbol::Unique` bypasses lookup in
`TypeResolver::name_in`; already-named annotations and trait records are
trusted. Inference also trusts a populated `Expr::ty`. For example, a lambda
binding x with `Expr::con(Symbol::local("x"), vec![])` as its body returns a
function type. A raw annotation naming a nonexistent unique type on a
lambda body can also produce a type scheme.

The approved contract assumes parser-equivalent input for public AST entry
points such as `infer_expr_scheme`. Low-level inference APIs assume resolved
input with consistent metadata. Each compiler phase trusts the invariants
of the preceding phase. API comments document these boundaries. Validation
of arbitrary externally constructed ASTs is a separate possible future task.
No preflight traversal was restored and product behavior is unchanged.
The temporary probes were removed. Both targeted regression tests passed;
`cargo check` and `git diff --check` passed.

### E6d — compilation cleanup (approved)

The compiler bridge is now `api::compilation`. Compilation state, inference
overloads, pending type kinds and the Starlet registry are named for their
current responsibilities. Removed the duplicate public index-candidate query;
import tests now use ReferenceResolution's lookup. Removed the resolved-AST
preflight traversal because the resolver already validates those constructs.
The traversal used to freeze inferred overload heads remains.

The compilation-scoped overload state and isolated trial inference still
preserve site identity and inferred method heads. Pending kinds support forward
references, and the occurrence-keyed Starlet registry distinguishes overloads.
The fixture feature, test instrumentation and performance probe remain for E6e.
No cache or language semantics changes were introduced.

Verification: 16 library and 331 integration tests passed with BootFixture
(82.73 s and 72.37 s test time). The feature-free real boot and public API
test passed (153.46 s). `cargo check`, all-target/all-feature check and diff
checks passed. Removed names have no remaining source references.

### E6c — legacy compiler removed (approved)

Removed the legacy compiler, `src/resolve.rs` and `src/resolve/`, name-based
overload inference and implementation application, the legacy specialization
cache, and the name-indexed member scheme map. Compilation resolves through
DeclarationIndex, ImportIndex and ReferenceResolution before inference.
Application uses the inferred trait head and the name-resolution candidate
set; matching, specialization and recursive application remain shared.

The legacy-only comparison tests and switches were removed or adapted to
exercise the indexed path. Language regression tests, candidate restriction,
MPTC, polymorphism and recursive specialization remain. BootFixture remains
available for the regression suite. E6d will review remaining migration names
and adapters, and E6e will address test/feature and performance tooling cleanup.
No indexed specialization cache was introduced.

A historical import-route test now checks the indexed rejection of an inactive
provider while still inspecting the retained index routes. REPL redefinition
and rollback remain separate design work.

Verification: the BootFixture run passed 15 library tests (63.56 s) and
330 integration tests (76.25 s), with zero failures. The feature-free real
boot/public API test passed (161.59 s). The release REPL evaluated a binding
and a subsequent application to 0 and 42. `cargo check` and
`git diff --check` passed. The first fixture run exposed one historical
legacy-path assumption in a redefinition test; it now verifies indexed
rejection and retained import routes.

E6c review follow-up restored the impl-owner/import/local-shadowing test.
The Starlet registry is checked in both directions after boot and later
submissions. Literal values and types, let/let-rec residual evaluation, the
deferred Eq bound and specialized member expression types are asserted.
The reinforced BootFixture suite passed 16 library and 331 integration
tests (0 failures). `cargo check` and diff checks passed.
Legacy comparison tooling in the performance script remains an E6e cleanup
item. Reconcile historical roadmap wording by E6f. No specialization cache
was reintroduced.

### E6a — module and import processing separated

Indexed compilation now calls `api::module_compilation::compile_module` and
`register_import` directly. Legacy declaration resolution delegates to the
same functions. Module creation, implicit prelude registration, discovered or
file-backed items, recursive `run_items`, and parent alias registration retain
their source order. Import registration transfers provider metadata through
the shared `register_external_provider`; it does not invoke legacy symbol
resolution. Trait registration is shared in `typesys/register.rs`.

Indexed expression and declaration lookup remains in ReferenceResolution.
Legacy `resolve_item` and `resolve_symbol` remain available for explicit legacy
compilation and comparisons. Legacy application still calls `resolve_expr`.
At E6a, shared inference of `ExprBody::Builtin` still called `make_symbol`.
E6b removed that dependency along with bootstrap and indexed application calls.
The shared module/import registration, provider metadata transfer and trait
registration must remain when removing legacy resolution.

Import equivalence review confirmed that existing local symbols take
precedence. Re-export aliases are followed in order and resolved symbols are
cached for each traversed path. If a provider symbol exists but has no type,
kind, trait or Starlet metadata, both paths return `UnknownPath` without trying
the alias branch. After `add_alias` succeeds, the same nonempty relative name
resolves to its registered alias, with no intervening removal.

E6b detached bootstrap, builtins and shared inference from legacy name
resolution. E6c will remove legacy compilation, implementation application,
SpecializedCache and the legacy resolver in dependency order. Legacy application
calls `resolve_expr`, and the legacy compiler needs both, so neither can be
removed independently while keeping that path usable. E6d will clean up
remaining mode switches, public legacy wrappers and migration adapters.
E6e and E6f retain the roadmap scope.

E6a verification passed 25 library and 330 indexed regression tests, with
0 failures (186.51 s wall time including build). A separate feature-free real
indexed boot and entry-point test passed (1 test, 95.95 s including build).
The suite covers imports, re-exports, inline and file modules and submissions.
### E6b — indexed path detached from legacy resolution (approved)

Bootstrap now registers the known core names directly in the symbol environment
and declaration index, then resolves builtin signatures through `TypeResolver`
against the registered primitive types. Kinds and schemes are still stored in
the core inference environment. `ExprBody::Builtin` uses the canonical core
symbol and retrieves its scheme there, without looking up a caller-local name.

Indexed application already has resolved references. The three legacy
`resolve_expr` calls in shared application are now restricted to the legacy
path. Legacy compilation and its cache remain available. Indexed resolution,
provider transfer, inference, the solver and specialization remain shared
where appropriate. Static inspection found no legacy resolver call on the
normal indexed path. The remaining `resolve_item` and `resolve_expr` calls
belong to the explicit legacy branches and comparison tests.

Verification passed 26 library and 330 indexed regression tests, with no
failures (91.41 s and 84.86 s test time). The feature-free real indexed boot
test passed in 100.06 s wall time including build. A focused test covered
every builtin scheme without local imports; another verified a legacy-defined
template used by indexed compilation against legacy evaluation (48.60 s test
time). The full suite preceded this last added test. `cargo check` and
`git diff --check` passed. E6c has not started.

### E5 investigation and sequence

- `PhoxEngine::new` initializes `indexed_resolution` to false. Boot runs
  core, prelude and std through `run_mod` in that mode. The REPL also calls
  `run_mod`; `run` delegates to it. Only
  `run_with_indexed_resolution` installs the per-compilation selection state
  and restores it and the kind map after the call. Recursive child compilation
  shares the active mode through `run_items`.
- Indexed item inference uses `TypeResolver` and provider transfer. Module/use
  declarations still delegate to existing resolution for tree creation,
  imports and recursive execution. Shared inference, registration, lowering
  and VM execution remain in use. Legacy templates can still require legacy
  application. Indexed application bypasses the legacy specialization cache.
- Indexed compilation state is per invocation. Declaration and
  import indexes and registered environments outlive it. Historical identity
  and redefinition, and incomplete rollback after failed compilation, require
  targeted checks; general transactional rollback and redefinition semantics
  remain separate unless they block activation.
- E5a: test actual entry points and boot with indexed mode, preserving a
  legacy comparison path. Check mode/state restoration and nested modules.
- E5b: exercise existing suites through indexed mode and classify differences
  against confirmed rules. Reproduce and fix blockers individually. Cover
  imports, lexical scopes, kinds, Starlet/trait/MPTC, requires, records,
  caches and repeated submissions.
- E5c: completed. Measured equivalent release boot, REPL and specialization workloads.
  See the [performance report](module-resolution-e5c-performance.md).
  Indexed boot is about 1.47x legacy; diagnostic timing points to repeated
  impl matching during application. Follow-up measurements show the legacy
  cache explains most of the boot gap. Uncached indexed boot was about 5%
  faster than uncached legacy. The user accepts the current boot time.
  Indexed specialization caching is deferred to an independent improvement
  after E6. E5d has not started.
- E5d: switch the default after the gates pass, retain explicit legacy access,
  run full regression including boot and record E6 dependencies. E6 removes
  legacy-only paths and migration scaffolding after dependency review and
  repeats full verification. Shared type/solver and runtime code stays.
  Retain BootFixture as a permanent regression testing facility in E6,
  adapting its legacy-specific parts as needed. Keep real boot available
  independently of fixtures for boot and performance verification.

E4e-4 passed 27 integration and 12 indexed unit tests. Full-suite validation
remains an E5 gate.

### E5d — default activation and E6 dependency review

`PhoxEngine::new` now boots indexed without a feature flag. The same mode
flows through `run`, `run_mod`, the REPL and recursive module compilation.
`eval` and the expression-checking helpers create a default engine and use
the indexed path. `new_legacy` and `run_with_legacy_resolution` remain
explicit comparison entry points. Indexed failures propagate without a
legacy fallback. Module/use registration still shares the existing resolver.

The feature-free public API test booted real core, prelude, std and user
roots, checked the file-backed core parser module and an inline child,
continued after an error, switched explicitly to legacy and back, and
checked evaluation and expression-type helpers. A release REPL session
also returned 41, 42, an unknown-name error, then 41.

Verification on this worktree

- `CARGO_PROFILE_TEST_OPT_LEVEL=2 cargo test --lib default_public_api_uses_indexed_compilation -- --nocapture` passed 1, failed 0. Wall time 203.50 s including 30.60 s build.
- `CARGO_PROFILE_TEST_OPT_LEVEL=2 cargo test --features indexed-regression --lib --test indexed-regression-suite --no-fail-fast -- --test-threads=8` passed 25 library and 330 integration tests, failed 0. Wall time 181.90 s including 13.81 s build. BootFixture remains enabled for this suite, including explicit legacy comparisons.
- `cargo test --doc --features indexed-regression` found 0 doctests, failed 0. Wall time 22.46 s including build.
- The release REPL smoke test passed in 91.83 s including 26.79 s build. `cargo check` and `git diff --check` passed.
- Existing test expectations and route overrides were unchanged. The new test
  observes indexed compilation directly without requiring a feature.

E6 dependency inventory, for review after E5d

| Area | Review for removal | Retain or adapt |
|---|---|---|
| Resolution | Legacy-only expression, pattern and declaration resolution under `src/resolve/`, and legacy branch in `PhoxEngine::infer_items` | `resolve_item` still handles module/use in indexed compilation. Split module creation, import registration and recursive `run_items` from legacy resolution before deleting anything. |
| Type registration | Legacy raw declaration resolution and `legacy_trait_signature` in `resolve/decl_impl.rs` | `register_named_trait` is shared with indexed compilation; keep type/kind, trait, impl and Starlet registration in `typesys/register.rs`, inference environments and solver. |
| Application | Legacy name-based branches of `typesys/apply_trait_impls.rs`, `SpecializedCache`, cache checks and legacy-only re-resolution | Keep the expression traversal, indexed dispatch, `matching_impls`, `specialize_impl`, record construction and `api/candidate_application.rs` where used by indexed application. |
| State and adapters | `indexed_resolution` switching, `new_legacy`, explicit run wrappers and legacy-only compatibility helpers such as `clear_shadowed_prelude_aliases` | Keep indexed overload state, provider transfer, `indexed_starlet_candidates`, type kinds, declaration/import indexes and the shared module/symbol tables. Verify each dependency before removal. |
| Tests and features | Legacy comparison-only tests in `api/shadow_tests.rs`, switching assertions and legacy performance mode | Preserve language regressions and BootFixture. Adapt `indexed-regression`, `api/indexed_regression.rs` and `tests-support/indexed_suite.rs` to permanent indexed-only testing. Keep real boot and performance measurement; remove or adapt legacy-only benchmark paths. |

This inventory does not remove legacy code. The default remains reversible
through the explicit legacy APIs until E6.

### E5a — entry-point verification and revised application

The indexed boot probe now exercises core, prelude, std, the user root,
child modules, and switching back to the legacy path. The default remains
legacy. The probe originally exposed missing deferred record evidence in
core::iter::collect. Retaining impl selections across templates was removed
in favor of selecting at application time within the resolved candidate set.

Indexed references retain declaration candidates and, for methods, the
inferred trait head (including parameters absent from the member type).
This is type information, substituted with the surrounding template.
Starlets are selected within the attached declarations. Trait records select
one impl for the complete head and build all fields from it. No impl handle,
template substitution or indexed specialization cache is stored. The
legacy cache and its behavior remain separate.

The subsequent indexed boot failure for `pp` was a name-resolution gap.
The legacy resolver exposes members when importing their trait; indexed
lookup had only looked for separately imported member names. This affected
`core::parser::ptoken` through the re-export of Pretty. The indexed lookup
now includes members of imported traits, including re-exports, and supports
the owner of an impl body. This gap predates the application redesign in
the indexed resolver; it was not caused by builtin registration.

The temporary solver site map carries inferred method heads to the typed
expression, not impl identities or specialization substitutions. It is
scoped to the compilation. Residual filtering and generalization rules
remain unchanged. Indexed boot and focused regression results are recorded
in the E5a verification entry below. No default switch or E5b work has begun.

E5a verification:

- `cargo test --lib indexed_boot_and_entry_points` passed with indexed
  boot enabled for core, prelude, std and the user root, including child
  modules and switching back to legacy.
- The focused candidate application, indexed selected application, indexed
  trait record, multi-parameter application and resolved overload solver
  suites passed (7 tests). They cover restricted candidates, hidden MPTC
  parameters, independent polymorphic uses and multi-stage templates.
  The indexed application test also poisons the legacy cache and verifies
  that indexed application ignores and preserves the entry.
- The method-head type variables remain subject to the existing type
  substitution operations. Residual admissibility is tested separately.
- `cargo test --no-run`, `cargo check` and `git diff HEAD --check` passed.
- Full regression execution remains an E5b/E5 activation gate.

### E5a review follow-up — trait member polymorphism

The impl resolver includes the impl head's own member alongside visible
overloads, deduplicates IDs, and resolves lexical bindings first. Structural
tests cover qualified impl heads, explicit imports, wildcard re-exports and
shadowing.

Trait heads must have all their parameters appear in the union of member
types. Member-local polymorphic variables are allowed, including in
Functor, Applicative and Monad. The attempted stricter equality check was
withdrawn. Each registered member scheme quantifies its own variables as
well as the head variables.

Indexed method application selects the impl by the inferred trait head and
passes both head and expected member-type equalities to the same impl
specialization. This preserves member-local type information without
sharing instantiations. No selection persistence or indexed cache is used.

Verification passed: indexed boot and entry points, legacy startup and trait
well-formedness, impl-owner scope tests, candidate restriction regression,
and HigherE5 evaluation in both paths. The HigherE5 test also checks the
specialized member expression against two distinct expected types.
`cargo check` and `git diff HEAD --check` passed.

### E5b — indexed regression verification (historical)

The commands and feature names in this historical section describe the former setup.
Use the E6e commands above for current regression testing.

The `indexed-regression` feature is opt-in. It boots core, prelude, std and
the user root through indexed compilation and asserts the recorded paths.
The default build still uses legacy resolution. The regression fixture
captures a real boot and restores independent module trees, symbol and
inference contexts, indexes and VM globals for each engine. Explicit
`new_legacy` and `run_with_legacy_resolution` remain available for comparisons.

Run all existing integration test sources together without duplicating them:

```sh
CARGO_PROFILE_TEST_OPT_LEVEL=2 cargo test --features indexed-regression --lib --test indexed-regression-suite --no-fail-fast -- --test-threads=8
cargo test --doc --features indexed-regression
```

Final results were 24 library tests and 330 integration tests passed, zero
failed. There were no doctests. The suite includes structural tests and
explicit legacy comparisons as well as indexed execution. Tests exercise
successive submissions, mode restoration after failure, and switching to
legacy. General rollback and redefinition semantics remain separate.

Findings and resolutions:

- Automatic prelude/std imports were treated like user wildcard imports,
  causing local names such as `id` to conflict. Compiler-installed imports
  now have lower priority than local declarations; explicit wildcard
  conflicts remain recorded. Explicit imports superseding an automatic
  alias update the shared module registration without changing indexed
  reference selection.
- The expression-checking entry point lacked indexed compilation state.
  It now uses the same scoped state as indexed submissions.
- Indexed resolution reports unknown names and duplicate bindings earlier.
  Diagnostics retain the corresponding error categories. A trait member
  with no applicable overload reports `NoMatchingOverload` in the indexed
  path. The legacy diagnostic remains covered separately.
- A structural test of frozen routes explicitly uses the legacy path when
  referring to a retired provider. Indexed compilation continues to reject
  that provider, as covered by the indexed compilation tests.

No implementation-selection retention or indexed cache was restored.
Performance comparison and default activation remain E5c and E5d.
No transactional rollback or new REPL redefinition policy was introduced.

E5b review notes:

- Fixture restoration clones value-owned type, scheme, index and VM code
  data, rebuilds module parent links, and creates fresh shared cells for
  each module's symbol and inference environments. Clones obtained from
  the restored engine still share that engine's environment cells.
- Explicit wildcard imports and implicit prelude/std imports currently
  conflict for distinct providers in the same namespace. The conflict is
  retained through re-export. Local declarations and named imports take
  precedence over implicit imports. The relative priority of explicit
  wildcards and implicit imports needs a specification decision if this
  behavior is to change.
- `clear_shadowed_prelude_aliases` bridges the shared legacy module
  registration table. It checks the indexed implicit target and the count
  of named explicit bindings, but the table does not record alias origin.
  An explicit named binding is protected by the count; an alias also
  exposed by an explicit wildcard can still be replaced when a named
  import supersedes it. Revisit this compatibility helper in E6 when
  removing legacy registration dependencies.

## Current state

- Stage 0–3 groundwork and Stage 4 / Step B are committed through `305aa15` (`feat: complete Step B declaration and import indexes`) on `codex/module-refactor`.
- Stage 4 / Step A established the language rules. Follow those rules when the legacy resolver differs, including where its behavior depends on processing order.
- Step B, Step C1–C5, Step D1–D5 and Step E1a–E1c are complete. E1d handoff design is recorded below. The legacy resolver remains on the compilation path.

## Step B results

- `DeclarationIndex` identifies declaration occurrences by module and occurrence number. It retains historical IDs while tracking active declarations. Repeated REPL submissions accumulate declarations, while redeclaring a submodule retires its previous active tree.
- `ImportIndex` records bindings, resolved providers, and routes through re-exports. Binding IDs include a generation for replaced modules. Previous bindings and routes remain available to existing imports.
- Explicit imports and wildcards are resolved during index construction. Provider queries use stored results. Multiple routes to the same declaration retain their provenance without becoming conflicts.
- Namespace-specific conflicts, module alias conflicts, unresolved paths, and cycles are recorded as index information. They are not emitted as compiler errors. Same-root cycles are allowed; reachable providers are retained.
- Trait member occurrences retain their owner. Starlet overloads remain supported. Selection based on types or constraints is deferred.
- `routes_by_binding` was removed in favor of reading usable routes from stored resolution results. Provider slices remain indexed for the existing API.

### Implementation map

- `src/api/discovery.rs` contains the index types and lookup APIs.
- `src/api/discovery/import_resolution.rs` builds the import and module scopes, follows re-exports, and records issues.
- `src/api.rs` builds the indexes before `run_items()`. `src/repl.rs` routes submissions through `run_mod()`.
- `indexed_reference_candidates()` is still a transitional API. It does not implement lexical scope or final reference selection.

### Rules to preserve in Step C

- Resolve lexical bindings at the reference site before global names.
- Keep declaration namespaces separate. Explicit imports take precedence over wildcard imports in the same namespace. Distinct competing declarations are recorded as conflicts; repeated paths to the same declaration do not create a conflict.
- Keep module aliases separate from declaration namespaces. An ambiguous module alias has no single expansion.
- Preserve trait member owners and Starlet overload candidates for the later selection phase.
- Same-root cycles alone are permitted. Preserve reachable providers while retaining cycle diagnostics.
- Name resolution recognizes later declarations within a module. Type inference and evaluation retain their existing forward-reference behavior for now. General forward references and mutual recursion are separate language features for future consideration.

## Step C1 results

- `src/reference_resolution.rs` provides namespace-aware lookup and path lookup. Results distinguish declarations, overloads, candidates, conflicts, and missing names.
- `DeclarationIndex::ids_in_namespace()` provides namespace-filtered access to indexed declarations.
- `Symbol::Method` distinguishes trait member references from lexical `Symbol::Local` bindings. The legacy trait member key helper remains unchanged for existing type and implementation maps.
- C1 does not implement lexical scope resolution, type-directed member selection, or compiler integration. The lookup API can see later indexed declarations without changing inference or evaluation order.

## Step C2 results

- `src/reference_resolution/lexical.rs` resolves expressions and patterns with nested lexical scopes. Nonrecursive initializers precede binding, while recursive bindings are visible in their initializer. Match arms and blocks have independent scopes.
- Lexical references use `Symbol::Local`, following the existing type environment and lowering model. Lowering searches the binding stack from the end. Repeated names in one pattern retain legacy behavior, with the last binding visible.
- `Symbol::WithCandidates` attaches method and Starlet declaration IDs to the AST reference. No traversal-order side table or separate lexical IDs are retained. The IDs refer to the declaration-index snapshot.
- `WithCandidates` is not yet consumed by `InferCtx`, Starlet or impl environments, or lowering. The later type-phase connection must translate/select candidates consistently with existing symbol keys and trait ownership. Lowering rejects unresolved candidates.
- Ordinary symbols precede trait members in successful legacy lookups. A Starlet sharing the exact canonical symbol with a value is preferred by legacy inference. Different providers across namespaces and Starlet/member overlaps without a settled rule return `NamespaceOverlap` for investigation. Legacy declaration-order failures, including a panic when a trait member precedes a same-name value, are not language rules. Cross-namespace policy remains open where no rule is established.
- C2 leaves type annotations, trait records, declaration bodies, and compiler integration for later work.

## Step C3 progress

- `TypeResolver` in `src/reference_resolution/types.rs` resolves raw type expressions, trait heads, type and trait definitions, impl bodies and Starlet bodies. It uses the declaration and import indexes and reuses `TypeDef`, `NamedImpl`, and `NamedStarlet`. `NamedTrait` retains resolved member types.
- Expression annotations and trait records are resolved after C2 lexical resolution. The supplied `TypeContext` is used for fresh variable IDs only. Type variables are shared within the appropriate declaration or expression scope.
- Impl member names are checked against the indexed trait owner. Type checking, impl overlap checks, overload selection, type-environment transfer, and compiler integration remain deferred.
- The existing parser can discard an annotation inside parentheses such as `(x : Int)` when the outer atom has no annotation. C3 resolves annotations present in the AST. Parser behavior is unchanged.
- C3 scope review matches the legacy map boundaries. Type definitions copy declared parameters per constructor argument and trait definitions copy them per member. Undeclared variables introduced in those copies remain separate. An impl shares one map across its head and member expressions. Each Starlet starts a fresh map. Expression annotations and trait records share the supplied map across nested expressions.
- Allocate IDs from the same `UnifiedContext.ty` used by subsequent inference. Independent or cloned contexts can allocate overlapping IDs. Resolved ASTs and `TypeParameters` must stay with their allocating context or have all IDs remapped before handoff. Existing inference still performs generalization, instantiation, and impl-head protection. These steps are not connected to C3 yet.

## Step C4 progress

- `TypeResolver::resolve_module_tree` assembles C2/C3 results into resolved module items. It handles inline modules and accepts discovered source items for file-backed modules. It performs no file loading or execution.
- Module-level pattern bindings use canonical global symbols. Each top-level item starts a fresh type-parameter scope. Imports remain source declarations with their bindings supplied by the existing index.
- The separate resolved item representation retains trait definitions and item constraints. Already resolved declarations and missing discovered modules are reported as errors. Compiler integration and type inference remain deferred.
- `ResolvedItem` and `ResolvedItemBody` are a transitional boundary for standalone resolution and shadow comparison. The source `Decl` has no resolved trait variant. The wrapper reuses existing expressions, statements and named declaration types. Revisit the final representation when adapting the type phase; it is not a new permanent source AST.
- Resolve each REPL submission against the current index and only its newly parsed items. Existing imports retain their provider routes across submissions and module replacement. Ordinary references in the resolved AST carry canonical paths, while occurrence identity remains in the indexes. A later type-phase adapter must account for historical providers sharing a path with a redefinition.

## Step C5 results

- `tests/reference_module_pipeline.rs` checks complete standalone resolution across modules and re-exports. It verifies canonical constructor paths, trait owner IDs, Starlet candidate IDs, resolved annotations and trait records.
- Diagnostic tests check missing names and import conflicts with their provider IDs. Existing lexical, type, module and REPL tests cover the individual boundaries.
- These tests exercise the standalone resolver. Step D adds legacy comparison. Compiler integration remains a future step.

## Step D results

- D1 defined a limited semantic comparison of selected references. D2
  (`988ada7`) added test-only index construction and legacy observations in
  `src/api/shadow_tests.rs`. Legacy items are captured immediately after
  resolution, before inference. Inference and registration still run between
  items. Items after a failure are unobservable.
- D3 (`240ce69`) covered imports, re-exports, aliases, wildcard imports,
  lexical shadowing, constructors, trait members, Starlets, type names, type
  variable sharing, forward references and REPL redefinition.
- D4 (`f32873d`) recorded the classifications in
  `docs/design/module-resolution-shadow-findings.md`. Explicit imports take
  precedence over wildcards under Step A. Legacy relative lookup can construct
  a path for an unknown name. Legacy symbols cannot expose candidate sets or
  historical declaration occurrences.
- D5 verifies the focused comparison and structural tests and records the
  remaining integration work. No new resolution path is connected to compilation.

### Step E1d: handoff design

E1a/E1b validate uniqueness within each input before discovery/compilation.
Duplicate trait members within one owner and repeated pattern bindings are
errors. Starlet overloads and same-named members of different traits remain
allowed. E1c verifies ordinary canonical symbols against existing environments.

- **Ordinary declarations:** the resolved `Symbol::Unique` is already the
  key for `InferCtx::get_type_scheme` or `get_kind`. A type and its constructor
  can share that symbol because the environments are separate. The resolved
  AST context determines which environment to query. No declaration ID is needed
  for ordinary inference or lowering under the module uniqueness rule.
- **E2, imported providers:** lookup and re-export resolution already return
  final `DeclarationId` values. Use `DeclarationIndex::get` to obtain the
  declaration's module, namespace and canonical symbol. Query the provider
  module's `InferCtx` for the scheme or kind using that symbol. The existing
  `module_infer_ctxs` is keyed by module path; the legacy path can also copy
  information into the importing context. The E4 transfer proposal is below.
  Do not derive the provider
  from the local alias. `ImportIndex::routes_named` retains binding routes for
  diagnostics; a re-export may rename the provider. Missing or not-yet-registered
  type information must be handled separately from successful name resolution.
- **E3, trait members:** `Symbol::WithCandidates` carries declaration IDs.
  Retrieve each declaration's `owner`, `module` and `name` through the
  declaration index. The legacy trait registry uses
  `Symbol::trait_member(name)` (a `Local` symbol), and each member scheme's
  primary constraint contains the canonical trait head. Query the provider
  module's `get_trait_member_schemes` and match the primary head to the owner.
  This maps identities to existing schemes; inference still selects by type and
  constraints. Do not pass `Symbol::Method` directly to the legacy environment.
- **E3, Starlets:** candidate IDs identify source occurrences and their canonical
  symbols. `StarletEnv::get_by_name` returns typed templates by symbol, but
  contains no declaration IDs. Multiple occurrences can share a symbol, so
  that lookup alone cannot identify one occurrence. E3 must establish the
  occurrence-to-template association at registration or otherwise preserve the
  candidate set when adapting to existing inference. Keep the typed body with
  its scheme for later specialization. No overload selection is done by name
  resolution.
- **Lifetime:** declaration IDs are needed for lookup, candidate sets, owner
  checks, import routes and diagnostics. Ordinary references can discard them
  after resolution to canonical symbols. Overloaded references retain IDs
  through the E3 adapter until candidates are mapped to schemes and bodies.
  IDs refer to the associated index snapshot, not VM globals. Use the inference
  context that allocated type variables or explicitly remap them.

The REPL's historical redefinition semantics remain undecided. Existing index
history and retired import routes are still used by structural tests; no
history removal or runtime identity guarantee is implied here. Nonconflicting
incremental submissions remain supported. Cross-namespace precedence remains
open where no rule has been agreed. E2 provides a read-only lookup; E3 remains
deferred.

### Step E2: provider type lookup and inference handoff

`PhoxEngine::provider_type_info` reads the defining module's current
`InferCtx` using the indexed canonical symbol. It returns a `TypeScheme` for
values and constructors, or a `Kind` for type constructors. It reports
unknown, inactive, unsupported and missing information separately. Traits
and Starlets remain for E3. A unit test indexes declarations without
registering types and checks `MissingTypeInfo` for both environments.

**E4 connection proposal:** retain the existing symbol-keyed inference
environment. Register the required imported schemes and kinds in the
importing module's `InferCtx` under the provider's canonical symbol, as the
legacy `resolve_symbol_absolute` does. The resolved AST already contains that
symbol. `infer_expr` and constructor-pattern inference query the current
context's `get_type_scheme`; direct provider lookup there would require
changing those paths and their environment assumptions. Keep the provider
lookup at the resolution-to-inference boundary.

Collect providers actually referenced, with their namespaces, while resolving
or recover the unique ordinary declaration from its canonical path and
namespace at the boundary. Avoid copying every wildcard export. Preserve the
original provider symbol across aliases and re-exports. Skip local declarations
already registered in the same context. Report missing information separately
from an unknown name, including forward references whose types are not yet
registered. Preserve existing inference/evaluation ordering.

Copy the scheme as stored, including quantified variables and constraints.
Existing inference calls `Scheme::instantiate` with the engine's unified
context at each use; do not instantiate when importing. Resolved type
variables must be allocated in that context or explicitly remapped. Kind is
copied directly and has no type-variable IDs. `generalize` consults the
current environment's free variables, so keep scheme quantification intact.
Test polymorphic imports at multiple types, constructor patterns, type kinds,
alias/re-export paths, and missing information when E4 connects the path.
No historical type lookup or failed-input rollback is promised here.

### Step E3: initial candidate adapter

`PhoxEngine::overload_candidates` maps resolved member IDs to existing
schemes using the owner in the primary trait constraint. For Starlets,
`StarletCandidates::register` associates a typed template with its declaration
ID while the source occurrence is known. A symbol alone cannot distinguish
same-name overloads. `OverloadCandidate::inference_scheme` projects schemes
for the existing overload constraint solver and retains the typed Starlet
body and ID in the candidate.

The adapter is standalone. The compiler does not yet register these
associations or consume `WithCandidates`. When connecting the new path,
preserve candidate identity through implementation application. The legacy
application path searches by symbol and must not silently widen a restricted
candidate set. E4 connects the compiler path.

**E3 verification and application adapters**

- Associate the ID with the typed Starlet template while compiling that
  specific source item. The name check in `StarletCandidates::register` is
  a consistency check only. Never reconstruct the association from names,
  types, or the order of `StarletEnv::get_by_name`.
- `constrain_overload_candidates` uses the existing solver with the full
  constraints of each supplied candidate, including the primary trait bound.
  It returns the selected ID for sufficiently constrained types.
  `apply_overload_candidates` uses only the supplied candidates and returns
  the selected ID, owner and expression. Trial unification uses a copy of
  the type context.
- `apply_trait_record` selects one complete impl using the canonical trait
  head and record type. All fields come from that instantiated impl. Tests
  cover two impls with distinct head-dependent field types and a different
  trait with the same member names (updated in E3a).
- Standalone tests restrict Starlet and trait candidates, check constraints
  and application, and verify the selected body and owner. Starlet tests
  supply source-paired typed fixtures explicitly.
- E4 must register IDs at the actual typing point, attach and retain candidate
  sets on resolved expressions, and use the selected ID during application.
  Add end-to-end tests for imported/re-exported overloads, restricted candidates,
  and trait records. Recursive application of selected bodies and cache keys
  must also respect candidate identity. The legacy cache and application
  paths remain unchanged until that connection.

### Step E3a: trait well-formedness

Both the legacy and standalone type resolvers reject trait head parameters
absent from the union of member types. The shared check operates on
`RawTrait` before allocating type variables. Parameters may be distributed
across members; ADT parameters may remain unused.

The E3 record fixture now uses head-dependent function types and distinct
implementations. E3c–E3e remain open. No compiler-path
integration of the candidate adapter has been performed.

Verification: the trait, trait well-formedness, reference types, overload
candidates and candidate application test targets passed (28 tests).
`cargo check` and `git diff --check` passed.

### Step E3b: impl validation

Both resolvers validate impl arity and member names using the shared
signature check. The legacy resolver reads the arity and members recorded
in the defining module and the standalone resolver reads the index.
Missing, duplicate and unknown members
are rejected.
Impl registration checks whether independently freshened heads unify
for the same trait. Residual requirements do not disambiguate overlapping
heads. The legacy resolver also checks before inferring the body.

The existing solver and residual constraint handling are unchanged.

### Step E3c: resolved overload constraints

The standalone adapter creates a resolved overload constraint with each
declaration ID paired with its projected scheme. The existing overload
type-matching and instantiation logic is shared. Narrowing preserves the
IDs, and `solve_with_residual_and_selections` reports the selected ID
and caller-provided site ID. Ordinary solver calls reject resolved overloads
with `UntrackedOverloadSelection` before processing them.

In `infer.rs`, a single impl-member match emits the primary bound and its
requirements. With multiple matches, the legacy overload solver selects an
impl member scheme and emits only its requirements. Its head is already
represented by the selected impl. Trait records similarly emit one bound
for the whole record.
For trait references, the adapter looks up impl member schemes using the
resolved trait owner, pairing each scheme with the member declaration ID.
Multiple impls may therefore carry the same declaration ID. Starlets retain
their occurrence-specific templates. The original singleton/overloaded
distinction survives narrowing, so primary and requires constraints are
emitted as in the legacy inference path. The legacy path is unchanged.
Selection identifies a declaration, and application must also wait for
the residual constraints to be resolved.

Site IDs must distinguish reference occurrences in the caller's inference
run. When integrating polymorphic instantiation or copied ASTs, the caller
must maintain the mapping to the corresponding expression instance.
E3d–E3e and compiler-path integration remain open.

### Step E3d: shared implementation application

The legacy application path and the standalone candidate adapter now share
impl matching, specialization and record-type construction in
`typesys/apply_trait_impls.rs`. Legacy lookup remains unrestricted as before.
The adapter restricts matching to the resolved owner and checks the head.
The standalone overload adapter delegates type selection to the existing
selection-aware solver, then applies only the selected occurrence. Trait
records still select one whole impl. Compiler-path integration remains E4,
and the full compatibility and candidate-restriction checks remain E3e.

### E3d review: multi-parameter trait application

The selection-aware solver compares impl-derived member types, but reports
only the member DeclarationId and site. Different impls of one trait member
share that ID. The standalone application adapter instantiates the trait
declaration again, solves its primary bound, and looks up an impl by the
reconstructed head. It does not carry the selected impl's instantiated head
or substitution across the boundary.

The split-parameter test covers a trait with `foo : a -> Int` and
`bar : b -> Int`. With distinct first and second arguments, the tested
unique matches agree with the applied bodies. When two impls have the same
first argument, the first member remains ambiguous and application rejects
it. These tests establish those cases, not an identity guarantee across
arbitrary inference contexts. No mismatched body was observed in them.

**E4 proposal, pending design review.** Return the selected member ID
together with the instantiated impl head and the type information needed
to identify its impl. Carry this information through residual solving and
polymorphic instantiation, and expose an application entry point consuming
the selection directly. Reuse the existing impl specialization code without
rerunning overload selection or already discharged constraints. Preserve
site/instance mappings when ASTs are copied, including recursive
application. Cache entries must distinguish the selected candidate/impl
and specialization type, or bypass the cache when that identity is unavailable.
Validate these properties when E4 connects the compiler path. The standalone
adapter still reselects today.

### Step E3e: compatibility and candidate restriction checks

The standalone tests compare selected trait members, Starlets and complete
trait records against the legacy application path. Distinct bodies identify
the chosen owner, overload and impl. Restricted candidate lists are checked
in constraint solving and application, including a deliberately conflicting
legacy cache entry. The record tests include multiple impls and another
trait with the same member names. Multi-parameter ambiguity and solver
residual/site tests remain in their dedicated tests.

These checks exercise the standalone adapter. They do not establish
compiler-path integration or selection-aware recursive caching. The E4
handoff above remains open.

### Step E4: initial opt-in ordinary-value bridge

`PhoxEngine::run_with_indexed_resolution` enables the indexed resolver for
ordinary expressions and top-level single-variable bindings. It resolves
with the engine's type-variable context, copies referenced external provider
schemes into the importing inference context, and uses the existing inference,
registration, lowering and VM stages. Top-level symbol bindings are registered
for subsequent legacy submissions. The default `run` path is unchanged.

At E4a this was an intentionally limited first connection. Source declarations,
top-level destructuring, type annotations, trait records and overload
references were rejected. E4b extends this subset as described below.
The existing failed-compilation state/rollback limitation still applies.
Tests cover closures, local blocks, qualified imports, constructor patterns,
legacy follow-up input and unsupported cases.

Next connect declarations and module trees, then add selection-aware inference
and application for trait members and Starlets. The E3d review records the
required site/instance and cache identity work. Keep this path opt-in until
compatibility and regression checks support broader activation.

### E4 review: provider identity and binding order

`ids_at_path` reads the active index, but returns all namespaces and cannot
recover an earlier import route's identity from a canonical symbol. A
Value/ValueConstructor collision must not be resolved with `find`. The
opt-in resolver now records the IDs selected during lookup. The bridge
checks their active status before reading the provider's scheme. An import
retaining a retired ID is rejected because the symbol-keyed type environment
cannot supply its historical type safely.

Legacy `Let` resolves the RHS before registering the pattern in SymbolEnv.
Legacy `LetRec` registers the pattern first. The indexed path resolves the
RHS and pattern in those respective orders using the index, then installs
the top-level symbol before inference. The existing inference code handles
the recursive type binding. Failed-compilation rollback remains out of scope.

Canonical symbols synthesized by the parser are checked directly against
active declarations. They are not resolved through imports again. Source
references retain the IDs selected by lexical lookup. Ordinary initializers
cannot use a declaration from the current input until its type has been
inferred, even if an older REPL scheme shares its symbol. A `LetRec` may use
its own binding. This check applies to the opt-in path only.

For the latter part of E4, consolidate the bridge's AST validation traversal
with resolver traversal as syntax support grows. Consider collecting provider
information directly during resolution for both validation and type transfer.
Avoid maintaining independent expression visitors as the supported subset
expands.

### Step E4 substeps and E4b implementation

| Step | Scope | Status |
| --- | --- | --- |
| E4a | Initial ordinary values and expressions | Committed as `1cf622e` |
| E4b | Declarations, module trees and type information | Complete |
| E4c | Trait member and Starlet inference and constraints | Complete |
| E4d | Selected implementation application, cache and trait records | Complete |
| E4e | Temporary bridge cleanup and integration verification | Complete |
| E5 | Gradual activation and regression checks | Not started |
| E6 | Remove the old path | Not started |

E4b keeps `run` on the legacy path and extends the opt-in bridge.
Module and use declarations reuse the existing resolver for module creation,
implicit prelude, imports and child execution. Child items enter the opt-in
compiler recursively at the declaration point. Type and constructor schemes
are registered at the item boundary. Resolved trait heads and members share
the same type variables, and both paths use the same trait registration
helper. Impl and Starlet definitions reuse existing inference and registration.
Each indexed Starlet occurrence is paired with its typed template at
registration, using the source order of newly appended index occurrences.
Templates from earlier legacy-only submissions have no such association.
E4c must handle those explicitly without reconstructing identity from names
or types. References requiring overload selection and trait records remain gated.

The resolver records provider IDs for type and trait names as well as values
and constructor patterns. The bridge checks active identity, transfers
external kinds and schemes without instantiation, and checks trait metadata
in the defining module. Local types can refer to themselves without requiring
an already registered kind. Ordinary values remain subject to the pending
binding check. Existing inference controls type availability and recursion.

Global destructuring lowers each binding to a match projection. The VM stores
global code and evaluates it on access, so these projections follow the
ordinary global evaluation model. An unused bound projection does not run.
A failed match reports the existing non-exhaustive match error on access.
Patterns with no binders are checked with the batch's top-level expressions,
since they have no global access point. RHS evaluation can repeat across
accesses, as with other globals. No sharing or memoization was added. The
existing global lowering is shared by both compiler paths.

Focused integration tests cover modules, aliases and re-exports, annotations
and mismatch, type and constructor registration, trait/impl and Starlet
declarations, recursive values, destructuring and match failure, source
ordering and legacy follow-up submissions. E4c and E4d still need the
candidate-selection, application-site and cache work described in the E3
handoff. Failed compilation rollback and incremental redefinition remain
separate issues.

The E4b follow-up checks local forward type references and previous REPL kinds.
For types declared in the current input, the bridge records the kind derived
from the parameter count by declaration ID before executing modules. This
prevents a forward reference from transferring an older symbol-keyed kind.

### E4c (in progress)

Indexed overload references now create resolved constraints from the exact
candidate IDs. The existing residual solver reports selections to a per-run
collector; expression sites retain their IDs through representation and
substitution. Legacy submissions also associate Starlet templates with source
occurrences at registration, so indexed submissions can use previously loaded
Starlets without matching names or types afterward.

Application is still gated when indexed overload sites occur: E4d must consume
the selected results, preserve the implementation context and handle site
identity across polymorphic instantiation and AST copies. Deferred overloads
cannot yet cross ordinary let generalization; this is reported explicitly.
Trait records remain gated. The normal compilation path remains available.

Legacy Starlet metadata failures are recorded without affecting legacy
compilation. A boot audit checks every active indexed Starlet against the
legacy template environment, including occurrence associations on later
submissions. Indexed compilation still reports missing templates on use.
The application guard checks sites allocated within each compilation call.
A child with no overloads can finish even when its parent has an earlier site.

The E4c inspection tests run the actual indexed resolution, inference and
solver without lowering or evaluation. They inspect the schemes passed to the
solver and the selected declaration IDs, including qualified references and
child modules. They also cover ambiguity, no match, deferred let
generalization and restoration of the opt-in state after failure.

### E4d handoff

- A trait member declaration ID and the selected impl are separate identities.
  Retain the solver's selected impl and the types needed for specialization
  and use them during application.
- Avoid searching or selecting candidates again by name or type.
- Preserve site IDs through type normalization and substitution. Give
  independent polymorphic instantiations distinct selection identities.
- Preserve the existing residual constraint rules. Ordinary `let` and
  `let rec` propagate residuals to their caller and fail if they cannot be
  resolved. Only `*let` and `impl` retain requires in schemes under the
  existing `filter_residual()` rules.
- E4d-2 must manage the lifetime of selection information and its mapping
  across instantiation without introducing overload generalization.
- Include selected declaration and impl identity in SpecializedCache keys.

### E4d-1 — selection information

Registered impls now have an immutable shared handle. Handle equality and
hashing use allocation identity, which remains valid while a handle is held.
The member scheme retains the quantified variables of the full impl scheme.
The solver instantiates the winning scheme in the real context and returns
the substitution for those original variables alongside the declaration and
impl handle. Trial contexts only return matching indices.

Resolve the substitution's values through the real context after subsequent
unification. A selection may still have residual constraints. Repeated
observations of a site check the declaration and handle and reconcile the
substitutions by unification.

The application guard remains in place. The existing application and cache
paths have not been connected to these selections.
Constructor schemes remain registered in source order. Existing inference does
not perform kind checking, and this does not add it. The temporary kind map
is restored after the opt-in run, including on error.

A direct test retrieves Starlet templates by ID for two same-name
declarations and checks their types and bodies, then adds a third declaration
in a later submission and verifies the original associations. A legacy-path
test also exercises top-level destructuring and match failure.

Module discovery recursively inserts both inline and file-backed children,
including nested modules, into `discovered_module_items`. The kind collection
therefore covers each discovered module's own items without another recursive
walk. The forward-reference test checks an inline child and a nested inline
child against later declarations in their enclosing modules.

### Step E1e: incremental state and history

**Current behavior and dependencies**

- `run_mod` discovers the new input, appends source declarations and imports,
  then runs the existing compiler. Earlier nonconflicting declarations remain
  available. The declaration index's `by_module` stores occurrences and
  `active` maps module/namespace/name to the occurrences used by lookup.
  Ordinary names replace the active list on redefinition; trait members and
  Starlets extend it. Redeclared submodule trees are removed from `active`.
- `DeclarationId` indexes the occurrence list. Keeping old entries preserves
  old IDs after replacement. This is history support, beyond what disjoint
  additions alone require. `get` and import routes depend on it. The active
  lookup map also separates current bindings from retained occurrences.
- `ImportIndex::by_module` retains earlier bindings and appends new ones in
  the same module. Resolved providers and routes for existing bindings are
  reused during rebuild. This preserves earlier import decisions, including
  wildcard expansion at import time. Freezing an import is useful even for
  nonconflicting additions to its provider.
- `generations` distinguishes binding occurrences after a module tree is
  replaced. `retired_bindings` retains old bindings, providers, declaration
  routes and module routes for old IDs. The builder's `previous` index and
  `binding`, `providers`, `routes_named`, and `module_routes_named` depend
  on this history. `tests/module_import_index.rs` exercises old routes across
  module replacement; `tests/module_declaration_index.rs` checks old IDs
  remain addressable.

**Simplification options and timing**

For disjoint additions, current declarations, current import bindings and
their resolved routes suffice for name lookup. Append new entries and preserve
existing import results. Historical occurrences and retired generations serve
replacement and references to replaced modules. Their removal would change
the current public index API and structural tests. Defer removal until
incremental redefinition and the lifetime of old compiled code are specified.
At that point, consider keeping only current bindings for ordinary compilation
and retaining snapshots only where the incremental contract requires them.
Do not assume that an old ID can retrieve a historical type scheme from the
current symbol-keyed type environment. E2/E3 should use current provider
information under the module uniqueness rule and leave historical transfer
semantics open.

Current state is updated before compilation succeeds. Failed-input rollback
and synchronization with the legacy environments remain deferred. No changes
to REPL redefinition, index storage, or runtime globals are made in E1e.

### E4d-2 — selection lifetime

Indexed inference consumes each resolved SiteId when freezing selections into
typed expressions. Pending and selected states are mutually exclusive. The stored selection holds the declaration, optional impl
handle and template-variable substitution. Only substitution values are
visited by type substitution, representation and free-variable collection.
For `*let` and `impl`, residual admissibility is checked on the typed target
before selections are attached, preserving the previous variable set for
`filter_residual()`. Selections are then attached once, before final
quantification. Selection-only variables are quantified without making new
residual bounds admissible. Trial impl inference uses an isolated selection table.

Ordinary `let` and `let rec` retain the existing residual propagation rules.
Only `*let` and `impl` retain requires under `filter_residual()`. No overload
generalization is introduced. The E4d application guard remains in place.

E4d-3 must apply stored selections recursively using their substituted types
and impl handles. Trait records and cache identity remain for E4d-4 and
E4d-5 respectively.

E4e should review the repeated AST walks in the indexed bridge and consider
sharing existing traversal code as the supported syntax grows. No general
visitor is introduced in E4d-2.

### E4d-3 — direct selected application

Indexed selections now specialize the registered Starlet or the held impl
target with the saved substitution. Nested selections are applied recursively.
The indexed run bypasses the legacy specialization cache. Legacy templates
without selections continue through the existing application path.

The multi-level requires probe compares legacy and indexed `*let → *let →
trait member` and `impl → *let → trait member`. Both retain requires and
reject an unsatisfied Eq bound with MissingImpl during inference. The
selected-application test exercises multiple Starlet occurrences, nested
polymorphic instantiation and distinct MPTC impls.

Indexed trait records remain unsupported until E4d-4. Cache identity and
reuse remain for E4d-5.

The follow-up runs both multi-level requires cases through actual indexed
  application, lowering and VM evaluation, comparing type and value with
  the legacy path. A qualified member test uses two owners with the same
  member name and type. Indexed calls return distinct results; the legacy
  name lookup returns two candidates with identical member types.

Independent indexed environments also verify wildcard imports of both owners
report an ambiguous variable, and importing either owner alone evaluates to
that owner's result (101 or 202, both Int).

### E4d-4 — trait record specialization

The indexed solver records the impl handle and substitution when a trait
bound resolves. A record retains this evidence if resolved at definition
time. Deferred records use the same full-head lookup after the instantiated
requires have been solved. Evidence attached to templates undergoes ordinary
type substitution. All fields come from one specialized impl.

Legacy templates retain their existing application path. A legacy submission
using a deferred indexed record also falls back to legacy application because
legacy inference does not collect indexed evidence.

The indexed trait-record test covers concrete and polymorphic records,
multi-stage templates, impl bodies, multiple records, MPTC, missing impls,
and comparison with legacy evaluation.

The follow-up inspects definition-time evidence for a polymorphic record.
Independent Int and Bool instantiations specialize both the impl substitution
and the nested member selection. Missing requires through direct, nested
Starlet and impl uses produce MissingImpl during inference.

### E4d-5 — indexed specialization cache

The indexed compilation state owns a cache for the duration of one run,
including child modules. Overload keys contain the declaration, optional impl
handle and normalized template substitution. Record keys contain the impl
handle and normalized substitution. These identify the specialized template
under the existing impl uniqueness and constraint satisfaction invariants.
Nested selections are specialized with the same substitution and need no
separate key. The legacy cache remains separate.

Both the reference and key must be closed for lookup. The fully applied
expression must also be closed before its normalized body is stored, so
cached bodies cannot share unresolved inference variables. The cache is
discarded with the indexed compilation state.

The cache test checks actual hits for overloads and records, independent
Int/Bool instantiations, and rejection of open keys and results.

The follow-up MPTC test uses two heads with the same first member type and
distinct implementations. It checks hits for both impl handles and distinct
results. It also poisons prior indexed entries and legacy cache entries before
separate public indexed runs. Both runs return the expected values, leave the
legacy cache untouched, and restore the previous indexed state or clear it
when none existed.

### E4e-1 — expression traversal cleanup

The indexed bridge shares a small direct-expression-child walk between
syntax validation and selection freezing. Block items remain handled at
each call site. Validation keeps pattern checks interleaved with match arms
and preserves its error order. Name resolution retains its separate walk
because it manages lexical scopes and collects providers in resolution
order. No general visitor or changes to registration were introduced.

Validation passed for indexed compilation, selected application, trait records,
lexical resolution and type resolution (20 tests). `cargo check` and
`git diff --check` passed. E4e-2 remains pending.

### E4e-2 — provider and registration boundaries

The indexed item loop now delegates provider validation and type transfer to
`prepare_indexed_providers`, and pre-inference symbol/trait registration and
the impl overlap check to `register_indexed_symbols`. Provider IDs still come
from resolution. Local types, recursive bindings, and forward kind information
retain their existing handling. Inference, Starlet occurrence recording and
the shared `register_item` remain in source order. Module/use processing still
uses the existing recursive path.

Validation passed for indexed compilation, selected application, trait records
and the import index (26 tests), plus the indexed failure/legacy restoration
test. `cargo check` and `git diff --check` passed. E4e-3 remains pending.

### E4e-3 — temporary bridge cleanup

Removed the intermediate binding-symbol vector during registration and the
duplicate normalization of already normalized record evidence. Updated the
bridge module description. Legacy fallback, cache isolation and indexed
compilation state restoration remain necessary for mixed submissions and
opt-in operation. No default-path activation or solver changes were made.

Indexed compilation, selected application and trait record tests passed
(9 tests), along with `cargo check` and the diff check. E4e-4 remains pending.

### E4e-4 — integration verification

The indexed compilation, selected application, trait record, reference module
pipeline, lexical and type resolution, impl validation and trait well-formedness
suites passed (27 tests). The indexed compilation unit tests passed (12 tests),
including multi-stage requires, MPTC cache separation, legacy fallback,
selection identity and failure-mode restoration.

`cargo check` and `git diff --check` passed. This was the focused E4
integration run. The full suite remains for the E5 activation work. The legacy
default and indexed opt-in remain unchanged.

## Verification

- `cargo test -r --test module_declaration_index --test module_import_index --test module_discovery --test module_resolution_baseline` — 26 passed.
- `cargo check` and `git diff --check` passed. The full test suite was not run.
- C1: `cargo test -r --test reference_lookup --test module_declaration_index --test module_import_index` — 21 passed. A final focused reference lookup test also passed.
- C2: `cargo test -r --test reference_lexical --test reference_lookup --test module_declaration_index --test module_import_index` — 27 passed. `cargo check` and `git diff --check` passed. Legacy probes confirmed repeated pattern names select the last binding.
- C3: reference type tests cover declaration bodies, type variable sharing, qualified imports, trait ownership, annotations, and nested types. Reference lookup and lexical tests passed alongside them. `cargo check` and `git diff --check` passed.
- C4–C5: `cargo test -r --test reference_module_pipeline --test reference_items --test reference_types --test reference_lexical --test reference_lookup` — 16 passed. `cargo check` and `git diff --check` passed.
- Tests cover repeated runs, replaced modules, re-export routes, alias and namespace conflicts, trait owners, cyclic paths with reachable providers, and order-dependent precedence cases.
- D5: `cargo test -r --lib api::shadow_tests` passed (8 tests).
- D5: `cargo test -r --test reference_module_pipeline --test reference_items
  --test reference_types --test reference_lexical --test reference_lookup`
  passed (16 tests).
- D5: `cargo check` and `git diff --check` passed. The full suite was not run.

## Performance baseline

Release measurements used three process launches per condition. Each process measured 22 REPL-like `run()` calls, excluding the first two from the response-time median. A temporary measurement build bypassed index construction in `run_mod()` for comparison while retaining discovery and legacy compilation. Instrumentation was removed afterward.

| Measurement | Median |
| --- | ---: |
| Startup, indexed | 29.12 s |
| Startup, index construction bypassed | 25.22 s |
| REPL-like response, indexed | 143.31 ms |
| REPL-like response, bypassed | 0.37 ms |
| Index construction per REPL-like call | 121.57 ms |
| All-module scope reconstruction per call | 66.97 ms |
| Copy of prior binding/generation/retired-binding data | 0.31 ms |
| Index construction during startup | 1.12 s |

Startup varied across runs. The total startup difference cannot be attributed entirely to indexing. Full scope reconstruction is a significant cost for small submissions; incremental updates are a future optimization.

## Next steps

1. **Step E** — pass resolved names to type inference and retire the old path gradually after verification.

## Open issues and boundaries

- Failed `run()` submissions can leave pre-indexed declarations that the legacy execution path never reached. Full synchronization with partially updated environments remains deferred.
- Cross-root cycle rejection is still unimplemented. Same-root cycles are permitted.
- The old resolver, type-environment transfer, and compile execution order remain unchanged. Index diagnostics are not yet compiler errors.
- Index construction currently rebuilds scopes across modules. Avoid broad optimization while implementing Step C unless measurements justify a separate change.
