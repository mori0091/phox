# Module Resolution Refactoring Handoff

## Current state

- Stage 0–3 groundwork and Stage 4 / Step B are committed through `305aa15` (`feat: complete Step B declaration and import indexes`) on `codex/module-refactor`.
- Stage 4 / Step A established the language rules. Follow those rules when the legacy resolver differs, including where its behavior depends on processing order.
- Step B and Step C1–C2 are complete. Step C3 covers type expressions and declaration-side resolution. The legacy resolver remains on the compilation path.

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

## Verification

- `cargo test -r --test module_declaration_index --test module_import_index --test module_discovery --test module_resolution_baseline` — 26 passed.
- `cargo check` and `git diff --check` passed. The full test suite was not run.
- C1: `cargo test -r --test reference_lookup --test module_declaration_index --test module_import_index` — 21 passed. A final focused reference lookup test also passed.
- C2: `cargo test -r --test reference_lexical --test reference_lookup --test module_declaration_index --test module_import_index` — 27 passed. `cargo check` and `git diff --check` passed. Legacy probes confirmed repeated pattern names select the last binding.
- Tests cover repeated runs, replaced modules, re-export routes, alias and namespace conflicts, trait owners, cyclic paths with reachable providers, and order-dependent precedence cases.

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

1. **Step C3 onward** — resolve type expressions and trait, impl and Starlet definitions, reusing C2 for expression bodies. Preserve the Step A rules and forward-reference decision.
2. **Step D** — compare the new resolver with the legacy resolver in shadow mode. Use regression and comparison tests, documenting intended differences against Step A.
3. **Step E** — pass resolved names to type inference and retire the old path gradually after verification.

## Open issues and boundaries

- Failed `run()` submissions can leave pre-indexed declarations that the legacy execution path never reached. Full synchronization with partially updated environments remains deferred.
- Cross-root cycle rejection is still unimplemented. Same-root cycles are permitted.
- The old resolver, type-environment transfer, and compile execution order remain unchanged. Index diagnostics are not yet compiler errors.
- Index construction currently rebuilds scopes across modules. Avoid broad optimization while implementing Step C unless measurements justify a separate change.
