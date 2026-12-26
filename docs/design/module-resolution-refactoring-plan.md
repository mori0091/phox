# Module Resolution Refactoring Plan

## Current roadmap

Stage 0–3 and Stage 4 / Steps A–E4 are complete. E4e-4 is committed
as `96c7f01`. E5a–E5d are complete, including regression, performance and
default-activation verification. E6a–E6c are complete and approved. The indexed
compiler is the sole path. E6d and E6e are complete and approved. E6e.5 is complete (d673257); E6f is complete. The module resolution refactoring is complete.

The original Stage 5 (imported type information) is covered by E1–E4:
provider identity, kind/scheme transfer, candidate constraints, selected
implementation application and cache. E5 verifies the integration in standard
operation. The original Stage 6 (standard prepass and legacy removal) is
split between E5 activation and E6 removal. No separate Stage 5 or 6 remains.
The original migration plan below is retained as history.

### Step E5: activate and verify indexed compilation

E5a — Map and test entry points. Audit boot (core, prelude, std), run_mod,
REPL and recursive module compilation. Provide a minimal test-only way to
exercise the actual indexed path in existing tests, including boot, while
keeping explicit legacy comparisons possible. Check state restoration on
success and failure. Complete when tests demonstrate which path was used.

E5b — Indexed regression and compatibility. Run existing language and module
suites through indexed compilation, covering imports/re-exports, scopes,
types/kinds, recursion/destructuring, Starlet, trait/impl, MPTC, requires,
records and cache. Classify differences against Step A and later confirmed
rules. Fix blocking regressions in focused changes with reproductions.
Investigate REPL redefinition and failed-compilation state; separate blockers
from independent future work. Complete when supported workloads pass and
remaining differences are documented.

E5c — Performance and readiness. Compare equivalent release-mode boot,
REPL and specialization workloads on both paths, recording methodology and
results. Investigate significant regressions before proposing measured fixes.
Complete when no unresolved performance or correctness blocker remains.
The reviewed comparison with legacy caching disabled found no major
indexed-specific regression. Current performance is accepted. Indexed
specialization caching is an independent improvement to consider after E6.

E5d — Default activation. Route normal boot, run_mod/run, REPL and child
modules through indexed compilation; retain an explicit legacy comparison
path. Verify path selection and run the full suite with the new default,
including standard library boot. Resolve or report failures before approval.
Record remaining legacy dependencies for E6. E5 is complete only when the
default, full regression and performance checks meet the stated goals.

### Step E6: remove legacy and finalize

After E5, inventory actual dependencies. Remove legacy resolution, legacy-only
candidate and application searches, cache, fallback and switching code in
reviewable units. Retain shared inference, solver, registration and lowering.
Remove migration-only comparisons while preserving language regressions.
Run the full suite, cargo check and diff checks, repeat performance checks if
affected, and update design and handoff. E6 completion closes the refactoring.

E6a — Complete. Module creation, import registration and recursive compilation
are shared independently of legacy resolution. Source order is preserved.
E6b — Complete. Bootstrap, builtin inference and indexed application no
longer call the legacy resolver. The legacy path remains available until E6c.
E6c — Complete. Removed the legacy compilation path, implementation
application, SpecializedCache and resolver. Retained traversal, matching and
specialization.
E6d — Complete. Simplified compilation naming and state,
removed the duplicate candidate-query API and resolved-AST preflight walk.
E6e — Complete. Explicit test fixtures preserve real default
boot, and the performance tool lives in tools/ as an opt-in Cargo binary.
E6e.5 — Complete (d673257). Engine-scoped cache and common submission entry. Preflight failures retain the cache. Declaration-bearing submissions use
temporary caches; failures after mutation clear the retained cache. Conflicting
global redefinitions are rejected independently of caching. Failed declaration
rollback remains a separate known issue. Preserve candidate and constraint checks.
E6f — Complete. Final regression, real boot, release performance, dependency audit and documentation review are complete. CI uses the fixture-based regression suite and runs doctests separately.

### Completion and boundaries

The final path must resolve names before inference, restrict application to
the resolved candidates, and preserve confirmed language semantics.
General REPL redefinition, transactional rollback, index/import optimization,
persistent caches and new language features remain separate unless needed
for E5/E6 correctness. Review and commit each approved step separately.
Detailed substeps may change following investigation.

## Historical plan

The following stage-by-stage proposals describe the original migration. Current behavior is documented in the design and handoff. In particular, the former opt-in path and selection-retention proposals were superseded, and the Engine-scoped cache was introduced in E6e.5.

## Design boundaries

- `mod` builds the module tree and discovers source/inline modules. It does not itself create a compile dependency.
- `use` imports or re-exports names and aliases. Import cycles within one root are allowed.
- Cycles crossing root modules are forbidden by specification. Dedicated enforcement of this boundary is not yet implemented. A root is equivalent to a Rust crate for this rule.
- Name resolution runs before type checking and produces canonical symbols.
- Reuse the existing AST, `Symbol::Unique(Path)`, `TypeDef`, `NamedImpl`, and `NamedStarlet` wherever practical.
- Do not build a compile dependency graph or refresh the AST wholesale in this work.
- Preserve existing inference, type checking, and trait implementation behavior as closely as possible.

## Staged migration

### Stage 0: Fix name-resolution regression cases

**Goal:** Record the behavior that the new resolver must preserve.

**Work:** Add cases for absolute and relative paths, aliases, grouped and wildcard imports, constructors, types, trait members, impls, and root-crossing cycles. State explicitly that same-root import cycles are allowed. Block-local `use` is outside the current language scope.

**Completion:** Existing resolution passes these tests and the expected behavior is clear.

**Coexistence and risks:** No compiler path changes. Check that tests capture intended behavior rather than accidental declaration-order effects.

### Stage 1: Separate module discovery from compilation

**Goal:** Discover modules and retain parsed AST before compiling children.

**Work:** Add a discovery prepass that records module paths and parsed `Vec<Item>` for inline and file-backed modules. Make `mod` build the tree and discovery result. Add an adapter so the existing resolver/compiler can consume retained child ASTs instead of reading them again.

**Completion:** The full module tree and AST are available before the existing typecheck/evaluation path runs; behavior and evaluation order remain unchanged.

**Coexistence and risks:** Keep `run_items` and the old resolver. Check module-tree construction, parse diagnostics, and VM global initialization order.

### Stage 2: Add a declaration index

**Goal:** Make declaration names available without consulting type environments.

**Work:** Index declarations by module, namespace, canonical `Symbol::Unique(Path)`, declaration kind, and origin (source or bootstrap). Include type constructors, value constructors, traits, trait members with owner-trait identity, values/functions, and `*let` names. Provide lookup by module, namespace, and name while preserving all matching occurrences. Add bootstrap-provided names explicitly.

**Completion:** All discovered module declarations can be queried without mutating `SymbolEnv` or `InferCtx`.

**Coexistence and risks:** Build the index alongside the old resolver without changing lookup behavior. Check duplicate names, constructor names, trait member names, and bootstrap origins. Do not infer duplicate rejection rules from indexing; reconcile repeated `run_mod` lifecycle with existing environments before later stages consume the index.

### Stage 3: Build import and alias bindings

**Goal:** Resolve imports independently of type checking.

**Work:** Use `PathGlob::flatten` and current `Path::resolve` behavior to build import bindings from the declaration index. Support aliases, grouped imports, wildcards, and module aliases. Permit same-root import cycles; reject only root-crossing cycles.

**Completion:** The new import table returns the same bindings as the old resolver and does not copy type information.

**Coexistence and risks:** Build old and new import results in parallel and compare them. Check wildcard contents, re-export chains, alias conflicts, and root-cycle detection.

### Stage 4: Resolve references before type checking

**Goal:** Convert references in expressions, patterns, types, traits, and impls to canonical symbols before type checking.

**Work:** Resolve through the declaration index and import bindings. Reuse `Symbol::Unique(Path)`, `TypeDef`, `NamedImpl`, `NamedStarlet`, and `TypeAnnotation::Named`. Reuse existing raw-to-named conversions where possible. Add a small resolved form only where names remain plain strings and cannot otherwise be retained.

**Completion:** The typechecker receives resolved references; this stage does not modify `InferCtx` or `UnifiedContext`.

**Coexistence and risks:** Initially run the new resolver in shadow mode and compare its output with the old resolver. Check local bindings, constructor patterns, trait members, annotations, impl bodies, and block scopes.

### Stage 5: Move imported type information into the type phase

**Goal:** Separate symbol resolution from kind and type-scheme transfer.

**Work:** Use resolved provider information to supply imported kinds, type schemes, and trait member schemes during type-environment setup. Keep the existing `InferCtx` and engine-wide `UnifiedContext`.

**Completion:** The resolver handles names only, while type checking sees the same schemes and kinds as before.

**Coexistence and risks:** Compare new transfers with the old resolver's copies. Check duplicate insertion, shared `TypeVarId` correctness, polymorphic instantiation, and trait-member visibility.

### Stage 6: Make the new prepass the standard path

**Goal:** Remove duplicate old resolution logic after parity is established.

**Work:** Connect `run_mod`/`run_items` to discovery, declaration indexing, imports, reference resolution, and then the existing typecheck path. Remove old resolver code only when no longer needed.

**Completion:** Existing and added regression tests pass through the new path, and the old resolver is no longer required.

**Coexistence and risks:** Keep a rollback path until final parity. Check evaluation order, runtime globals, and engine-global impl/`*let` lookup.

## Dependency order

The stages depend on one another in this order:

1. Discovery must provide the complete module set before declaration names can be indexed.
2. The declaration index must exist before imports and aliases can be resolved without type environments.
3. Import bindings must exist before references can be resolved to canonical symbols.
4. Resolved provider information must exist before imported type information can move into a separate type phase.
5. The old resolver can be removed only after the new path matches its behavior.

## First implementation step

Start with **Stage 0: Fix name-resolution regression cases**. It is the smallest change and gives every later stage a behavior baseline while leaving the compiler path untouched.
