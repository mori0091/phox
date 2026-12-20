# Module Resolution Refactoring Handoff

## Current state

- Stage 0–2 are committed through `bb5f9a2` (`feat: index module declarations before resolution`).
- Stage 3 import indexing is implemented alongside the legacy resolver; it does not replace name resolution or copy type information.
- `ModuleExt::submods()` and `RootModules::module_paths()` enumerate the current module tree. `run_mod()` builds `known_modules` from that tree plus the current discovery result, not from `module_symbol_envs`.

## Implemented in the current changes

- `ImportIndex` records module, declaration, and wildcard imports per module. Repeated bindings and declaration occurrences are preserved.
- Module alias prefix expansion is exposed only for unambiguous module targets. Declaration aliases and import target paths are not prefix-expanded.
- Declaration providers retain their full `Declaration` data: module, name, symbol, namespace, owner, and origin.
- The legacy resolver and compile path remain active.

## Verification

- `cargo test -r --test module_discovery` — 3 passed.
- `cargo test -r --test module_import_index` — 6 passed.
- `cargo test -r --test module_resolution_baseline` — 3 passed.
- `git diff --check` passed. Rustfmt check passed for discovery and test files; existing formatting in `api.rs` and `module.rs` prevents a clean whole-file check without unrelated formatting changes.
- No full test suite was run.

## Open issues

- Cross-root import-cycle detection is not implemented; same-root cycles remain allowed.
- Re-export chains are recorded directly and are not recursively followed to final providers.
- No same-name import selection or priority rule has been added.
- `DeclarationIndex` and `ImportIndex` lifetime/accumulation across repeated `run_mod()` calls remains undecided.
- Compile dependency graph construction and migration from the old resolver remain out of scope for Stage 3.
