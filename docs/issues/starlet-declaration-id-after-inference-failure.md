# Failed `*let` inference leaves declaration IDs active

After a `*let` definition fails inference, a corrected definition with the same name can compile successfully while subsequent calls fail with `MissingStarlet`. A failing addition to an existing overload set can also prevent new calls to its valid overloads.

## Reproduction

Enter these lines separately in the same Phox REPL:

```phox
*let foo = \x.\y. x + y;
*let foo = \x.\y. @{Add a}.(+) x y;
foo 1 2
```

The first input should report `ambiguous variable (+)`. The second should register the corrected definition, and the call should print `=> 3: Int`. In a fresh REPL the first two inputs behave as expected, but the call reports:

```text
infer error: overload: MissingStarlet(DeclarationId { module: Absolute([Name("__main__")]), occurrence: 0 })
```

The occurrence number depends on prior submissions. This reproduced both before the procedure system at `fc5bcf09e49b767e36da9efaa8886b0ab89e7cf3` and on `codex/procedure-system` at `03a40ac610e9ed960515a4225792cf263b38520a`.

The same sequence uses the shared Starlet path for procedures:

```phox
*let foo! = proc(x,y) { x + y };
*let foo! = proc(x,y) { @{Add a}.(+) x y };
:run foo!(1,2)
```

The second definition succeeds and the last input reports `MissingStarlet` for the first definition's ID.

## Cause

- `src/api.rs::PhoxEngine::submit` indexes the submission before resolution and inference. `src/api/discovery.rs::DeclarationIndex::index_source_items` appends active IDs for each Starlet occurrence.
- `src/api/compilation.rs::infer_module_items` registers a typed Starlet template and updates `StarletEnv` after successful item inference. An inference error leaves the pre-indexed ID active without a template. A later successful submission appends another ID.
- The resolver returns both IDs in the candidate set. `src/api/overload_candidates.rs::overload_candidates` encounters the missing template before type or arity can narrow the set. In the minimal case, the failed name also remains in the module symbol table. The root type, kind, trait-member, import bindings and providers, and VM global environments were unchanged in the probe. The specialization cache was cleared and transient compiler state was restored or cleared.

## Confirmed scope

- With valid `Int` and `Bool` overloads already registered, a failed additional overload makes new calls with either argument type report `MissingStarlet`. A caller compiled before the failed addition still uses its previously resolved candidates successfully.
- In a single input such as `*let before = \x. x; *let bad = \x.\y. x + y; *let after = \x. x;`, `before` remains callable. The failing `bad` and unprocessed `after` have active IDs without templates. Resubmitting valid definitions for both succeeds, but calls still encounter the earlier IDs.
- Later failures have different state boundaries. A Starlet already registered before a constraint-solving error or VM pattern failure remained usable. A controlled specialization probe that temporarily withheld a nested dependency's template returned `NoMatchingCandidate` during application. After restoring that dependency, the original call succeeded. This probe did not produce a stale ID from a failed inference.

## Possible fix

Track newly indexed occurrences and remove failed or unprocessed entries from the active candidate sets when the submission exits with an error. Preserve previously registered overloads, stable declaration identities, and references held by compiled templates. Coordinate cleanup with symbol and import references and with both template registries if registration fails partway. Add regression coverage for retrying a fresh name, adding to existing overloads, and a failure midway through a multi-definition submission.

Whether successful declarations earlier in a failing submission should remain visible is a separate submission-semantics question. The existing ignored `corrected_declaration_after_failed_submission` regression test documents a related index-lifetime issue for ordinary `let` bindings.
