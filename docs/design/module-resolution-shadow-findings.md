# Stage 4 / Step D shadow comparison findings

## Scope

The shadow tests compare selected references immediately after legacy resolution,
before inference changes the item. Inference and registration still run between
items to preserve the legacy environment. Items after a failure are unobservable
on the legacy path. The standalone pass builds its indexes independently of
compiling the input. Step A remains the authority for language rules.

## Classification

| Case | Evidence | Classification and action |
| --- | --- | --- |
| Ordinary globals, lexical shadowing, constructors, aliases, re-exports and wildcard imports | `src/api/shadow_tests.rs` compares canonical paths or local names | Agreement for the tested cases. Retain regression coverage. |
| Explicit import and wildcard providing different declarations | `explicit_import_precedes_wildcard_even_when_legacy_rejects_alias` observes legacy `ConflictAlias` at import registration. The new lookup selects the explicit provider. | Intentional Step A difference. Preserve explicit precedence. |
| Unknown relative name | `unknown_name_legacy_symbol_does_not_prove_a_declaration_exists` observes a legacy `Unique` and new `Unknown`. | Legacy lookup can manufacture a path without checking existence. Preserve the new diagnostic information. |
| Forward reference | `forward_reference_is_observed_before_inference_stops` observes the same path in the first item, followed by legacy inference failure. | Name lookup follows the agreed forward-reference policy. Later legacy items are unobservable. Inference and evaluation policy remains unchanged. |
| Trait members and Starlets | Shadow tests compare the legacy member name or Starlet path with the new base symbol. C2/C5 tests verify candidate IDs and owners. | Partial observability. Legacy symbols do not encode the candidate set. Keep structural checks and defer type-directed selection. |
| Type and trait declarations | `type_and_trait_names_and_parameter_sharing_agree` compares names and checks parameter sharing within each allocation context. | Agreement for the tested shapes. Numeric type variable IDs are not comparable across contexts. |
| REPL redefinition | `repl_redefinition_compares_paths_and_checks_occurrences_separately` observes matching paths and distinct new occurrence IDs. | Legacy paths cannot identify historical declarations. The type-phase adapter must account for references to old providers sharing a path with a new declaration. |
| Cross-namespace overlap | C2 tests cover a value and a differently owned Starlet; the new pass returns `NamespaceOverlap`. Legacy lookup also depends on its symbol cache and declaration order. | Language rule remains open for distinct providers. Do not freeze legacy ordering as a rule. A value and Starlet with the same canonical symbol retain the established special handling. |
| Import cycles | `tests/module_import_index.rs` checks reachable providers, order independence, and cycle versus missing-path issues. Legacy compilation can stop before a comparable reference exists. | Structural verification of the agreed same-root policy. No general legacy equivalence claim. |

## Remaining risks

- No unexpected mismatch was found in the compared successful fixtures. This
  is not exhaustive equivalence testing.
- Cross-namespace cases involving distinct providers remain undecided where
  Step A established no precedence. Legacy order-dependent failures provide
  evidence for investigation only.
- The standalone AST carries ordinary references as paths, while historical
  occurrence IDs live in the indexes. Step E needs a way to preserve the
  intended provider through type-environment handoff.
- `WithCandidates` and its owner information are not yet consumed by inference
  or lowering. Resolve the handoff in Step E and verify it with targeted tests.
