# Parentheses can discard an expression's type annotation

Grouping an annotated expression as `(expr : Type)` can remove the annotation from the AST. This makes an explicit constraint invisible to inference and can either accept a type mismatch or leave an operator overload ambiguous. The issue was found on `codex/procedure-system` while working from Stage 4a commit `44d5f295ec73387ca048b026b3ee1825aa22bfa6`. The relevant grammar is unchanged by Stage 4b.

## Reproduction

```phox
(1 : Bool)
```

The expected result is the same type mismatch as `1 : Bool`: grouping should preserve the constraint that the integer literal has type `Bool`. Instead, the parser returns a literal whose `ty_annotated` is `None`, and the expression evaluates to `1`.

The table shows the observed `phox::api::parse_expr` metadata and `PhoxEngine::run` results from a release test fixture:

| Input | Parsed annotation | Evaluation |
| --- | --- | --- |
| `1 : Bool` | Raw annotation for `Bool` | `` type mismatch `Int` and `Bool` `` |
| `(1 : Bool)` | Absent | `1` |
| `(1) : Bool` | Raw annotation for `Bool` | `` type mismatch `Int` and `Bool` `` |

## Cause

In `src/grammar.lalrpop`, `ExprParen` returns the enclosed expression and `Atom0` passes it to `Atom`. `Atom` constructs a new `Expr` from the enclosed `body` and sets `ty_annotated` from the optional annotation outside the parentheses. If the outer annotation is absent, this discards the existing inner annotation before type resolution or inference can use it.

## Scope and next steps

The cases above establish the problem for grouping an annotated literal. It was also observed when the annotation was intended to disambiguate addition in a lambda body. Other uses of nested grouping can be investigated separately. Tuple elements are separate expressions and were not tested as part of this reproduction.

Place the annotation after the outermost grouping when only one constraint is intended, for example `(1) : Bool`. For a future fix, preserve the existing annotation when the outer grammar rule supplies none, and decide how to represent and check two explicit annotations when both inner and outer annotations are supplied. Regression tests should cover both a retained, valid annotation and a retained annotation that must produce a type mismatch.

This issue remains open. Stage 4b's arithmetic fixtures use an explicit Int builtin where a fixed signature is needed. The grammar was not changed.
