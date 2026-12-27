# VMIR leaks match scrutinee bindings into arm variable indices

A local binding inside a match scrutinee can make an arm read the wrong de Bruijn index for a variable from its enclosing scope. This occurs with ordinary Phox expressions and does not require procedures.

Observed on `codex/procedure-system` at `d6cec6eb78fa197963eb6af444df79df8b525d60`. The reproduction was evaluated through `PhoxEngine::run` using the release test fixture.

## Reproduction

```phox
{
    let x = 42;
    match ({ let y = 1; y }) {
        _ => x
    }
}
```

Expected result: `42`.

Actual error:

```text
runtime error: local variable not found: `?1`
```

## Cause

- `src/reference_resolution/lexical.rs::Resolver::expr` gives the scrutinee block its own lexical scope. The reference to `x` in the arm is valid.
- `src/coreir.rs::lower_local_items` represents that block as a `CoreExpr::Let`. In `src/vmir.rs::lower_expr`, the `Match` branch lowers the scrutinee using the parent's mutable name environment. Lowering the nested `Let` appends `y` to it. The arm is lowered using a copy of that already-extended environment, so the compiler emits index 1 for `x`.
- At runtime, `src/vm.rs::run_cont_with` captures the match continuation before entering the scrutinee. `run_kmatch` adds only the chosen arm's pattern bindings to the captured environment. The wildcard adds none, so `x` is still at index 0. The scrutinee's `y` is correctly absent at runtime.
- The factories encode different local environment layouts. `Code::let_p0` adds only pattern bindings to its body environment. `Code::let_p1` adds an additional RHS slot before the pattern bindings. The compiler is using `let_p0` with the appropriate layout inside the scrutinee. The mismatch is at the boundary between the scrutinee and the arm.

## Confirmed scope and workarounds

The reproduction above is confirmed for an ordinary `match` whose scrutinee binds a local and whose arm reads an enclosing local. Both of the following rewrites returned `42` on the same engine:

```phox
{
    let x = 42;
    let scrutinee = { let y = 1; y };
    match (scrutinee) { _ => x }
}
```

```phox
{
    let x = 42;
    match ((\_. { let y = 1; y }) ()) { _ => x }
}
```

## Procedure arguments and ordinary let RHS expressions

Observed during Stage 4b review, based on `44d5f295ec73387ca048b026b3ee1825aa22bfa6` with the Stage 4b changes applied. Loading the following definition and executing the block through the internal host submission returned the expected `(1, 42)`:

```phox
*let pair! = proc(a, b) { (a, b) };
```

```phox
{ let x = 42; pair!({ let y = 1; y }, x) }
```

The ordinary expression `{ let x = 42; let a = { let y = 1; y }; (a, x) }` also returned `(1, 42)`. Each procedure argument becomes a generated `Let` RHS. VMIR lowers a `Let` RHS using a clone of the incoming name environment and then adds only the outer binding to the environment for the continuation. Thus the first argument's `y` does not shift the indices used by the second argument or the procedure body.

The original problem still occurs when the RHS itself contains the affected `Match`:

```phox
{ let x = 42; let a = match ({ let y = 1; y }) { _ => x }; (a, x) }
```

The expected result is `(42, 42)`. The observed error was `` runtime error: local variable not found: `?1` ``. The cloned RHS environment confines the leak to that RHS, where the match arm still inherits the scrutinee's compile-time binding. This is the same VMIR issue as the original reproduction.

An `if` with a binding-producing condition is a candidate for the same problem because `CoreExpr::if_` constructs a `Match`. Other expression branches that share a mutable environment between siblings or continuations also warrant inspection. Those paths were identified by reading the code; the failing source reproductions above establish the `match` case.

A future fix can check where each subexpression needs an isolated name environment. In the `Match` case, lowering the scrutinee with a copy of the incoming environment would let each arm start from the original names plus its own pattern bindings. Tests should establish the correct result for nested scrutinees and enclosing locals, and cover the other affected contexts once reproduced.

This issue remains open. Procedure lowering uses a scoped Unit application for its synthesized bindings; the existing VMIR behavior is unchanged.
