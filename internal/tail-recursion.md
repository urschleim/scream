# Proper tail recursion (r7rs 3.5) – status and remaining work

## Problem

The evaluator is CPS on a trampoline (`util/Continuation.java`), so the Java
stack never grows. But the *continuation chain* grew on the heap for every
procedure call, also for calls in tail position: O(n) space for
`(define (iter n acc) (if (<= n 1) acc (iter (- n 1) (* n acc))))`.

Cause: each call wrapped the caller's continuation `c` twice

* `Procedure.apply`: `result -> c.accept( ctx.setValue( result.getValue() ) )`
* `Operation._executeImpl`: `Primitives.resetEnvironment( originalEnv, c )`

so the tail call in the callee body got `wrap(wrap(c))`, and so on.

## Prototype (stashed)

Stash entry: `git stash list` -> "tail-recursion WIP" (search for that message).
Restore with `git stash pop` (or `git stash apply`). Touches:

* `fcos/Operation.java`: body execution split out into
  `_executeBody( ctx, args, c )`, which passes `c` unchanged to `_begin`.
  `_executeImpl` became a wrapper adding `resetEnvironment( ctx.getEnvironment(), c )`
  so Java-defined/syntax operations keep their behaviour.
* `fcos/Procedure.java`: `apply` for Scheme-defined procedures runs
  `_executeBody( new EvalCtx( _closure ), ... )` with a private
  `Return implements Cont<EvalCtx>` continuation. If the incoming `c` already
  is a `Return`, it is reused (tail call) instead of wrapped again. No
  `resetEnvironment` is needed because the procedure runs in its own fresh
  context (`new EvalCtx( _closure )`).
* New test `language/R7rs_3_5_Proper_tail_recursion_Test.java`: 3,000,000
  iterations of `if`-tail-call and mutual recursion; run with
  `mvn -o test -Dtest=R7rs_3_5_Proper_tail_recursion_Test -DargLine=-Xmx48m`.
  Fails (heap) without the change, passes with it. Full suite was green.

## Still to do for full tail-call support

1. **`_rejoin` / `_detach` in `pops/Primitives.java`** (let, let*, letrec,
   letrec*, let-values, named let (`SyntaxLet`), `do` ...: lines using
   `_rejoin( ctx, c )`). They wrap `c` in a new lambda
   `result -> c.accept( ctx.setValue( result.getValue() ) )` so a call in
   tail position of a `let` body still grows the chain. Fix: make `_rejoin`
   return `c` itself if the caller's `ctx` is not needed any more, or use a
   marker continuation class like `Return` (collapse consecutive
   rejoins/returns). Need to check that `ctx` identity/environment of the
   caller is really restored by the following continuation (the `_detach`
   design exists so the caller's ctx never exposes the extended env, also on
   errors).
2. **`_begin`, `if`, `cond`, `case`, `and`, `or`, `when`/`unless`, `do` result
   exprs**: verify the last expression is evaluated with `c` unchanged.
   `_begin`, `if` and `and` are fine; `_or` is NOT (last test is evaluated
   with a wrapper lambda, so `(or a (f x))` is not a tail call), check
   `SyntaxCond`, `SyntaxCase`, `SyntaxDo`.
3. **`apply`** (`PrimitiveProcedures.apply`), `call/cc`, `call-with-values`,
   `dynamic-wind`, `with-exception-handler`, `eval`: Java-defined procedures
   invoke their argument procedure with wrapped continuations; the tail call
   in r7rs requires `apply`, `call/cc`, `call-with-values` to call their
   argument in tail position.
4. **`Procedure.execute`** stores `_context = ctx.getEnvironment()` in a
   field on the shared procedure object: not re-entrant for recursion/
   continuations. Not a tail-call issue as such, but check when touching it.
5. **`Return` identity assumption**: a `Return` is collapsed only if the
   incoming `c` is a `Return`. This relies on `Return` ignoring the result's
   environment and only forwarding the value into the original caller's
   ctx. Keep this invariant if other continuations are added (e.g.
   exception handler / dynamic-wind continuations must NOT be collapsed).
6. Add tests per construct (tail call inside `let`, `cond`, `case`, `and`,
   `or`, `when`, `do`, `apply`) analogous to the existing test, and a test
   with `call/cc` + dynamic-wind in a loop to check nothing was collapsed
   too aggressively.
