# Proper tail recursion (r7rs 3.5)

## Problem (solved)

The evaluator is CPS on a trampoline (`util/Continuation.java`), so the Java
stack never grows. But the *continuation chain* grew on the heap for every
procedure call, also for calls in tail position: O(n) space for
`(define (iter n acc) (if (<= n 1) acc (iter (- n 1) (* n acc))))`.

Each call wrapped the caller's continuation `c` in a lambda forwarding the
result value (`Procedure.apply`) and in `Primitives.resetEnvironment`
(`Operation._executeImpl`), so a tail call got `wrap(wrap(c))`, and so on.

## Solution

* `pops/Return.java`: a continuation that only forwards the *value* of the
  received context into the caller's context. `Return.of( ctx, c )` returns `c`
  itself if it already is a `Return`, otherwise a new one. Collapsing is valid
  because the environment of the received context is ignored.
* `fcos/Procedure.apply`: Scheme-defined procedures run in a fresh
  `EvalCtx( _closure )` and use `Return.of( ctx, c )`. No `resetEnvironment`
  is needed since the caller's context is never modified.
* `fcos/Operation._executeBody`: binds the arguments and evaluates the body
  with the passed continuation unchanged. `_executeImpl` wraps it with
  `resetEnvironment` for Java-defined operations and syntax.
* `pops/Primitives._rejoin` (used by let, let*, letrec, let-values,
  let*-values, do) is `Return.of( ctx, c )`.
* `pops/Primitives._or`: the last test is evaluated with `c` unchanged.
* Already fine: `if`, `cond`, `case`, `and`, `begin`, named `let`, `apply`,
  `call/cc`, `call-with-values` (they pass `c` on to the tail expression or
  procedure).

Tests: `language/R7rs_3_5_Proper_tail_recursion_Test`.
* `probe*`: deterministic. A test-only `probe` procedure records the
  continuation it receives and tail-calls its argument; in a loop of 1000
  iterations all calls must see the same continuation object (relies on
  `Return.of` reusing it). Fast, independent of heap size.
  `probeDetectsNesting` checks that the probe notices a non-tail call.
* `heap*`: 1-3 million iterations, a safety net that only fails (heap
  exhaustion) with a reduced heap. See the comment in `pom.xml`:
  `mvn -o test -Dtest=R7rs_3_5_Proper_tail_recursion_Test -DargLine=-Xmx48m`.

## Invariant to keep

Only continuations that do nothing but forward the value may be `Return`s.
Continuations doing more (exception handler, `dynamic-wind`, `resetEnvironment`
for Java-defined operations, ...) must not be implemented as `Return`, they
would be dropped by `Return.of`.

## Not tail calls by design

`dynamic-wind` (the thunk, the after thunk), `with-exception-handler`, `eval`
(check), and `map`/`for-each` internals.

## Known unrelated issues seen on the way

* `(case x ... (else ...))` is rejected with BAD_CLAUSE:
  `SyntaxCase.validateClause` tests `clause.getCdr()` (the expressions) instead
  of whether the clause is the last one.
* `call-with-values` with a producer returning a single value fails, since
  `(values x)` yields the bare value and the consumer cast expects a `Cons`.
* `Procedure.execute` stores `_context` in a field of the shared procedure
  object, so it is not re-entrant.
* The test run can fail with `MissingResourceException ... Scream#engineName`
  if `target/classes` lacks `Scream.properties`; `mvn -o resources:resources`
  fixes this.
