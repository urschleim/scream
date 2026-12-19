/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2022-2026 Michael G. Binz
 */
package de.michab.scream.language;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.Set;

import org.junit.jupiter.api.Test;

import de.michab.scream.RuntimeX;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.ScreamEvaluator;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Procedure;
import de.michab.scream.pops.EvalCtx;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;

/**
 * r7rs 3.5 Proper tail recursion.
 * <p>
 * Two kinds of tests exist:
 * <ul>
 * <li>The {@code probe} tests are deterministic.  They route the recursive
 * call through a probe procedure that records the continuation it receives.
 * A call in tail position receives the same continuation object in each
 * iteration, a call that nests the continuation receives a new one.</li>
 * <li>The {@code heap} tests running millions of iterations are a safety
 * net.  They only fail on a reduced heap, see the comment in the pom.xml on
 * how to run them.</li>
 * </ul>
 */
public class R7rs_3_5_Proper_tail_recursion_Test extends ScreamBaseTest
{
    private static final int ITERATIONS = 1000;

    /**
     * The continuations received by the probe.
     */
    private final Set<Cont<EvalCtx>> _seen = Collections.newSetFromMap(
            new IdentityHashMap<>() );

    /**
     * The number of probe calls.
     */
    private int _calls;

    /**
     * @return An engine with a {@code (probe proc args...)} procedure.  It
     * records its continuation and then tail-calls {@code proc}.
     */
    private ScreamEvaluator probeEngine() throws RuntimeX
    {
        var se = scriptEngine();
        var env = se.getInteraction();

        env.setPrimitive( new Procedure( "probe", env )
        {
            @Override
            protected Thunk _executeImpl(
                    EvalCtx ctx,
                    Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {
                _seen.add( c );
                _calls++;

                return Scut.as( Procedure.class, args.getCar() ).apply(
                        ctx,
                        Scut.as( Cons.class, args.getCdr() ),
                        c );
            }
        } );

        return se;
    }

    /**
     * Runs a script and checks that the {@code probe} procedure, called
     * from the script, always received the same continuation.
     *
     * @param script The script.  It must call {@code (probe proc args...)}
     * in tail position {@link #ITERATIONS} times and return {@code done}.
     */
    private void expectConstantContinuation( String script )
            throws Exception
    {
        expectFco( probeEngine(), script, parse( "done" ) );

        assertEquals( ITERATIONS, _calls );
        assertEquals( 1, _seen.size() );
    }

    /**
     * Runs {@code loop} with a body that has to call {@code (probe loop
     * <next>)} in tail position.
     */
    private void expectConstantContinuationLoop( String body )
            throws Exception
    {
        expectConstantContinuation(
            "(define (loop n) " + body + ") (loop " + ITERATIONS + ")" );
    }

    @Test
    public void probeIf() throws Exception
    {
        expectConstantContinuationLoop(
            "(if (= n 0) 'done (probe loop (- n 1)))" );
    }

    /**
     * Makes sure that the probe detects a call that is not a tail call.
     */
    @Test
    public void probeDetectsNesting() throws Exception
    {
        expectFco(
            probeEngine(),
            """
            (define (loop n)
              (if (= n 0) 0 (+ 1 (probe loop (- n 1)))))
            (loop 10)
            """,
            parse( "10" ) );

        assertEquals( 10, _seen.size() );
    }

    @Test
    public void probeLet() throws Exception
    {
        expectConstantContinuationLoop(
            "(let ((m n)) (if (= m 0) 'done (probe loop (- m 1))))" );
    }

    @Test
    public void probeLetStar() throws Exception
    {
        expectConstantContinuationLoop(
            "(let* ((m n) (k m)) (if (= k 0) 'done (probe loop (- k 1))))" );
    }

    @Test
    public void probeLetrec() throws Exception
    {
        expectConstantContinuationLoop(
            "(letrec ((m n)) (if (= m 0) 'done (probe loop (- m 1))))" );
    }

    @Test
    public void probeLetValues() throws Exception
    {
        expectConstantContinuationLoop(
            "(let-values (((m) n)) (if (= m 0) 'done (probe loop (- m 1))))" );
    }

    @Test
    public void probeLetStarValues() throws Exception
    {
        expectConstantContinuationLoop(
            "(let*-values (((m) n)) (if (= m 0) 'done (probe loop (- m 1))))" );
    }

    @Test
    public void probeCond() throws Exception
    {
        expectConstantContinuationLoop(
            "(cond ((= n 0) 'done) (else (probe loop (- n 1))))" );
    }

    @Test
    public void probeCase() throws Exception
    {
        expectConstantContinuationLoop(
            "(case (if (= n 0) 0 1) ((0) 'done) ((1) (probe loop (- n 1))))" );
    }

    @Test
    public void probeAnd() throws Exception
    {
        expectConstantContinuationLoop(
            "(if (= n 0) 'done (and #t (probe loop (- n 1))))" );
    }

    @Test
    public void probeOr() throws Exception
    {
        expectConstantContinuationLoop(
            "(if (= n 0) 'done (or #f (probe loop (- n 1))))" );
    }

    @Test
    public void probeBegin() throws Exception
    {
        expectConstantContinuationLoop(
            "(if (= n 0) 'done (begin 1 (probe loop (- n 1))))" );
    }

    @Test
    public void probeApply() throws Exception
    {
        expectConstantContinuationLoop(
            "(if (= n 0) 'done (apply probe (list loop (- n 1))))" );
    }

    @Test
    public void probeCallWithValues() throws Exception
    {
        expectConstantContinuationLoop(
            """
            (if (= n 0)
                'done
                (call-with-values
                  (lambda () (values loop (- n 1)))
                  probe))
            """ );
    }

    @Test
    public void probeCallCc() throws Exception
    {
        expectConstantContinuationLoop(
            "(if (= n 0) 'done (call/cc (lambda (k) (probe loop (- n 1)))))" );
    }

    @Test
    public void probeNamedLet() throws Exception
    {
        expectConstantContinuation(
            """
            (let lp ((n 1000))
              (if (= n 0) 'done (probe lp (- n 1))))
            """ );
    }

    @Test
    public void probeDoResult() throws Exception
    {
        expectConstantContinuationLoop(
            """
            (do ((i 0 (+ i 1)))
                ((= i 1) (if (= n 0) 'done (probe loop (- n 1)))))
            """ );
    }

    @Test
    public void probeLambdaBody() throws Exception
    {
        expectConstantContinuationLoop(
            "(if (= n 0) 'done ((lambda (m) (probe loop m)) (- n 1)))" );
    }

    @Test
    public void escapingContinuationStillWorks() throws Exception
    {
        expectFco(
            """
            (define (f n)
              (let ((m (+ n 1)))
                (call/cc (lambda (k) (+ 1 (k m))))))
            (define (g n) (f n))
            (list (g 1) (let ((x 1)) (g x)))
            """,
            "(2 2)" );
    }

    @Test
    public void environmentIsRestoredAfterTailCall() throws Exception
    {
        expectFco(
            """
            (define x 'outer)
            (define (f) (let ((x 'inner)) (g)))
            (define (g) x)
            (list (f) x (let ((x 'let)) (f)) x)
            """,
            "(outer outer outer outer)" );
    }

    @Test
    public void nonTailRecursionKeepsResult() throws Exception
    {
        expectFco(
            """
            (define (fac n)
              (if (<= n 1) 1 (* n (fac (- n 1)))))
            (fac 10)
            """,
            "3628800" );
    }

    // The heap tests.  They need a reduced heap to fail.

    @Test
    public void heapTailRecursionIf() throws Exception
    {
        expectFco(
            """
            (define (count n)
              (define (iter n acc)
                (if (<= n 0)
                    acc
                    (iter (- n 1) (+ acc 1))))
              (iter n 0))
            (count 3000000)
            """,
            "3000000" );
    }

    @Test
    public void heapTailRecursionMutual() throws Exception
    {
        expectFco(
            """
            (define (even2? n) (if (= n 0) #t (odd2? (- n 1))))
            (define (odd2? n) (if (= n 0) #f (even2? (- n 1))))
            (even2? 3000000)
            """,
            "#t" );
    }

    @Test
    public void heapTailLet() throws Exception
    {
        expectFco(
            """
            (define (loop n)
              (let ((m n)) (if (= m 0) 'done (loop (- m 1)))))
            (loop 1000000)
            """,
            "done" );
    }

    @Test
    public void heapTailDo() throws Exception
    {
        expectFco(
            """
            (define (loop n)
              (do ((i 0 (+ i 1)))
                  ((= i 1) (if (= n 0) 'done (loop (- n 1))))))
            (loop 1000000)
            """,
            "done" );
    }
}
