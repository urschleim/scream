/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.pops;

import static org.junit.jupiter.api.Assertions.assertInstanceOf;

import org.junit.jupiter.api.Test;

import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.ScreamEvaluator;
import de.michab.scream.fcos.Operation;

public class SyntaxDoTest extends ScreamBaseTest
{
    @Test
    public void exists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                do
                """ );
        assertInstanceOf( Operation.class, result );
    }

    @Test
    public void isLocked() throws Exception
    {
        expectError( "(set! do 'it)", Code.CANNOT_MODIFY_CONSTANT );
    }

    /**
     * Each iteration creates new bindings, so closures created in different
     * iterations do not share the loop variable.
     */
    @Test
    public void newBindingsPerIteration() throws Exception
    {
        expectFco(
                """
                (do ((i 0 (+ i 1))
                     (fs '() (cons (lambda () i) fs)))
                    ((= i 3) (map (lambda (f) (f)) fs)))
                """,
                "(2 1 0)" );
    }

    /**
     * Variables without a step keep their value, also when modified in the
     * body.
     */
    @Test
    public void variablesWithoutStep() throws Exception
    {
        expectFco(
                """
                (do ((i 0 (+ i 1))
                     (sum 0))
                    ((= i 4) sum)
                  (set! sum (+ sum i)))
                """,
                i( 6 ) );
    }

    /**
     * A continuation captured in an iteration creates a new frame when
     * re-entered.
     */
    @Test
    public void reentry() throws Exception
    {
        expectFco(
                """
                (define (test)
                  (let ((k #f) (count 0) (fs '()))
                    (do ((i 0 (+ i 1)))
                        ((= i 2))
                      (call/cc (lambda (c) (if (= i 0) (set! k c))))
                      (set! fs (cons (lambda () i) fs)))
                    (set! count (+ count 1))
                    (if (< count 2) (k #f))
                    (map (lambda (f) (f)) fs)))
                (test)
                """,
                "(1 0 1 0)" );
    }
}
