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
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Operation;

public class SyntaxLetTest extends ScreamBaseTest
{
    @Test
    public void letExists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                let
                """ );
        assertInstanceOf( Operation.class, result );
    }

    @Test
    public void let() throws Exception
    {
        var t = makeTester();

        t.expectFco( "(let ((a 1) (b 2)) a b)", i2 );
        // Inits are evaluated in the outer environment.
        t.expectFco( "(define a 10)", Cons.NIL );
        t.expectFco( "(let ((a 1) (b a)) b)", i( 10 ) );
        // Bindings do not leak into the surrounding environment.
        t.expectFco( "(let ((a 1)) a)", i1 );
        t.expectFco( "a", i( 10 ) );
        // Nested let.
        t.expectFco( "(let ((a 1)) (let ((a 2)) a))", i2 );
    }

    @Test
    public void letEnvironmentRestoredAfterError() throws Exception
    {
        var t = makeTester();

        t.expectFco( "(define a 10)", Cons.NIL );
        t.expectError( "(let ((a 1)) unbound)", Code.SYMBOL_NOT_DEFINED );
        t.expectFco( "a", i( 10 ) );
    }

    @Test
    public void letNamed() throws Exception
    {
        var t = makeTester();

        t.expectFco(
                """
                (let loop ((n 5) (acc 1))
                  (if (= n 0)
                      acc
                      (loop (- n 1) (* acc n))))
                """,
                i( 120 ) );
        // The name is bound only in the body.
        t.expectError( "loop", Code.SYMBOL_NOT_DEFINED );
    }

    @Test
    public void letErrors() throws Exception
    {
        var t = makeTester();

        t.expectError( "(let ((a 1) (a 2)) a)", Code.DUPLICATE_ELEMENT );
        t.expectError( "(let (a) a)", Code.BAD_BINDING );
        t.expectError( "(let ((a 1)))", Code.NOT_ENOUGH_ARGUMENTS );
        t.expectError( "(let ((a unbound)) a)", Code.SYMBOL_NOT_DEFINED );
    }

    @Test
    public void letAsterisc() throws Exception
    {
        var t = makeTester();

        t.expectFco( "(define a 10)", Cons.NIL );
        // Later inits see earlier bindings.
        t.expectFco( "(let* ((a 1) (b (+ a 1))) b)", i2 );
        // Bindings do not leak, also not after an error.
        t.expectFco( "a", i( 10 ) );
        t.expectError( "(let* ((a 1)) unbound)", Code.SYMBOL_NOT_DEFINED );
        t.expectFco( "a", i( 10 ) );
    }

    @Test
    public void letrec() throws Exception
    {
        var t = makeTester();

        t.expectFco( "(define a 10)", Cons.NIL );
        // Mutual recursion.
        t.expectFco(
                """
                (letrec ((ev (lambda (n) (if (= n 0) #t (od (- n 1)))))
                         (od (lambda (n) (if (= n 0) #f (ev (- n 1))))))
                  (ev 10))
                """,
                bTrue );
        // Bindings do not leak, also not after an error.
        t.expectError( "(letrec ((a 1)) unbound)", Code.SYMBOL_NOT_DEFINED );
        t.expectFco( "a", i( 10 ) );
        t.expectError( "od", Code.SYMBOL_NOT_DEFINED );
    }

    @Test
    public void letAsteriscExists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                let*
                """ );
        assertInstanceOf( Operation.class, result );
    }
    @Test
    public void letrecExists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                letrec
                """ );
        assertInstanceOf( Operation.class, result );
    }
}
