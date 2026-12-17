/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.language;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.fail;

import org.junit.jupiter.api.Test;

import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.fcos.Cons;

/**
 * r7rs 5.3.1 Top level definitions
 *
 * @author MICBINZ
 */
public class R7rs_5_3_1_Top_level_definitions_Test extends ScreamBaseTest
{
    /**
     * p26
     */
    @Test
    public void top_level_definitions_1() throws Exception
    {
        var result = scriptEngine().evalFco(
"""
(define add3
  (lambda (x) (+ x 3)))
(add3 3)
""" );
        assertEqualq(
                i(6),
                result );
    }

    /**
     * p26
     */
    @Test
    public void top_level_definitions_2() throws Exception
    {
        var result = scriptEngine().evalFco(
"""
                (define first car)
                (first '(1 2))
""" );
        assertEqualq(
                i1,
                result );
    }

    /**
     * p25 -- procedure definition shorthand.
     */
    @Test
    public void top_level_definitions_procedure_form() throws Exception
    {
        var result = scriptEngine().evalFco(
"""
(define (add3 x) (+ x 3))
(add3 3)
""" );
        assertEqualq(
                i(6),
                result );
    }

    /**
     * p25 -- procedure definition with a rest argument.
     */
    @Test
    public void top_level_definitions_procedure_form_rest() throws Exception
    {
        var result = scriptEngine().evalFco(
"""
(define (f a . rest) rest)
(f 1 2 3)
""" );
        assertEqualq(
                parse( "(2 3)" ),
                result );
    }

    /**
     * p25 -- procedure body with multiple expressions.
     */
    @Test
    public void top_level_definitions_procedure_form_body() throws Exception
    {
        var result = scriptEngine().evalFco(
"""
(define (f x) (set! x (+ x 1)) (* x 2))
(f 1)
""" );
        assertEqualq(
                i( 4 ),
                result );
    }

    /**
     * The value expression is evaluated and a definition can be replaced.
     */
    @Test
    public void top_level_definitions_variable() throws Exception
    {
        var t = makeTester();

        t.expectFco( "(define x (+ 1 2))", Cons.NIL );
        t.expectFco( "x", i( 3 ) );
        t.expectFco( "(define x 313)", Cons.NIL );
        t.expectFco( "x", i313 );
    }

    /**
     * Errors in a definition.
     */
    @Test
    public void top_level_definitions_errors() throws Exception
    {
        // Unbound symbol in the value expression.
        expectError( "(define x unbound)", Code.SYMBOL_NOT_DEFINED );
        // Target is neither a symbol nor a list.
        expectError( "(define 1 2)", Code.SYNTAX_ERROR );
        // Procedure name is not a symbol.
        expectError( "(define (1) 2)", Code.DEFINE_ERROR );
        // Missing arguments.
        expectError( "(define x)", Code.NOT_ENOUGH_ARGUMENTS );
    }

    /**
     * p26
     */
    @Test
    public void top_level_definitions_x() throws Exception
    {
        try
        {
            scriptEngine().evalFco(
                    """
                    (set! unbound-variable 0)
                    """
            );
            fail();
        }
        catch ( RuntimeX rx )
        {
            assertEquals( Code.SYMBOL_NOT_ASSIGNABLE, rx.getCode() );
            assertEquals( "unbound-variable", rx.getArgument(0).toString() );
        }
    }

}
