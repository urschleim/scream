/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.pops;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import org.junit.jupiter.api.Test;

import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.ScreamEvaluator;
import de.michab.scream.fcos.Bool;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.Operation;
import de.michab.scream.util.Continuation;

public class SyntaxAndTest extends ScreamBaseTest
{
    @Test
    public void exists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                and
                """ );
        assertInstanceOf( Operation.class, result );
    }

    private EvalCtx executeImpl2( Environment env, String args )
            throws Exception
    {
        var and = (SyntaxAnd)SyntaxAnd.extendNullEnvironment(
                new Environment( getClass().getSimpleName() ) )
                .get( s( "and" ) );
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> and._executeImpl2( ctx, argList, cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );
        assertSame( env, result.getEnvironment() );

        return result;
    }

    @Test
    public void _executeImpl2() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        env.define( s( "x" ), i( 7 ) );

        // No arguments yields true.
        assertEqualq( Bool.T, executeImpl2( env, "()" ).getValue() );
        // All true: the value of the last expression is the result.
        assertEqualq( i2, executeImpl2( env, "(1 2)" ).getValue() );
        assertEqualq( i( 7 ), executeImpl2( env, "(1 x)" ).getValue() );
        // The first false value is the result.
        assertEqualq( Bool.F, executeImpl2( env, "(1 #f 2)" ).getValue() );
        // Only #f is false.
        assertEqualq( Cons.NIL, executeImpl2( env, "(1 ())" ).getValue() );
    }

    @Test
    public void _executeImpl2_shortCircuit() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );

        // The unbound symbol is not evaluated after a false value.
        assertEqualq(
                Bool.F,
                executeImpl2( env, "(#f unbound)" ).getValue() );

        var rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(1 unbound)" ) );
        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }
}
