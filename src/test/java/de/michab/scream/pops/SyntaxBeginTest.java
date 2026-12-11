/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2026 Michael G. Binz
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
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.Operation;
import de.michab.scream.util.Continuation;

public class SyntaxBeginTest extends ScreamBaseTest
{
    @Test
    public void exists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                begin
                """ );
        assertInstanceOf( Operation.class, result );
    }

    private EvalCtx executeImpl2( Environment env, String args )
            throws Exception
    {
        var begin = (SyntaxBegin)SyntaxBegin.extendNullEnvironment(
                new Environment( getClass().getSimpleName() ) )
                .get( s( "begin" ) );
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> begin._executeImpl2( ctx, argList, cont ) );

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

        // An empty body yields the empty list.
        assertEqualq( Cons.NIL, executeImpl2( env, "()" ).getValue() );
        // The value of the last expression is the result.
        assertEqualq( i1, executeImpl2( env, "(1)" ).getValue() );
        assertEqualq( i2, executeImpl2( env, "(1 2)" ).getValue() );
        assertEqualq( i( 7 ), executeImpl2( env, "(1 x)" ).getValue() );
    }

    @Test
    public void _executeImpl2_error() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );

        var rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(1 unbound 2)" ) );
        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }
}
