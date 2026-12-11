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
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.Operation;
import de.michab.scream.util.Continuation;

public class SyntaxSetTest extends ScreamBaseTest
{
    @Test
    public void exists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                set!
                """ );
        assertInstanceOf( Operation.class, result );
    }

    @Test
    public void assign() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var tle = se.getInteraction();

        tle.define( s313, i1 );

        var result = se.evalFco(
                """
                (set! threethirteen 313)
                """ );
        assertEquals( Cons.NIL, result );
        assertEquals( i313, tle.get( s313 ) );
    }

    @Test
    public void assign2() throws RuntimeX {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                (define x 0)
                (set! x 313)
                x
                """ );
        assertEquals( ScreamBaseTest.i313, result );
    }

    private EvalCtx executeImpl2( Environment env, String args )
            throws Exception
    {
        var set = (SyntaxAssign)SyntaxAssign.extendNullEnvironment(
                new Environment( getClass().getSimpleName() ) )
                .get( s( "set!" ) );
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> set._executeImpl2( ctx, argList, cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );
        assertSame( env, result.getEnvironment() );

        return result;
    }

    @Test
    public void _executeImpl2() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        env.define( s( "a" ), i1 );
        env.define( s( "b" ), i2 );

        // The result of an assignment is the empty list.
        assertEqualq( Cons.NIL, executeImpl2( env, "(a 313)" ).getValue() );
        assertEqualq( i313, env.get( s( "a" ) ) );

        // The value expression is evaluated.
        executeImpl2( env, "(a b)" );
        assertEqualq( i2, env.get( s( "a" ) ) );

        // Assignment modifies the binding in the parent environment.
        var child = env.extend( "child" );
        executeImpl2( child, "(a 4)" );
        assertEqualq( i4, env.get( s( "a" ) ) );
    }

    @Test
    public void _executeImpl2_errors() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        env.define( s( "a" ), i1 );

        var rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(unbound 1)" ) );
        assertEquals( Code.SYMBOL_NOT_ASSIGNABLE, rx.getCode() );

        rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(a unbound)" ) );
        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
        assertEqualq( i1, env.get( s( "a" ) ) );

        assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(a)" ) );
    }
}
