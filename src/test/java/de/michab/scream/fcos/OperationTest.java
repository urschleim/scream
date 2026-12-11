/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2026 Michael G. Binz
 */
package de.michab.scream.fcos;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import org.junit.jupiter.api.Test;

import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.pops.EvalCtx;
import de.michab.scream.util.Continuation;

public class OperationTest extends ScreamBaseTest
{
    private Procedure makeProcedure( Environment env, String formals, String body )
            throws Exception
    {
        return new Procedure(
                env,
                parse( formals ),
                parse( body, Cons.class ) );
    }

    private EvalCtx executeImpl2( Operation op, Environment env, String args )
            throws Exception
    {
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> op._executeImpl2( ctx, argList, cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result;
    }

    @Test
    public void _executeImpl2() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        var size = env.size();
        var op = makeProcedure( env, "(a b)", "(a b)" );

        var result = executeImpl2( op, env, "(1 2)" );

        // The value of the last body expression is the result.
        assertEqualq( i2, result.getValue() );
        // The original environment is restored ...
        assertSame( env, result.getEnvironment() );
        // ... and did not receive the argument bindings.
        assertEquals( size, env.size() );
    }

    @Test
    public void _executeImpl2_emptyBody() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        var op = makeProcedure( env, "(a)", "()" );

        var result = executeImpl2( op, env, "(1)" );

        assertEqualq( Cons.NIL, result.getValue() );
        assertSame( env, result.getEnvironment() );
    }

    @Test
    public void _executeImpl2_variadic() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        var op = makeProcedure( env, "(a . rest)", "(rest)" );

        var result = executeImpl2( op, env, "(1 2 3)" );

        assertEqualq( parse( "(2 3)" ), result.getValue() );
        assertSame( env, result.getEnvironment() );

        result = executeImpl2( op, env, "(1)" );

        assertEqualq( Cons.NIL, result.getValue() );
        assertSame( env, result.getEnvironment() );
    }

    @Test
    public void _executeImpl2_bodyError() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        var op = makeProcedure( env, "(a)", "(a unbound)" );

        RuntimeX rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( op, env, "(1)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
        // The argument binding must not leak into the original environment.
        assertEquals( 0, env.size() );
    }

    @Test
    public void _executeImpl2_wrongArgumentCount() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        var op = makeProcedure( env, "(a b)", "(a b)" );

        RuntimeX rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( op, env, "(1)" ) );
        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );

        rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( op, env, "(1 2 3)" ) );
        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );
    }
}
