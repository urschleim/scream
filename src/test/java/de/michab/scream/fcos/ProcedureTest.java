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
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;

public class ProcedureTest extends ScreamBaseTest
{
    private Environment makeEnvironment()
    {
        return new Environment( getClass().getSimpleName() );
    }

    private Procedure makeProcedure( Environment closure, String formals, String body )
            throws Exception
    {
        return new Procedure(
                closure,
                parse( formals ),
                parse( body, Cons.class ) );
    }

    private EvalCtx apply2( Procedure op, Environment env, String args )
            throws Exception
    {
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> op.apply2( ctx, argList, cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );
        // The context environment is neither used nor modified.
        assertSame( env, result.getEnvironment() );

        return result;
    }

    private EvalCtx execute2( Procedure op, Environment env, String args )
            throws Exception
    {
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> op.execute2( ctx, argList, cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );
        assertSame( env, result.getEnvironment() );

        return result;
    }

    @Test
    public void apply2() throws Exception
    {
        var closure = makeEnvironment();
        closure.define( s( "y" ), i( 5 ) );
        var caller = makeEnvironment();

        var op = makeProcedure( closure, "(a)", "(a)" );
        assertEqualq( i313, apply2( op, caller, "(313)" ).getValue() );

        // The body is executed in the closure.
        op = makeProcedure( closure, "()", "(y)" );
        assertEqualq( i( 5 ), apply2( op, caller, "()" ).getValue() );
    }

    @Test
    public void apply2_wrongArgumentCount() throws Exception
    {
        var op = makeProcedure( makeEnvironment(), "(a)", "(a)" );

        var rx = assertThrows(
                RuntimeX.class,
                () -> apply2( op, makeEnvironment(), "(1 2)" ) );
        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );
    }

    @Test
    public void apply2_javaDefined() throws Exception
    {
        var env = makeEnvironment();

        // Implements the body in _executeImpl.
        var executeImpl = new Procedure( "executeImpl", env )
        {
            @Override
            protected Thunk _executeImpl( Environment e, Cons args,
                    Cont<FirstClassObject> c ) throws RuntimeX
            {
                return c.accept( args.getCar() );
            }
        };
        assertEqualq( i( 7 ), apply2( executeImpl, env, "(7)" ).getValue() );

        // Overrides apply.
        var applyImpl = new Procedure( "applyImpl", env )
        {
            @Override
            public Thunk apply( Cons args, Cont<FirstClassObject> c )
                    throws RuntimeX
            {
                return c.accept( args.getCar() );
            }
        };
        assertEqualq( i( 8 ), apply2( applyImpl, env, "(8)" ).getValue() );
    }

    @Test
    public void execute2() throws Exception
    {
        var closure = makeEnvironment();
        var caller = makeEnvironment();
        caller.define( s( "x" ), i( 7 ) );

        var op = makeProcedure( closure, "(a b)", "(b a)" );

        // The arguments are evaluated in the caller's environment.
        assertEqualq( i( 7 ), execute2( op, caller, "(x 1)" ).getValue() );
        assertEqualq( i1, execute2( op, caller, "(1 x)" ).getValue() );
        // The call-site environment is available.
        assertSame( caller, op.context() );
    }

    @Test
    public void execute2_errors() throws Exception
    {
        var op = makeProcedure( makeEnvironment(), "(a)", "(a)" );

        // Unbound argument.
        var rx = assertThrows(
                RuntimeX.class,
                () -> execute2( op, makeEnvironment(), "(unbound)" ) );
        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );

        rx = assertThrows(
                RuntimeX.class,
                () -> execute2( op, makeEnvironment(), "()" ) );
        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );
    }
}
