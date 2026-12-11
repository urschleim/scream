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
import de.michab.scream.fcos.Procedure;
import de.michab.scream.util.Continuation;

public class SyntaxDefineTest extends ScreamBaseTest
{
    @Test
    public void exists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                define
                """ );
        assertInstanceOf( Operation.class, result );
    }

    private EvalCtx executeImpl2( Environment env, String args )
            throws Exception
    {
        var define = (SyntaxDefine)SyntaxDefine.extendNullEnvironment(
                new Environment( getClass().getSimpleName() ) )
                .get( s( "define" ) );
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> define._executeImpl2( ctx, argList, cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );
        assertSame( env, result.getEnvironment() );

        return result;
    }

    @Test
    public void _executeImpl2_variable() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );
        env.define( s( "x" ), i( 7 ) );

        // The result of a definition is the empty list.
        assertEqualq( Cons.NIL, executeImpl2( env, "(a 313)" ).getValue() );
        assertEqualq( i313, env.get( s( "a" ) ) );

        // The value expression is evaluated.
        executeImpl2( env, "(b x)" );
        assertEqualq( i( 7 ), env.get( s( "b" ) ) );

        // A definition in a child environment does not modify the parent.
        var child = env.extend( "child" );
        executeImpl2( child, "(c 1)" );
        assertEqualq( i1, child.get( s( "c" ) ) );
        assertThrows( RuntimeX.class, () -> env.get( s( "c" ) ) );
    }

    @Test
    public void _executeImpl2_procedure() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );

        assertEqualq( Cons.NIL, executeImpl2( env, "((f a) a)" ).getValue() );

        var f = assertInstanceOf( Procedure.class, env.get( s( "f" ) ) );
        assertEquals( s( "f" ), f.getName() );
    }

    @Test
    public void _executeImpl2_errors() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );

        var rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(a unbound)" ) );
        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );

        rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(1 2)" ) );
        assertEquals( Code.SYNTAX_ERROR, rx.getCode() );

        rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "((1) 2)" ) );
        assertEquals( Code.DEFINE_ERROR, rx.getCode() );

        rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(a)" ) );
        assertEquals( Code.NOT_ENOUGH_ARGUMENTS, rx.getCode() );
    }
}
