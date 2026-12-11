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

public class SyntaxIfTest extends ScreamBaseTest
{
    @Test
    public void exists() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                if
                """ );
        assertInstanceOf( Operation.class, result );
    }

    private EvalCtx executeImpl2( Environment env, String args )
            throws Exception
    {
        var syntaxIf = (SyntaxIf)SyntaxIf.extendNullEnvironment(
                new Environment( getClass().getSimpleName() ) )
                .get( s( "if" ) );
        var ctx = new EvalCtx( env );
        var argList = parse( args, Cons.class );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> syntaxIf._executeImpl2( ctx, argList, cont ) );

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

        assertEqualq( i1, executeImpl2( env, "(#t 1 2)" ).getValue() );
        assertEqualq( i2, executeImpl2( env, "(#f 1 2)" ).getValue() );
        assertEqualq( i( 7 ), executeImpl2( env, "(x x 2)" ).getValue() );
        // Only #f is false.
        assertEqualq( i1, executeImpl2( env, "(() 1 2)" ).getValue() );
    }

    @Test
    public void _executeImpl2_noAlternate() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );

        assertEqualq( i1, executeImpl2( env, "(#t 1)" ).getValue() );
        // The false test result is returned.
        assertEqualq( Bool.F, executeImpl2( env, "(#f 1)" ).getValue() );
    }

    @Test
    public void _executeImpl2_onlyOneBranchEvaluated() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );

        assertEqualq( i1, executeImpl2( env, "(#t 1 unbound)" ).getValue() );
        assertEqualq( i2, executeImpl2( env, "(#f unbound 2)" ).getValue() );

        var rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(#t unbound 2)" ) );
        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    @Test
    public void _executeImpl2_wrongArgumentCount() throws Exception
    {
        var env = new Environment( getClass().getSimpleName() );

        var rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(#t)" ) );
        assertEquals( Code.NOT_ENOUGH_ARGUMENTS, rx.getCode() );

        rx = assertThrows(
                RuntimeX.class,
                () -> executeImpl2( env, "(#t 1 2 3)" ) );
        assertEquals( Code.TOO_MANY_ARGUMENTS, rx.getCode() );
    }
}
