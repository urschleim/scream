/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2023 Michael G. Binz
 */
package de.michab.scream.pops;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.fail;

import org.junit.jupiter.api.Test;

import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.fcos.Int;
import de.michab.scream.fcos.Symbol;
import de.michab.scream.util.Continuation;
import de.michab.scream.util.Scut;


public class PrimitivesTest extends ScreamBaseTest
{
    private Environment makeEnvironment()
    {
        return new Environment( getClass().getSimpleName() );
    }

    @Test
    public void _cast() throws Exception
    {
        var result = cont().toStack(
                cont -> Primitives._cast(
                        Int.class,
                        i313,
                        // Intermediate continuation of type
                        // Cont<Int> required.
                        casted -> cont.accept( casted ) ) );

        assertEqualq( i313, result );
    }

    @Test
    public void _castFail() throws Exception
    {
        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> {
                            cont().toStack(
                                    cont -> Primitives._cast(
                                            Symbol.class,
                                            i313,
                                            null ) );
                        } );

        assertEquals( Code.TYPE_ERROR, rx.getCode() );
    }

    @Test
    public void _defineSymbols() throws Exception
    {
        var env = makeEnvironment();

        Cons expected = Scut.as( Cons.class, parse( "(a b c d e f)" ) );

        var result = cont().toStack(
                cont -> Primitives._defineSymbols(
                        env,
                        expected,
                        i313,
                        next -> cont.accept( next ) ) );

        assertEquals( env, result );
        for ( var symbol : expected )
            assertEqualq( i313, env.get( symbol.as( Symbol.class ) ) );
        assertEquals( expected.length(), env.size() );
    }

    @Test
    public void _if_true() throws Exception
    {
        Environment env =
                makeEnvironment();

        // Everything is true, but false.

        assertEqualq(
                bTrue,
                cont().toStack(
                        cont -> Primitives._if(
                                env,
                                bTrue,
                                trueResult -> Primitives._quote( trueResult, cont ),
                                falseResult -> Primitives._quote( s("error"), cont ) ) ) );
        assertEqualq(
                Cons.NIL,
                cont().toStack(
                        cont -> Primitives._if(
                                env,
                                Cons.NIL,
                                trueResult -> Primitives._quote( trueResult, cont ),
                                falseResult -> Primitives._quote( s("error"), cont ) ) ) );
        assertEqualq(
                i313,
                cont().toStack(
                        cont -> Primitives._if(
                                env,
                                i313,
                                trueResult -> Primitives._quote( trueResult, cont ),
                                falseResult -> Primitives._quote( s("error"), cont ) ) ) );
        env.define( s313, s313 );
        assertEqualq(
                s313,
                cont().toStack(
                        cont -> Primitives._if(
                                env,
                                s313,
                                trueResult -> Primitives._quote( trueResult, cont ),
                                falseResult -> Primitives._quote( s("error"), cont ) ) ) );
    }

    private FirstClassObject _if2( Environment env, FirstClassObject test )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._if2(
                        ctx,
                        test,
                        trueResult -> cont.accept( trueResult ),
                        falseResult -> cont.accept( falseResult.setValue( s("false") ) ) ) );

        // Ensure proper context propagation.
        assertSame(ctx, result);

        return result.getValue();
    }

    @Test
    public void _if2() throws Exception
    {
        Environment env =
                makeEnvironment();

        assertEqualq( bTrue, _if2( env, bTrue ) );
        assertEqualq( Cons.NIL, _if2( env, Cons.NIL ) );
        assertEqualq( i313, _if2( env, i313 ) );
        env.define( s313, s313 );
        assertEqualq( s313, _if2( env, s313 ) );

        // Only #F is false.
        assertEqualq( s("false"), _if2( env, bFalse ) );
    }

    private FirstClassObject _and2( Environment env, String expressions )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._and2(
                        ctx,
                        Scut.as( Cons.class, parse( expressions ) ),
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _and2() throws Exception
    {
        Environment env =
                makeEnvironment();
        env.define( s("a"), i(5) );

        // No expressions is true.
        assertEqualq( bTrue, _and2( env, "()" ) );
        assertEqualq( bTrue, _and2( env, "(#t)" ) );
        // Result is the value of the last expression.
        assertEqualq( i(3), _and2( env, "(1 2 3)" ) );
        assertEqualq( i(5), _and2( env, "(1 a)" ) );

        // Only #F is false.
        assertEqualq( bFalse, _and2( env, "(#f)" ) );
        assertEqualq( bFalse, _and2( env, "(1 #f 3)" ) );
        // Short circuit: The unbound symbol must not be evaluated.
        assertEqualq( bFalse, _and2( env, "(#f unbound)" ) );
    }

    private FirstClassObject _assign2(
            Environment env,
            Symbol symbol,
            FirstClassObject value )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._assign2(
                        ctx,
                        symbol,
                        value,
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _assign2() throws Exception
    {
        Environment env =
                makeEnvironment();
        env.define( s("a"), i(1) );

        // The continuation receives the assigned value.
        assertEqualq( i313, _assign2( env, s("a"), i313 ) );
        assertEqualq( i313, env.get( s("a") ) );

        // Assignment modifies the binding in the parent environment.
        var child = env.extend( "child" );
        assertEqualq( i(2), _assign2( child, s("a"), i(2) ) );
        assertEqualq( i(2), env.get( s("a") ) );
    }

    @Test
    public void _assign2_unbound() throws Exception
    {
        Environment env =
                makeEnvironment();

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _assign2( env, s("unbound"), i313 ) );

        assertEquals( Code.SYMBOL_NOT_ASSIGNABLE, rx.getCode() );
    }

    private FirstClassObject _define2(
            Environment env,
            Symbol symbol,
            FirstClassObject value )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._define2(
                        ctx,
                        symbol,
                        value,
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _define2() throws Exception
    {
        Environment env =
                makeEnvironment();

        // The continuation receives the defined value.
        assertEqualq( i313, _define2( env, s("a"), i313 ) );
        assertEqualq( i313, env.get( s("a") ) );

        // Definition in a child environment shadows, leaving the parent unchanged.
        var child = env.extend( "child" );
        assertEqualq( i(2), _define2( child, s("a"), i(2) ) );
        assertEqualq( i(2), child.get( s("a") ) );
        assertEqualq( i313, env.get( s("a") ) );
    }

    @Test
    @Deprecated
    public void _if_false() throws Exception
    {
        Environment env =
                makeEnvironment();

        var result = cont().toStack(
                cont -> Primitives._if(
                        env,
                        bFalse,
                        trueResult -> Primitives._quote( s("error"), cont ),
                        falseResult -> Primitives._quote( falseResult, cont ) ) );

        assertEquals( bFalse, result );
    }

    @Test
    public void defineList() throws Exception
    {
        Environment e = new Environment( getClass().getSimpleName() );

        Cons expected = Scut.as( Cons.class, parse( "(a b c)" ) );

        var result = cont().toStack(
                cont -> Primitives._defineList(
                        e,
                        expected,
                        Scut.as( Cons.class, parse( "(1 2 3)" ) ),
                        env -> cont.accept( env ) ) );

        assertEqualq( e, result );
        assertEqualq( e.get( s("a") ), i(1) );
        assertEqualq( e.get( s("b") ), i(2) );
        assertEqualq( e.get( s("c") ), i(3) );
    }

    @Test
    public void defineList_lessValuesThanSymbols() throws Exception
    {
        Environment e = makeEnvironment();

        Cons expected = Scut.as( Cons.class, parse( "(a b)" ) );

        var result = cont().toStack(
                cont -> Primitives._defineList(
                        e,
                        expected,
                        Scut.as( Cons.class, parse( "(1)" ) ),
                        env -> cont.accept( env ) ) );

        assertEqualq( e, result );
        assertEqualq( e.get( s("a") ), i(1) );
        assertEqualq( e.get( s("b") ), Cons.NIL );
    }

    @Test
    public void defineList_moreValues() throws Exception
    {
        Environment e =
                makeEnvironment();
        Cons expected =
                Scut.as( Cons.class, parse( "(a b)" ) );

        var result = cont().toStack(
                cont -> Primitives._defineList(
                        e,
                        expected,
                        Scut.as( Cons.class, parse( "(1 2 3 4 5)" ) ),
                        env -> cont.accept( env ) ) );

        assertEqualq( e, result );
        assertEqualq( e.get( s("a") ), i(1) );
        assertEqualq( e.get( s("b") ), i(2) );
    }

    @Test
    public void x_map() throws Exception
    {
        try
        {
            var iev = scriptEngine().getInteraction();

            Cons expected = parse( "(b d f)" ).as( Cons.class );

            var result = cont().toStack(
                    cont -> Primitives._map(
                            iev,
                            s("cadr"),
                            Scut.as( Cons.class, parse( "((a b)(c d)(e f))" ) ),
                            cont ) );

            assertEqualq( expected, result );
        }
        catch ( Exception e )
        {
            fail( e.toString() );
        }
    }
}
