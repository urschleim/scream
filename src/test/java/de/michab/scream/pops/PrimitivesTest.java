/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2023 Michael G. Binz
 */
package de.michab.scream.pops;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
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
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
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
    @Deprecated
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
    public void _defineSymbols2() throws Exception
    {
        var env = makeEnvironment();
        var ctx = new EvalCtx( env );

        Cons expected = Scut.as( Cons.class, parse( "(a b c d e f)" ) );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._defineSymbols2(
                        ctx,
                        expected,
                        i313,
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );
        assertEqualq( i313, result.getValue() );
        for ( var symbol : expected )
            assertEqualq( i313, env.get( symbol.as( Symbol.class ) ) );
        assertEquals( expected.length(), env.size() );
    }

    @Test
    @Deprecated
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

    private FirstClassObject _eval2( Environment env, FirstClassObject fco )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._eval2(
                        ctx,
                        fco,
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _eval2() throws Exception
    {
        Environment env =
                makeEnvironment();
        env.define( s("a"), i(5) );

        // Self-evaluating objects, the empty list and symbols.
        assertEqualq( i313, _eval2( env, i313 ) );
        assertEqualq( bFalse, _eval2( env, bFalse ) );
        assertEqualq( Cons.NIL, _eval2( env, Cons.NIL ) );
        assertEqualq( i(5), _eval2( env, s("a") ) );
    }

    @Test
    public void _eval2_unbound() throws Exception
    {
        Environment env =
                makeEnvironment();

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _eval2( env, s("unbound") ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    @Test
    public void _quote2() throws Exception
    {
        var ctx = new EvalCtx( makeEnvironment() ).setValue( i313 );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._quote2( ctx, cont ) );

        // The context is passed on unchanged.
        assertSame( ctx, result );
        assertEqualq( i313, result.getValue() );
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

    private FirstClassObject _begin2( Environment env, String expressions )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._begin2(
                        ctx,
                        Scut.as( Cons.class, parse( expressions ) ),
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _begin2() throws Exception
    {
        Environment env =
                makeEnvironment();
        env.define( s("a"), i(5) );

        // No expressions results in the empty list.
        assertEqualq( Cons.NIL, _begin2( env, "()" ) );
        // Result is the value of the last expression.
        assertEqualq( i(1), _begin2( env, "(1)" ) );
        assertEqualq( i(3), _begin2( env, "(1 2 3)" ) );
        assertEqualq( i(5), _begin2( env, "(1 a)" ) );
        assertEqualq( bFalse, _begin2( env, "(1 #f)" ) );
    }

    @Test
    public void _begin2_errorCancelsSequence() throws Exception
    {
        Environment env =
                makeEnvironment();
        var ctx = new EvalCtx( env );

        // Records whether the probe expression was evaluated.
        var probeEvaluated = new boolean[]{ false };
        var probe = new FirstClassObject()
        {
            @Override
            protected Thunk ctEval( EvalCtx e, Cont<EvalCtx> c )
            {
                probeEvaluated[0] = true;
                return () -> c.accept( e.setValue( this ) );
            }
        };

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> new Continuation<EvalCtx>().toStack(
                                cont -> Primitives._begin2(
                                        ctx,
                                        Cons.create( s("unbound"), probe ),
                                        cont ) ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
        // The failing first expression cancels the sequence.
        assertFalse( probeEvaluated[0] );

        // Sanity check: The probe is evaluated if it is reached.
        new Continuation<EvalCtx>().toStack(
                cont -> Primitives._begin2(
                        ctx,
                        Cons.create( i(1), probe ),
                        cont ) );
        assertTrue( probeEvaluated[0] );
    }

    private FirstClassObject _or2( Environment env, String expressions )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._or2(
                        ctx,
                        Scut.as( Cons.class, parse( expressions ) ),
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _or2() throws Exception
    {
        Environment env =
                makeEnvironment();
        env.define( s("a"), i(5) );

        // No expressions is false.
        assertEqualq( bFalse, _or2( env, "()" ) );
        assertEqualq( bFalse, _or2( env, "(#f)" ) );
        assertEqualq( bFalse, _or2( env, "(#f #f)" ) );
        // Result is the value of the first true expression.
        assertEqualq( bTrue, _or2( env, "(#t)" ) );
        assertEqualq( i(1), _or2( env, "(1 2 3)" ) );
        assertEqualq( i(5), _or2( env, "(#f a 3)" ) );
        assertEqualq( i(3), _or2( env, "(#f #f 3)" ) );

        // Short circuit: The unbound symbol must not be evaluated.
        assertEqualq( i(1), _or2( env, "(1 unbound)" ) );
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
    @Deprecated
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
    @Deprecated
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
    @Deprecated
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

    private EvalCtx _defineList2(
            Environment env,
            String symbols,
            String values )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._defineList2(
                        ctx,
                        Scut.as( Cons.class, parse( symbols ) ),
                        Scut.as( Cons.class, parse( values ) ),
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result;
    }

    @Test
    public void defineList2() throws Exception
    {
        Environment e =
                makeEnvironment();

        var result = _defineList2( e, "(a b c)", "(1 2 3)" );

        assertSame( e, result.getEnvironment() );
        assertEqualq( i(1), e.get( s("a") ) );
        assertEqualq( i(2), e.get( s("b") ) );
        assertEqualq( i(3), e.get( s("c") ) );
        // The context value is the last defined value.
        assertEqualq( i(3), result.getValue() );
    }

    @Test
    public void defineList2_lessValuesThanSymbols() throws Exception
    {
        Environment e =
                makeEnvironment();

        var result = _defineList2( e, "(a b)", "(1)" );

        assertSame( e, result.getEnvironment() );
        assertEqualq( i(1), e.get( s("a") ) );
        assertEqualq( Cons.NIL, e.get( s("b") ) );
    }

    @Test
    public void defineList2_moreValues() throws Exception
    {
        Environment e =
                makeEnvironment();

        var result = _defineList2( e, "(a b)", "(1 2 3 4 5)" );

        assertSame( e, result.getEnvironment() );
        assertEqualq( i(1), e.get( s("a") ) );
        assertEqualq( i(2), e.get( s("b") ) );
        assertEquals( 2, e.size() );
    }

    private EvalCtx _defineValues2(
            Environment env,
            String symbols,
            FirstClassObject values )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._defineValues2(
                        ctx,
                        Scut.as( Cons.class, parse( symbols ) ),
                        values,
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result;
    }

    @Test
    public void _defineValues2() throws Exception
    {
        Environment env =
                makeEnvironment();

        var result = _defineValues2( env, "(a b c)", parse( "(1 2 3)" ) );

        assertEqualq( i(1), env.get( s("a") ) );
        assertEqualq( i(2), env.get( s("b") ) );
        assertEqualq( i(3), env.get( s("c") ) );
        // The result of define-values is constant.
        assertEqualq( Cons.NIL, result.getValue() );
    }

    @Test
    public void _defineValues2_singleValue() throws Exception
    {
        Environment env =
                makeEnvironment();

        // A non-list value is treated as a single-element list.
        var result = _defineValues2( env, "(a)", i313 );

        assertEqualq( i313, env.get( s("a") ) );
        assertEqualq( Cons.NIL, result.getValue() );
    }

    @Test
    public void _defineValues2_wrongNumberOfValues() throws Exception
    {
        Environment env =
                makeEnvironment();

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _defineValues2( env, "(a b)", parse( "(1)" ) ) );
        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );

        rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _defineValues2( env, "(a)", parse( "(1 2)" ) ) );
        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );

        assertEquals( 0, env.size() );
    }

    private FirstClassObject _do2(
            Environment env,
            String inits,
            String steps,
            String test,
            String commands )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result;
        try
        {
            result = new Continuation<EvalCtx>().toStack(
                    cont -> Primitives._do2(
                            ctx,
                            Scut.as( Cons.class, parse( inits ) ),
                            Scut.as( Cons.class, parse( steps ) ),
                            Scut.as( Cons.class, parse( test ) ),
                            Scut.as( Cons.class, parse( commands ) ),
                            cont ) );
        }
        finally
        {
            // The loop environment must not leak, also in case of errors.
            assertSame( env, ctx.getEnvironment() );
        }

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _do2() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        iev.define( s("acc"), i(0) );

        // Loop variable is stepped, the commands accumulate, the result
        // expression is evaluated after the loop.
        assertEqualq(
                i(6),
                _do2(
                        iev,
                        "((i 0))",
                        "((i (+ i 1)))",
                        "((= i 4) acc)",
                        "((set! acc (+ acc i)))" ) );
        assertEqualq( i(6), iev.get( s("acc") ) );

        // The loop variable is not visible outside.
        assertThrows(
                RuntimeX.class,
                () -> iev.get( s("i") ) );
    }

    @Test
    public void _do2_noStepNoCommands() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        // The test is immediately true, the value of the last result
        // expression is returned.
        assertEqualq(
                i(7),
                _do2( iev, "((i 7))", "()", "(#t i)", "()" ) );
        // No result expression: The test value is returned.
        assertEqualq(
                bTrue,
                _do2( iev, "((i 7))", "()", "(#t)", "()" ) );
    }

    @Test
    public void _do2_errorKeepsEnvironment() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        // The helper checks that the environment is unchanged.
        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _do2(
                                iev,
                                "((i 0))",
                                "((i (+ i 1)))",
                                "((= i 2) i)",
                                "(unbound)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    private FirstClassObject _resolve2( Environment env, Symbol symbol )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._resolve2(
                        ctx,
                        symbol,
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _resolve2() throws Exception
    {
        Environment env =
                makeEnvironment();
        env.define( s("a"), i313 );

        assertEqualq( i313, _resolve2( env, s("a") ) );

        // Resolution finds bindings in the parent environment and
        // prefers the innermost binding.
        var child = env.extend( "child" );
        assertEqualq( i313, _resolve2( child, s("a") ) );
        child.define( s("a"), i(2) );
        assertEqualq( i(2), _resolve2( child, s("a") ) );
        assertEqualq( i313, _resolve2( env, s("a") ) );
    }

    @Test
    public void _resolve2_unbound() throws Exception
    {
        Environment env =
                makeEnvironment();

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _resolve2( env, s("unbound") ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    private FirstClassObject _evalCons2( Environment env, String expressions )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._evalCons2(
                        ctx,
                        Scut.as( Cons.class, parse( expressions ) ),
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _evalCons2() throws Exception
    {
        Environment env =
                makeEnvironment();
        env.define( s("a"), i(5) );

        // An empty list results in an empty list.
        assertEqualq( Cons.NIL, _evalCons2( env, "()" ) );
        // Each element is evaluated and the results are in order.
        assertEqualq( parse( "(1 2 3)" ), _evalCons2( env, "(1 2 3)" ) );
        assertEqualq( parse( "(5 1 5)" ), _evalCons2( env, "(a 1 a)" ) );
    }

    @Test
    public void _evalCons2_quote() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        // Quoted expressions are evaluated to their datum.
        assertEqualq( parse( "(a (b))" ), _evalCons2( iev, "('a '(b))" ) );
    }

    @Test
    public void _evalCons2_unbound() throws Exception
    {
        Environment env =
                makeEnvironment();

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _evalCons2( env, "(1 unbound 3)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    private EvalCtx _bindValues2(
            Environment env,
            Environment extended,
            String bindings )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._bindValues2(
                        ctx,
                        extended,
                        Scut.as( Cons.class, parse( bindings ) ),
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result;
    }

    @Test
    public void _bindValues2() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        iev.define( s("x"), i(5) );
        var extended = iev.extend( "extended" );

        var result = _bindValues2(
                iev,
                extended,
                "(((a b) '(1 2)) ((c) x) ((d e) '(x 4)))" );

        // The context carries the extended environment.
        assertSame( extended, result.getEnvironment() );
        assertEqualq( i(1), extended.get( s("a") ) );
        assertEqualq( i(2), extended.get( s("b") ) );
        // The init expressions are evaluated in the original environment.
        assertEqualq( i(5), extended.get( s("c") ) );
        assertEqualq( s("x"), extended.get( s("d") ) );
        assertEqualq( i(4), extended.get( s("e") ) );
        // Nothing is defined in the original environment.
        assertThrows( RuntimeX.class, () -> iev.get( s("a") ) );
    }

    @Test
    public void _bindValues2_empty() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        var extended = iev.extend( "extended" );

        var result = _bindValues2( iev, extended, "()" );

        assertSame( extended, result.getEnvironment() );
    }

    @Test
    public void _bindValues2_wrongNumberOfValues() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        var extended = iev.extend( "extended" );

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _bindValues2( iev, extended, "(((a b) '(1)))" ) );

        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );
    }

    private FirstClassObject _let_values2(
            Environment env,
            Environment extended,
            String bindings,
            String body )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result;
        try
        {
            result = new Continuation<EvalCtx>().toStack(
                    cont -> Primitives._let_values2(
                            ctx,
                            extended,
                            Scut.as( Cons.class, parse( bindings ) ),
                            Scut.as( Cons.class, parse( body ) ),
                            cont ) );
        }
        finally
        {
            // The extended environment must not leak, also in case of errors.
            assertSame( env, ctx.getEnvironment() );
        }

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _let_values2() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        iev.define( s("x"), i(5) );
        var extended = iev.extend( "extended" );

        // The body sees the bindings and the result is the last body value.
        assertEqualq(
                i(2),
                _let_values2(
                        iev,
                        extended,
                        "(((a b) '(1 2)) ((c) x))",
                        "(a c b)" ) );
        assertEqualq( i(5), extended.get( s("c") ) );
        // Nothing is defined in the original environment.
        assertThrows( RuntimeX.class, () -> iev.get( s("a") ) );
    }

    @Test
    public void _let_values2_emptyBody() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        assertEqualq(
                Cons.NIL,
                _let_values2( iev, iev.extend( "extended" ), "(((a) 1))", "()" ) );
    }

    @Test
    public void _let_values2_wrongNumberOfValues() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        var extended = iev.extend( "extended" );

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _let_values2(
                                iev,
                                extended,
                                "(((a b) '(1)))",
                                "(a)" ) );

        assertEquals( Code.WRONG_NUMBER_OF_ARGUMENTS, rx.getCode() );
    }

    @Test
    public void _let_values2_bodyErrorKeepsEnvironment() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        var extended = iev.extend( "extended" );

        // The helper checks that the environment is unchanged.
        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _let_values2(
                                iev,
                                extended,
                                "(((a) 1))",
                                "(unbound)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    private FirstClassObject _let2(
            Environment env,
            Environment extended,
            String bindings,
            String body )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result;
        try
        {
            result = new Continuation<EvalCtx>().toStack(
                    cont -> Primitives._let2(
                            ctx,
                            extended,
                            Scut.as( Cons.class, parse( bindings ) ),
                            Scut.as( Cons.class, parse( body ) ),
                            cont ) );
        }
        finally
        {
            // The extended environment must not leak, also in case of errors.
            assertSame( env, ctx.getEnvironment() );
        }

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _let2() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        iev.define( s("x"), i(5) );
        var extended = iev.extend( "extended" );

        // The body sees the bindings and the result is the last body value.
        assertEqualq( i(5), _let2( iev, extended, "((a 1) (b x))", "(a b)" ) );
        assertEqualq( i(1), extended.get( s("a") ) );
        // Nothing is defined in the original environment.
        assertThrows( RuntimeX.class, () -> iev.get( s("a") ) );
    }

    @Test
    public void _let2_initsUseOuterEnvironment() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        iev.define( s("x"), i(5) );

        // The init of y sees the outer x, not the new binding of x.
        assertEqualq(
                i(5),
                _let2( iev, iev.extend( "extended" ), "((x 1) (y x))", "(y)" ) );
    }

    @Test
    public void _let2_emptyBody() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        assertEqualq(
                Cons.NIL,
                _let2( iev, iev.extend( "extended" ), "((a 1))", "()" ) );
    }

    @Test
    public void _let2_unbound() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        var extended = iev.extend( "extended" );

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _let2( iev, extended, "((a unbound))", "(a)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    @Test
    public void _let2_bodyErrorKeepsEnvironment() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        var extended = iev.extend( "extended" );

        // The helper checks that the environment is unchanged.
        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _let2( iev, extended, "((a 1))", "(unbound)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    private FirstClassObject _letRec2(
            Environment env,
            String bindings,
            String body,
            String symbols )
                    throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result;
        try
        {
            result = new Continuation<EvalCtx>().toStack(
                    cont -> Primitives._letRec2(
                            ctx,
                            Scut.as( Cons.class, parse( bindings ) ),
                            Scut.as( Cons.class, parse( body ) ),
                            Scut.as( Cons.class, parse( symbols ) ),
                            cont ) );
        }
        finally
        {
            // The letrec environment must not leak, also in case of errors.
            assertSame( env, ctx.getEnvironment() );
        }

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _letRec2() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        iev.define( s("x"), i(5) );

        // The body sees the bindings and the result is the last body value.
        assertEqualq(
                i(1),
                _letRec2( iev, "((a 1) (b x))", "(b a)", "(a b)" ) );
        // Nothing is defined in the original environment.
        assertThrows( RuntimeX.class, () -> iev.get( s("a") ) );
    }

    @Test
    public void _letRec2_recursion() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        // The inits can refer to the bound symbols: The lambda body resolves
        // the symbol a at call time.
        assertEqualq(
                i(7),
                _letRec2(
                        iev,
                        "((f (lambda () a)) (a 7))",
                        "((f))",
                        "(f a)" ) );
    }

    @Test
    public void _letRec2_emptyBody() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        assertEqualq(
                Cons.NIL,
                _letRec2( iev, "((a 1))", "()", "(a)" ) );
    }

    @Test
    public void _letRec2_unbound() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _letRec2( iev, "((a unbound))", "(a)", "(a)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    @Test
    public void _letRec2_bodyErrorKeepsEnvironment() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        // The helper checks that the environment is unchanged.
        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _letRec2( iev, "((a 1))", "(unbound)", "(a)" ) );

        assertEquals( Code.SYMBOL_NOT_DEFINED, rx.getCode() );
    }

    @Test
    @Deprecated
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

    private FirstClassObject _map2( Environment env, Symbol procedure, String list )
            throws Exception
    {
        var ctx = new EvalCtx( env );

        EvalCtx result = new Continuation<EvalCtx>().toStack(
                cont -> Primitives._map2(
                        ctx,
                        procedure,
                        Scut.as( Cons.class, parse( list ) ),
                        cont ) );

        // Ensure proper context propagation.
        assertSame( ctx, result );

        return result.getValue();
    }

    @Test
    public void _map2() throws Exception
    {
        var iev = scriptEngine().getInteraction();

        assertEqualq(
                parse( "(b d f)" ),
                _map2( iev, s("cadr"), "((a b)(c d)(e f))" ) );
        // An empty list results in an empty list.
        assertEqualq(
                Cons.NIL,
                _map2( iev, s("cadr"), "()" ) );
    }

    @Test
    public void _map2_notAProcedure() throws Exception
    {
        var iev = scriptEngine().getInteraction();
        iev.define( s("notAProcedure"), i313 );

        RuntimeX rx =
                assertThrows(
                        RuntimeX.class,
                        () -> _map2( iev, s("notAProcedure"), "((a b))" ) );

        assertEquals( Code.TYPE_ERROR, rx.getCode() );
    }
}
