/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2023 Michael G. Binz
 */
package de.michab.scream.fcos;

import de.michab.scream.RuntimeX;
import de.michab.scream.ScreamEvaluator;
import de.michab.scream.pops.EvalCtx;
import de.michab.scream.pops.Primitives;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Continuation.Winds;
import de.michab.scream.util.Scut;

/**
 * The continuation-type that is passed as an exit procedure into the
 * procedure received by {@code call-with-current-continuation}.
 *
 * @author micbinz
 */
public class Continuation extends Procedure implements Cont<EvalCtx>
{
    private final EvalCtx _ctx;
    private final Environment _environment;
    private final Cont<EvalCtx> _cont;

    /**
     * The exception handlers that were active at the point of capture.
     */
    private final de.michab.scream.util.Continuation.Handlers _handlers;

    /**
     * The active dynamic-wind calls at the point of capture.
     */
    private final Winds _winds;

    /**
     * Create an instance.
     *
     * @param ctx The context at the point of capture.  Resuming the
     * continuation recreates its environment.
     * @param continuation The continuation to execute.
     */
    public Continuation(
            EvalCtx ctx,
            Cont<EvalCtx> continuation )
    {
        super( "callcc", ctx.getEnvironment() );

        _ctx = ctx;
        _environment = ctx.getEnvironment();
        _cont = continuation;

        var current = ScreamEvaluator.CONT.get();
        _handlers = current != null ?
                current.exceptionHandlers() :
                null;
        _winds = current != null ?
                current.winds() :
                null;
    }

    /**
     * Runs the after thunks of the dynamic-wind calls that are left and the
     * before thunks of the ones that are entered when moving from one
     * dynamic extent to another.
     *
     * @param evaluator The evaluator holding the current winds.
     * @param from The current extent.
     * @param to The target extent.
     * @param then The thunk to continue with after the transfer.
     * @return A thunk.
     */
    private Thunk transfer(
            de.michab.scream.util.Continuation<?> evaluator,
            Winds from,
            Winds to,
            Thunk then )
        throws RuntimeX
    {
        if ( from == to )
            return then;

        if ( Winds.depth( from ) >= Winds.depth( to ) )
        {
            // Leave the innermost current extent.
            evaluator.winds( from.parent() );

            return from.after().apply(
                    new EvalCtx( _environment ),
                    Cons.NIL,
                    r -> transfer( evaluator, from.parent(), to, then ) );
        }

        // Enter the target extent: First the surrounding ones.
        return transfer(
                evaluator,
                from,
                to.parent(),
                () -> to.before().apply(
                        new EvalCtx( _environment ),
                        Cons.NIL,
                        r -> {
                            evaluator.winds( to );
                            return then;
                        } ) );
    }

    /**
     * Resumes the captured computation.
     *
     * @param value The value passed to the continuation.
     * @return A thunk.
     * @throws RuntimeX
     */
    private Thunk resume( FirstClassObject value ) throws RuntimeX
    {
        // Recreates the original environment.
        _ctx.setEnvironment( _environment );

        var current = ScreamEvaluator.CONT.get();

        Thunk resume = () -> {
            // Recreates the exception handlers.
            if ( current != null )
                current.exceptionHandlers( _handlers );

            return _cont.accept( _ctx.setValue( value ) );
        };

        if ( current == null )
            return resume;

        return transfer( current, current.winds(), _winds, resume );
    }

    /**
     * (call-with-current-continuation ...
     */
    static private Procedure callccProc( Environment e )
    {
        return new Procedure( "call-with-current-continuation", e )
        {
            @Override
            protected Thunk _executeImpl(
                    EvalCtx ctx,
                    Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {
                checkArgumentCount( 1, args );

                var proc = Scut.as(
                        Procedure.class,
                        args.getCar() );

                return proc.apply(
                        ctx,
                        Cons.create(
                                new Continuation( ctx, c ) ),
                        c );
            }
        };
    }

    /**
     * (call-with-values ...
     */
    static private Procedure callWithValuesProc( Environment e )
    {
        return new Procedure( "call-with-values", e )
        {

            @Override
            protected Thunk _executeImpl(
                    EvalCtx ctx,
                    Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {

                checkArgumentCount( 2, args );

                var producer = Scut.as(
                        Procedure.class,
                        args.listRef(0) );
                var consumer = Scut.as(
                        Procedure.class,
                        args.listRef(1) );

                Cont<Cons> branch = values ->
                {
                    return consumer.apply(
                            ctx,
                            values,
                            c );
                };

                return producer.apply(
                        ctx,
                        Cons.NIL,
                        result -> Primitives._cast(
                                Cons.class,
                                result.getValue(),
                                branch ) );
            }
        };
    }

    /**
     * (dynamic-wind before thunk after)
     */
    static private Procedure dynamicWindProc( Environment e )
    {
        return new Procedure( "dynamic-wind", e )
        {
            @Override
            protected Thunk _executeImpl(
                    EvalCtx ctx,
                    Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {
                checkArgumentCount( 3, args );

                var before = Scut.asNotNil(
                        Procedure.class,
                        args.listRef( 0 ) );
                var thunk = Scut.asNotNil(
                        Procedure.class,
                        args.listRef( 1 ) );
                var after = Scut.asNotNil(
                        Procedure.class,
                        args.listRef( 2 ) );

                var evaluator = ScreamEvaluator.CONT.get();

                return before.apply(
                        ctx,
                        Cons.NIL,
                        b -> {
                            var outer = evaluator.winds();
                            evaluator.pushWind( before, after );

                            return thunk.apply(
                                    ctx,
                                    Cons.NIL,
                                    result -> {
                                        var value = result.getValue();
                                        evaluator.winds( outer );

                                        return after.apply(
                                                ctx,
                                                Cons.NIL,
                                                a -> c.accept(
                                                        ctx.setValue( value ) ) );
                                    } );
                        } );
            }
        };
    }

    @Override
    protected Thunk _executeImpl( EvalCtx ctx, Cons args,
            Cont<EvalCtx> c ) throws RuntimeX
    {
        return resume(
                args.length() == 1 ?
                        args.getCar() :
                        args );
    }

    /**
     * Operations setup.
     *
     * @param tle The toplevel-environment to extend.
     * @return The extended environment.
     * @throws RuntimeX
     */
    public static Environment extendTopLevelEnvironment( Environment tle )
            throws RuntimeX
    {
        tle.setPrimitive( callWithValuesProc( tle ) );
        tle.setPrimitive( dynamicWindProc( tle ) );
        var ccc = callccProc( tle );
        tle.setPrimitive( ccc );
        tle.define( Symbol.createObject( "call/cc" ), ccc );

        return tle;
    }

    @Override
    public Thunk accept( EvalCtx result ) throws RuntimeX
    {
        return resume( result.getValue() );
    }
}
