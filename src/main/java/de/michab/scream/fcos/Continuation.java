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

        // Recreates the exception handlers.
        var current = ScreamEvaluator.CONT.get();
        if ( current != null )
            current.exceptionHandlers( _handlers );

        return _cont.accept( _ctx.setValue( value ) );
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
