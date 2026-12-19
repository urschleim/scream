/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2022-2026 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.RuntimeX;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;

/**
 * A continuation that passes the value of the context it receives on to a
 * caller's context.  The environment of the received context is ignored.
 * <p>
 * This property allows proper tail calls (r7rs 3.5): If a continuation that
 * is to be passed to a call already is a {@code Return}, then it can be
 * passed on unchanged instead of being wrapped into another {@code Return}.
 * The continuation chain then does not grow for calls in tail position.
 * <p>
 * Do not use this type for continuations that do more than forward the value,
 * since they could be dropped by {@link #of(EvalCtx, Cont)}.
 */
public final class Return implements Cont<EvalCtx>
{
    private final EvalCtx _callerCtx;
    private final Cont<EvalCtx> _caller;

    private Return( EvalCtx callerCtx, Cont<EvalCtx> caller )
    {
        _callerCtx = callerCtx;
        _caller = caller;
    }

    /**
     * Creates a continuation that passes the received value to the passed
     * continuation, using the passed context.
     *
     * @param callerCtx The context receiving the value.
     * @param caller The continuation receiving the caller's context.
     * @return {@code caller} if it already is a {@code Return}, otherwise
     * a new instance.
     */
    public static Cont<EvalCtx> of( EvalCtx callerCtx, Cont<EvalCtx> caller )
    {
        return caller instanceof Return ?
                caller :
                new Return( callerCtx, caller );
    }

    @Override
    public Thunk accept( EvalCtx result ) throws RuntimeX
    {
        return _caller.accept( _callerCtx.setValue( result.getValue() ) );
    }
}
