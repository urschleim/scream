/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2026 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;

/**
 * Adapts a continuation that receives a plain value to the context-style
 * continuation used by the new evaluation.  The environment of the received
 * context is dropped.
 * <p>
 * Used by operations that are already implemented context-style but are still
 * called from the old-style evaluation.  To be removed with the old-style
 * evaluation.
 *
 * @deprecated Only required during the migration to context-style evaluation.
 */
@Deprecated
public final class EvalCtxAdapter implements Cont<EvalCtx>
{
    private final Cont<FirstClassObject> _target;

    /**
     * @param target The continuation receiving the value of the context.
     */
    public EvalCtxAdapter( Cont<FirstClassObject> target )
    {
        _target = target;
    }

    @Override
    public Thunk accept( EvalCtx result ) throws RuntimeX
    {
        return _target.accept( result.getValue() );
    }
}
