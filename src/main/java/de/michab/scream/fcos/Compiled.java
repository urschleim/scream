/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2026 Michael G. Binz
 */
package de.michab.scream.fcos;

import de.michab.scream.RuntimeX;
import de.michab.scream.pops.EvalCtx;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;

/**
 * The result of a compile-call.
 *
 * @author micbinz
 */
public class Compiled extends FirstClassObject
{
    @Deprecated
    @FunctionalInterface
    public static interface L {
        Thunk accept(Environment e, Cont<FirstClassObject> c) throws RuntimeX;
    }
    @FunctionalInterface
    public static interface L2 {
        Thunk accept(EvalCtx e, Cont<EvalCtx> c) throws RuntimeX;
    }

    private static L2 wrap( L l )
    {
        return (ctx, c) -> l.accept(
                ctx.getEnvironment(),
                fco -> c.accept( ctx.setValue( fco ) ) );
    }

    /**
     * The actual lambda closure.
     */
    private final L2 _l;

    /**
     * A name.
     */
    private final String _name;

    /**
     * Context info for debugging.
     */
    private Cons _info;

    @Deprecated
    public Compiled( L l, String name )
    {
        _l = wrap(l);
        _name = name;
    }
    public Compiled( L2 l, String name )
    {
        _l = l;
        _name = name;
    }
    @Deprecated
    public Compiled( L l, Symbol name )
    {
        this( l, name.toString() );
    }
    @Deprecated
    public Compiled( L l )
    {
        this( l, "anonymous" );
    }
    public Compiled( L2 l )
    {
        this( l, "anonymous" );
    }

    @Override
    @Deprecated
    public Thunk evaluate( Environment e, Cont<FirstClassObject> c )
    {
        return () -> _l.accept(
                new EvalCtx( e ),
                ctx -> c.accept( ctx.getValue() ) );
    }

    @Override
    public Thunk ctEval( EvalCtx e, Cont<EvalCtx> c )
    {
        return () -> _l.accept( e, c );
    }

    @Override
    public String toString()
    {
        return  String.format(
                "<%s %s id=%d info=\"%s\">",
                typename(),
                _name,
                id(),
                _info );
    }

    public Compiled setInfo( Cons c )
    {
        _info = c;
        return this;
    }
}
