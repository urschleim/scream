/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2023 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.fcos.Syntax;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;

/**
 * {@code (and <test₁> ...)} syntax
 * <p>
 * {@code r7rs 4..2.1 p15}
 */
public class SyntaxAnd extends Syntax
{
    private SyntaxAnd()
    {
        super( "and" );
    }

    @Override
    @Deprecated
    protected Thunk _executeImpl( Environment e, Cons args,
            Cont<FirstClassObject> c ) throws RuntimeX
    {
        return _executeImpl2(
                new EvalCtx( e ),
                args,
                new EvalCtxAdapter( c ) );
    }

    @Override
    protected Thunk _executeImpl2( EvalCtx e, Cons args,
            Cont<EvalCtx> c ) throws RuntimeX
    {
        checkArgumentCount( 0, Integer.MAX_VALUE, args );

        return Primitives._and2(
                e,
                args,
                c);
    }

    /**
     * Base operations setup.
     *
     * @param tle A reference to the environment to be extended.
     * @return The extended environment.
     */
    public static Environment extendNullEnvironment( Environment tle )
            throws RuntimeX
    {
        tle.setPrimitive( new SyntaxAnd() );

        return tle;
    }
}
