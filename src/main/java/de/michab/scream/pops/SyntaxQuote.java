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
 * {@code (quote <datum>)} syntax
 * <p>
 * {@code r7rs 4.1.2 p12}
 */
public class SyntaxQuote extends Syntax
{
    private SyntaxQuote()
    {
        super( "quote" );
    }

    @Override
    protected Thunk _executeImpl2( EvalCtx ctx, Cons args,
            Cont<EvalCtx> c ) throws RuntimeX
    {
        checkArgumentCount( 1, args );

        // Quote the result as a constant.
        return c.accept(
            ctx.setValue(
                FirstClassObject.setConstant(
                    args.getCar() ) ) );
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
        tle.setPrimitive( new SyntaxQuote() );

        return tle;
    }
}
