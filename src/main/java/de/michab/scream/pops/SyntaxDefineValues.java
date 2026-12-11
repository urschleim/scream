/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2023 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.fcos.Syntax;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;

/**
 * {@code (define-values <formals> <expression>)} ; syntax<br>
 * <p>
 * {@code r7rs 5.3.3 p26 }
 */
public class SyntaxDefineValues extends Syntax
{
    private SyntaxDefineValues()
    {
        super( "define-values" );
    }

    @Override
    protected Thunk _executeImpl2( EvalCtx ctx, Cons args,
            Cont<EvalCtx> c ) throws RuntimeX
    {
        checkArgumentCount( 2, Integer.MAX_VALUE, args );

        FirstClassObject.setConstant( args );

        // Get the first argument, a list of symbols.
        var formals = Scut.as(
                Cons.class,
                args.listRef( 0 ),
                s-> {
                    throw Raise.mSyntaxError();
                } );

        // Get the second argument, an expression.
        var expression =
                args.listRef( 1 );

        return Primitives._eval2(
                ctx,
                expression,
                result -> Primitives._defineValues2(
                        result,
                        formals,
                        result.getValue(),
                        c ) );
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
        tle.setPrimitive( new SyntaxDefineValues() );

        return tle;
    }
}
