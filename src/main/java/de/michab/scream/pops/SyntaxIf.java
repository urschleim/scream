/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.fcos.Syntax;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;

/**
 * {@code (if <test> <consequent> <alternate>)} syntax<br>
 * {@code (if <test> <consequent>)} syntax
 * <p>
 * {@code r7rs 4.1.5 p13}
 */
public class SyntaxIf extends Syntax
{
    private SyntaxIf()
    {
        super( "if" );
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
    protected Thunk _executeImpl2( EvalCtx ctx, Cons args,
            Cont<EvalCtx> c ) throws RuntimeX
    {
        long argsLen =
                checkArgumentCount( 2, 3, args );

        var test =
                args.getCar();
        var consequent =
                Scut.as( Cons.class, args.listTail( 1 ) ).getCar();

        Cont<EvalCtx> positive =
                result -> Primitives._eval2( result, consequent, c );

        // Without an alternate the false test result is the result.
        Cont<EvalCtx> negative = c;
        if ( argsLen == 3 )
        {
            var alternate =
                    Scut.as( Cons.class, args.listTail( 2 ) ).getCar();
            negative = result -> Primitives._eval2( result, alternate, c );
        }

        return Primitives._if2( ctx, test, positive, negative );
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
        tle.setPrimitive( new SyntaxIf() );

        return tle;
    }
}
