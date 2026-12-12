/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2023 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamEvaluator;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Continuation;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.Procedure;
import de.michab.scream.fcos.SchemeString;
import de.michab.scream.fcos.Symbol;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;

/**
 * {@code r7rs 6.11 Exceptions p54}
 */
public abstract class Exceptions_6_11
{
    private Exceptions_6_11()
    {
        throw new AssertionError();
    }

    static public final Procedure withExceptionHandlerProc( Environment closure )
    {
        return new Procedure( "with-exception-handler", closure )
        {
            @Override
            protected Thunk _executeImpl( EvalCtx ctx, Cons args,
                    Cont<EvalCtx> c )
                throws RuntimeX
            {
                checkArgumentCount( 2, args );

                Procedure handler =
                        Scut.as( Procedure.class, args.listRef( 0 ) );
                Procedure thunk =
                        Scut.as( Procedure.class, args.listRef( 1 ) );

                var evaluator = ScreamEvaluator.CONT.get();

                // The handlers active outside of this call.  Restored
                // explicitly, so that the result is independent of what
                // happened to the handler stack in between, for instance
                // through a continuation that left or reentered the scope.
                var outer = evaluator.exceptionHandlers();

                Cont<RuntimeX> _handler = rx -> {
                    // Errors in the handler procedure propagate to the
                    // parent exception handler.
                    evaluator.exceptionHandlers( outer );

                    if ( rx.getCode() == Code.RAISE )
                    {
                        // The continuation to use if we are continuable. This
                        // may be null if the exception is not continuable.
                        final Continuation continuableContinuation =
                                (Continuation)rx.getArgument( 0 );

                        // Resuming the continuation also reinstalls the
                        // handlers active at the raise, including this one.
                        Cont<EvalCtx> _exit = result -> {
                            return () -> {
                                if ( continuableContinuation == null )
                                    throw Raise.mNotContinuable();

                                return continuableContinuation.accept( result );
                            };
                        };

                        return handler.apply(
                                ctx,
                                (Cons)rx.getArgument(1),
                                _exit );
                    }

                    return () -> { throw rx; };
                };

                evaluator.pushExceptionHandler( _handler );

                return thunk.apply(
                        ctx,
                        Cons.NIL,
                        // This is the continuation taken if the
                        // thunk terminated without throwing.
                        result -> {
                            evaluator.exceptionHandlers( outer );
                            return c.accept( result );
                        });
            }
        };
    }

    static public final Procedure raiseProc( Environment e )
    {
        return new Procedure( "raise", e )
        {
            @Override
            protected Thunk _executeImpl( EvalCtx ctx, Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {
                checkArgumentCount( 1, args );

                // Non-continuable.
                return () ->  { throw Raise.mRaise( args ); };
            }
        };
    }

    static private final Procedure raiseContinuableProc( Environment e )
    {
        return new Procedure( "raise-continuable", e )
        {
            @Override
            protected Thunk _executeImpl( EvalCtx ctx, Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {
                checkArgumentCount( 1, args );

                // Continuable.
                return () ->  { throw Raise.mRaise( ctx, c, args ); };
            }
        };
    }

    /**
     * Scream specific {@code (error ...)} procedure.  Stops the
     * current computation with a runtime error.
     */
    static private Procedure errorProcedure( Environment e )
    {
        return new Procedure( "error", e )
        {
            @Override
            protected Thunk _executeImpl( EvalCtx ctx, Cons args, Cont<EvalCtx> c )
                    throws RuntimeX
            {
                checkArgumentCount( 1, Integer.MAX_VALUE, args );

                SchemeString message =
                        Scut.asNotNil( SchemeString.class, args.listRef( 0 ) );

                var splitMessage = message.getValue().split( ":" );

                var irritants =
                        Cons.asArray(
                        Scut.as( Cons.class, args.getCdr() ) );

                if ( splitMessage.length == 1 )
                {
                    RuntimeX result = new RuntimeX(
                            closure().getName(),
                            message,
                            irritants );

                    throw result;
                }
                else if ( splitMessage.length == 2 )
                {
                    RuntimeX result = new RuntimeX(
                            Symbol.createObject( splitMessage[0].strip() ),
                            SchemeString.make( splitMessage[1].strip() ),
                            irritants );
                    throw result;
                }

                throw Raise.mSyntaxErrorF(
                        getName(),
                        message );
            }
        };
    }

    /**
     * Base operations setup.
     *
     * @param tle A reference to the environment to be extended.
     * @return The extended environment.
     */
    public static Environment extendEnvironment( Environment tle )
            throws RuntimeX
    {
        tle.setPrimitive( errorProcedure( tle ) );
        tle.setPrimitive( withExceptionHandlerProc( tle ) );
        tle.setPrimitive( raiseProc( tle ) );
        tle.setPrimitive( raiseContinuableProc( tle ) );

        return tle;
    }
}
