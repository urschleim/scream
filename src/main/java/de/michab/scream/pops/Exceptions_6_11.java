/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2023 Michael G. Binz
 */
package de.michab.scream.pops;

import java.io.IOException;
import java.util.EnumSet;
import java.util.Set;
import java.util.function.Predicate;

import org.smack.util.FunctionalUtil.FunctionX;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamEvaluator;
import de.michab.scream.fcos.Bool;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Continuation;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.ErrorObject;
import de.michab.scream.fcos.FirstClassObject;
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
                        // is null if the exception is not continuable.
                        final Continuation continuableContinuation =
                                rx.getArgument( 0 ) instanceof Continuation cc ?
                                        cc :
                                        null;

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

                    // An error raised by the system or by (error ...).  The
                    // handler receives the error as an error object.  It
                    // cannot be continued, so if the handler returns, the
                    // original error is passed on to the outer handlers.
                    return handler.apply(
                            ctx,
                            Cons.create( new ErrorObject( rx ) ),
                            result -> () -> { throw rx; } );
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

                // Raising an error object again passes on the original error.
                if ( args.getCar() instanceof ErrorObject eo )
                    return () -> { throw eo.getRuntimeX(); };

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

                var splitMessage = message.getValue().split( ":", 2 );

                var irritants =
                        Cons.asArray(
                        Scut.as( Cons.class, args.getCdr() ) );

                if ( splitMessage.length == 1 || splitMessage[1].isBlank() )
                {
                    throw new RuntimeX(
                            closure().getName(),
                            message,
                            irritants );
                }

                throw new RuntimeX(
                        Symbol.createObject( splitMessage[0].strip() ),
                        SchemeString.make( splitMessage[1].strip() ),
                        irritants );
            }
        };
    }

    /**
     * Creates a one-argument procedure that operates on the error object
     * passed as argument.
     */
    static private Procedure errorObjectProc(
            Environment e,
            String name,
            FunctionX<ErrorObject, FirstClassObject, RuntimeX> op )
    {
        return new Procedure( name, e )
        {
            @Override
            protected Thunk _executeImpl( EvalCtx ctx, Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {
                checkArgumentCount( 1, args );

                var result = op.apply(
                        Scut.asNotNil( ErrorObject.class, args.listRef( 0 ) ) );

                return c.accept( ctx.setValue( result ) );
            }
        };
    }

    /**
     * Creates a one-argument predicate that is {@code #f} for everything
     * that is not an error object.
     */
    static private Procedure errorObjectPredicate(
            Environment e,
            String name,
            Predicate<RuntimeX> test )
    {
        return new Procedure( name, e )
        {
            @Override
            protected Thunk _executeImpl( EvalCtx ctx, Cons args,
                    Cont<EvalCtx> c )
                            throws RuntimeX
            {
                checkArgumentCount( 1, args );

                var arg = args.listRef( 0 );

                return c.accept( ctx.setValue( Bool.createObject(
                        arg instanceof ErrorObject eo &&
                        test.test( eo.getRuntimeX() ) ) ) );
            }
        };
    }

    /**
     * @return {@code true} if the passed error or one of its causes is an
     * I/O error.  Needed since errors are wrapped when they are
     * raised in reflectively called Java code.
     */
    private static boolean isIoError( Throwable t )
    {
        for ( ; t != null ; t = t.getCause() )
        {
            if ( t instanceof IOException )
                return true;
            if ( t instanceof RuntimeX rx && rx.getCode() == Code.IO_ERROR )
                return true;
        }

        return false;
    }

    private static final Set<Code> READ_ERRORS = EnumSet.of(
            Code.PARSE_EXPECTED,
            Code.PARSE_UNEXPECTED,
            Code.PARSE_UNEXPECTED_EOF,
            Code.SCAN_UNBALANCED_COMMENT,
            Code.SCAN_UNBALANCED_QUOTE,
            Code.SCAN_UNEXPECTED_CHAR );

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

        tle.setPrimitive( errorObjectPredicate(
                tle, "error-object?", rx -> true ) );
        tle.setPrimitive( errorObjectPredicate(
                tle, "file-error?", Exceptions_6_11::isIoError ) );
        tle.setPrimitive( errorObjectPredicate(
                tle, "read-error?", rx -> READ_ERRORS.contains( rx.getCode() ) ) );
        tle.setPrimitive( errorObjectProc(
                tle,
                "error-object-message",
                eo -> SchemeString.make( eo.getRuntimeX().getRawMessage() ) ) );
        tle.setPrimitive( errorObjectProc(
                tle,
                "error-object-irritants",
                eo -> eo.getRuntimeX().getIrritants() ) );

        return tle;
    }
}
