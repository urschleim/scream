/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2022-2024 Michael G. Binz
 */
package de.michab.scream.util;

import java.util.Objects;

import org.smack.util.Holder;
import org.smack.util.FunctionalUtil.SupplierX;

import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.Procedure;

/**
 * Trampoline-based continuation-passing infrastructure used to evaluate
 * Scheme expressions without growing the Java call stack, and to
 * implement Scheme's {@code call-with-current-continuation} and
 * {@code with-exception-handler}/{@code raise} (r7rs 6.10, 6.11).
 * <p>
 * Computations are expressed as chains of {@link Thunk}s. {@link #toStack}
 * repeatedly runs a thunk chain to completion ({@link #trampoline}) and
 * returns the final result of type {@code T}. {@link RuntimeX}s that occur
 * while a chain is running are not propagated natively; instead they are
 * redirected to whichever {@link Cont} is currently on top of the handler
 * stack maintained by {@link #pushExceptionHandler} /
 * {@link #popExceptionHandler}, which is how
 * {@code with-exception-handler} is implemented.  The stack is immutable and
 * can be captured and reinstalled, see {@link #exceptionHandlers()}, so
 * that continuations can restore it.  An unmatched pop fails
 * fast (see {@link #popExceptionHandler}). All other, unchecked,
 * exceptions propagate natively.
 * <p>
 * A single instance is designed to be reused across many, possibly
 * nested or sequential, {@link #toStack} calls (see {@code ScreamEvaluator}
 * use through {@code evalFco}/{@code load}). This is essential for
 * escaping ("full", non-delimited) continuations captured via
 * {@code call-with-current-continuation}: such a continuation can be
 * invoked from a later, unrelated {@code toStack()} call and must still
 * be able to deliver its result to whichever call is running at that
 * moment, which is why {@link #_result} is a shared instance field rather
 * than call-local state (see its Javadoc for the concrete failure mode of
 * "fixing" that). A consequence is that instances are <b>not
 * thread-safe</b> and must be confined to a single thread; concurrent use
 * of one instance from multiple threads is unsupported.
 *
 * @param <T> The overall result type produced by a completed thunk chain.
 *
 * @author micbinz
 */
public class Continuation<T>
{
    private long _thunkCount;

    /**
     * Will receive the result for all continuation invocations.
     * <p>
     * This MUST be a shared instance field and must NOT be replaced by a
     * variable local to {@link #toStack(ToStackOp, Cont)}. Scheme's
     * {@code call-with-current-continuation} can capture a continuation in
     * one {@code toStack()} call and invoke it later, from a completely
     * different, later {@code toStack()} call on this same instance (see
     * {@code de.michab.scream.fcos.Continuation}, and the test
     * {@code R7rs_6_10_Control_features_Test#call_cc_restart_2}). Invoking
     * such an escaped continuation discards the later call's own
     * continuation chain and resumes the original, captured chain instead,
     * which bottoms out in the exit continuation created inline by
     * {@link #toStack(ToStackOp, Cont)}, belonging to the original,
     * by-then-already-returned call. For that exit continuation to still
     * be able to deliver its result to whichever
     * {@code toStack()} call is currently running its trampoline, the slot
     * it writes to has to be shared across calls, not call-local. A
     * call-local {@code Holder} looks like a safer, more "correct"
     * alternative but silently breaks cross-call/escaping continuations.
     */
    private final Holder<T> _result = new Holder<>();

    @FunctionalInterface
    public static interface ToStackOp<T> {
        Thunk call( Cont<T> c )
            throws RuntimeX;
    }

    @FunctionalInterface
    public static interface Cont<R> {
        Thunk accept(R result) throws RuntimeX;
    }

    @FunctionalInterface
    public static interface Thunk {
        Thunk run() throws RuntimeX;
    }

    /**
     * An immutable stack of exception handlers.  Because it is immutable it
     * can be captured by a continuation and reinstalled when the continuation
     * is resumed.
     */
    public static final class Handlers
    {
        private final Cont<RuntimeX> _handler;
        private final Handlers _parent;

        private Handlers( Cont<RuntimeX> handler, Handlers parent )
        {
            _handler = handler;
            _parent = parent;
        }
    }

    /**
     * The handler of the currently running {@link #toStack} call.  It
     * receives the exceptions no user handler is registered for.  It is not
     * part of {@link #_handlers} and therefore not captured by
     * continuations: A continuation can be resumed from a later
     * {@code toStack} call, and exceptions have to be delivered to that call.
     */
    private Cont<RuntimeX> _baseHandler;

    /**
     * The stack of handlers installed by {@code with-exception-handler}.
     * {@code null} if empty.
     */
    private Handlers _handlers;

    /**
     * An immutable stack of the before and after thunks of the active
     * {@code dynamic-wind} calls.  Because it is immutable it can be
     * captured by a continuation, which uses it to run the thunks that are
     * left or entered when it is resumed.
     */
    public static final class Winds
    {
        private final Procedure _before;
        private final Procedure _after;
        private final Winds _parent;
        private final int _depth;

        private Winds( Procedure before, Procedure after, Winds parent )
        {
            _before = before;
            _after = after;
            _parent = parent;
            _depth = depth( parent ) + 1;
        }

        public Procedure before()
        {
            return _before;
        }

        public Procedure after()
        {
            return _after;
        }

        public Winds parent()
        {
            return _parent;
        }

        /**
         * @param winds A stack of winds, may be {@code null}.
         * @return The number of entries in the stack.
         */
        public static int depth( Winds winds )
        {
            return winds == null ?
                    0 :
                    winds._depth;
        }
    }

    /**
     * The active {@code dynamic-wind} calls.  {@code null} if empty.
     */
    private Winds _winds;

    /**
     * Runs the passed thunk chain to completion, redirecting {@link RuntimeX}s
     * to the exception handler currently on top of the handler stack.
     *
     * @param t The thunk to execute.
     * @throws RuntimeX If the exception handler invoked for a {@link RuntimeX}
     * itself throws.
     */
    private void trampoline(
            Thunk t )
                    throws RuntimeX
    {
        while ( t != null )
        {
            _thunkCount++;

            try
            {
                t = t.run();
            }
            catch ( RuntimeX rx )
            {
                // The passed exception continuation is called. If this in
                // turn throws an exception then thunk processing is
                // terminated.
                var handlers = _handlers;
                t = (handlers != null ?
                        handlers._handler :
                        _baseHandler).accept( rx );
            }
        }
    }

    /**
     * @return The current value of the thunk counter. Used
     * in testing.
     */
    public long thunkCount()
    {
        return _thunkCount;
    }

    /**
     * Set the thunk counter.  Used in debugging.
     *
     * @param newValue The new value for the thunk counter.
     */
    public void thunkCount( long newValue )
    {
        _thunkCount = newValue;
    }

    /**
     * Execute a continuation-based operation with an exception handler and
     * return the result on the stack.
     *
     * @param <T> The result type.
     * @param op The operation to execute.
     * @param exceptionHandler The exception handler.  Must not
     * be {@code null}.
     * @return The result of the passed operation.
     * @throws RuntimeX
     */
    public
    T toStack(
            ToStackOp<T> op,
            Cont<RuntimeX> exceptionHandler )
        throws RuntimeX
    {
        Objects.requireNonNull( exceptionHandler );

        _result.set( null );

        // Nested calls, e.g. through include, must not see the handlers of
        // the outer call.  The state is restored also if handlers
        // were left on the stack by a non-local exit.
        var savedBase = _baseHandler;
        var savedHandlers = _handlers;
        var savedWinds = _winds;

        try
        {
            _baseHandler = exceptionHandler;
            _handlers = null;
            _winds = null;

            // Note: op.call(...) itself runs here, outside of trampoline()'s
            // catch. A synchronous throw from it (before it returns a Thunk)
            // is therefore not redirected through the handler stack above,
            // unlike every later step of the resulting chain. This is
            // harmless today only because the handler just pushed above is
            // already the one that would apply. Do not "fix" this by routing
            // it through the same catch -- re-entering that catch for the
            // very exception it just caught would loop forever.
            trampoline(
                    op.call( s -> { _result.set( s ); return null; } ) );

            return _result.get();
        }
        finally
        {
            _baseHandler = savedBase;
            _handlers = savedHandlers;
            _winds = savedWinds;
        }
    }

    /**
     * Execute a continuation-based operation and
     * return the result on the stack.
     *
     * @param <T> The result type.
     * @param op The operation to execute.
     * @return The result of the passed operation.
     * @throws RuntimeX
     */
    public
    T toStack( ToStackOp<T> op )
        throws RuntimeX
    {
        Holder<RuntimeX> exception = new Holder<>();

        Cont<RuntimeX> handler =
                ae -> {
                    exception.set( ae );
                    return null;
                };

        toStack( op, handler );

        if ( exception.get() != null )
            throw exception.get();

        return _result.get();
    }

    /**
     * Adapts a {@link SupplierX} typed to {@link RuntimeX} into a
     * {@link Thunk}.
     *
     * @param <R> The result type returned by the supplier.
     * @param supplier Supplies the value passed to {@code c}.
     * @param c Receives the supplied value.
     * @return A thunk.
     */
    public <R> Thunk toCont( SupplierX<R,RuntimeX> supplier, Cont<R> c )
    {
        return () -> c.accept( supplier.get() );
    }

    /**
     * Pushes an exception handler.
     *
     * @param handler The handler to push.
     */
    public void pushExceptionHandler( Cont<RuntimeX> handler )
    {
        _handlers = new Handlers(
                Objects.requireNonNull( handler ),
                _handlers );
    }

    /**
     * Removes and returns the exception handler currently on top of the
     * handler stack.
     *
     * @return The removed handler.
     * @throws IllegalStateException If called without a matching prior
     * {@link #pushExceptionHandler(Cont)}, i.e. the handler stack is empty.
     * This guards against a confusing raw {@code NoSuchElementException}
     * from an unbalanced push/pop in caller code.
     */
    public Cont<RuntimeX> popExceptionHandler()
    {
        if ( _handlers == null )
            throw new IllegalStateException(
                    "popExceptionHandler() called without a matching pushExceptionHandler()." );

        var result = _handlers._handler;
        _handlers = _handlers._parent;
        return result;
    }

    /**
     * @return The current stack of exception handlers.  Can be reinstalled
     * using {@link #exceptionHandlers(Handlers)}.
     */
    public Handlers exceptionHandlers()
    {
        return _handlers;
    }

    /**
     * Replaces the stack of exception handlers.
     *
     * @param handlers A stack of handlers received from
     * {@link #exceptionHandlers()}.
     */
    public void exceptionHandlers( Handlers handlers )
    {
        _handlers = handlers;
    }

    /**
     * @return The stack of active {@code dynamic-wind} calls,
     * {@code null} if there are none.
     */
    public Winds winds()
    {
        return _winds;
    }

    /**
     * Replaces the stack of active {@code dynamic-wind} calls.
     *
     * @param winds A stack of winds received from {@link #winds()}.
     */
    public void winds( Winds winds )
    {
        _winds = winds;
    }

    /**
     * Pushes a {@code dynamic-wind} call.
     *
     * @param before The before thunk.
     * @param after The after thunk.
     */
    public void pushWind( Procedure before, Procedure after )
    {
        _winds = new Winds(
                Objects.requireNonNull( before ),
                Objects.requireNonNull( after ),
                _winds );
    }
}
