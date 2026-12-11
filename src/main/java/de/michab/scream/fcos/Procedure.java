/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.fcos;

import de.michab.scream.RuntimeX;
import de.michab.scream.pops.EvalCtx;
import de.michab.scream.pops.EvalCtxAdapter;
import de.michab.scream.pops.Primitives;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;

/**
 * Represents a Scheme procedure.
 */
public class Procedure
    extends Operation
{
    /**
     * The name of the type as used by error reporting.
     *
     * @see FirstClassObject#typename()
     */
    public static final String TYPE_NAME = "procedure";

    /**
     * This procedure's effective environment.
     *
     * @label effective environment
     */
    private final Environment _closure;

    /**
     * The context environment at the call site of the procedure.
     */
    private Environment _context;

    /**
     * {@code true} if the body of this procedure is implemented in Java by
     * overriding the old-style {@code _executeImpl(Environment, Cons, Cont)}.
     */
    private final boolean _javaDefined;

    /**
     * A constructor for Java-defined procedures.
     *
     * @param name The symbolic name for the new procedure.
     */
    protected Procedure( String name, Environment closure )
    {
        super( Symbol.createObject( name ) );

        _closure = closure;
        _javaDefined = true;
    }

    /**
     * Constructor used to create Scheme-defined procedures.
     *
     * @param closure The new procedure's closure.
     * @param args The list of formal arguments.
     * @param body The body of the new procedure.
     * @throws RuntimeX In case an error occurred.
     */
    public Procedure(
            Environment closure,
            FirstClassObject args,
            Cons body  )
                    throws RuntimeX
    {
        super( args, body );

        _closure = closure;
        _javaDefined = false;
    }

    /**
     * Evaluates the arguments in the received environment and executes
     * the Procedure.
     *
     * @param e The environment used for argument evaluation.
     * @param args The arguments for the execution.
     * @param c Receives the result.
     * @return A thunk.
     * @throws RuntimeX
     */
    @Override
    @Deprecated
    public final Thunk execute( Environment e, Cons args, Cont<FirstClassObject> c )
        throws RuntimeX
    {
        return execute2(
                new EvalCtx( e ),
                args,
                new EvalCtxAdapter( c ) );
    }

    /**
     * Evaluates the arguments in the environment of the received context and
     * executes the Procedure.
     *
     * @param ctx The context whose environment is used for argument
     * evaluation.
     * @param args The arguments for the execution.
     * @param c Receives the context holding the result.
     * @return A thunk.
     * @throws RuntimeX
     */
    @Override
    protected final Thunk execute2( EvalCtx ctx, Cons args, Cont<EvalCtx> c )
        throws RuntimeX
    {
        _context = ctx.getEnvironment();

        return Primitives._evalCons2(
                ctx,
                args,
                evaluated -> apply2(
                        ctx,
                        Scut.as( Cons.class, evaluated.getValue() ),
                        c ) );
    }

    /**
     * Executes this Procedure with the passed arguments.
     * The arguments are expected to be already evaluated.
     * No environment needed since the Procedure is executed
     * in its closure.  The environment at the call site is available
     * via {@link #context()}.
     * <p>
     * Java-defined procedures implement their body by overriding
     * {@code _executeImpl(Environment, Cons, Cont)} (see {@link Operation}),
     * not this operation.
     *
     * @param args The already evaluated arguments.
     * @param c The result.
     * @return A thunk.
     * @throws RuntimeX
     */
    @Deprecated
    public Thunk apply( Cons args, Cont<FirstClassObject> c  )
            throws RuntimeX
    {
        // Java-defined procedures are still old-style.
        if ( _javaDefined )
            return _executeImpl(
                    _closure,
                    args,
                    c );

        return apply2(
                new EvalCtx( _closure ),
                args,
                new EvalCtxAdapter( c ) );
    }

    /**
     * Executes this Procedure with the passed arguments.
     * The arguments are expected to be already evaluated.  The procedure is
     * executed in its closure, the environment of the passed context is
     * neither used nor modified.
     *
     * @param ctx The context receiving the result.
     * @param args The already evaluated arguments.
     * @param c Receives the passed context holding the result.
     * @return A thunk.
     * @throws RuntimeX
     */
    public Thunk apply2( EvalCtx ctx, Cons args, Cont<EvalCtx> c  )
            throws RuntimeX
    {
        // Java-defined procedures are still old-style.  They implement
        // either the old apply or _executeImpl.
        if ( _javaDefined )
            return apply(
                    args,
                    result -> c.accept( ctx.setValue( result ) ) );

        return _executeImpl2(
                new EvalCtx( _closure ),
                args,
                result -> c.accept( ctx.setValue( result.getValue() ) ) );
    }

    /**
     * @return The Procedure's closure.
     */
    protected Environment closure()
    {
        return _closure;
    }

    /**
     * @return The context environment at the call site of the procedure.
     */
    protected Environment context()
    {
        return _context;
    }
}
