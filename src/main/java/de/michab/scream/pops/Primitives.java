/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2022-2026 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.Bool;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.fcos.Procedure;
import de.michab.scream.fcos.Symbol;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;

/**
 * Implementations of the interpreter primitives.
 *
 * @author micbinz
 */
public class Primitives
{
    /**
     * Casts a FirstClassObject to a certain class and passes the casted object
     * to its continuation.
     *
     * @param <T> The target type of the cast.
     * @param cl The target type's class object.
     * @param fco The object to cast.
     * @param c The continuation receiving the cast object.
     * @return The thunk.
     */
    static public <T extends FirstClassObject> Thunk _cast(
            Class<T> cl,
            FirstClassObject fco,
            Cont<T> c )
    {
        return () -> c.accept( Scut.as( cl, fco ) );
    }

    /**
     * The if condition.
     *
     * @param ctx The evaluation context used for evaluating the test.
     * @param test The test.  If the test evaluates to true, then the result
     * of the evaluation is passed to the true branch.  Otherwise
     * the false branch receives false.
     * @param trueBranch Taken if test evaluates to true.
     * @param falseBranch Taken if test evaluates to false.
     * @return A thunk.
     */
    public static Thunk _if(
            EvalCtx ctx,
            FirstClassObject test,
            Cont<EvalCtx> trueBranch,
            Cont<EvalCtx> falseBranch )
    {
        return () -> {
            Cont<EvalCtx> branch = testResult ->
            {
                return Bool.isTrue( testResult.getValue() ) ?
                        trueBranch.accept( testResult ) :
                        falseBranch.accept( testResult );
            };

            return FirstClassObject.ctEvalS( ctx.setValue(test), branch );
        };
    }

    /**
     * Shortcut and.
     *
     * @param ctx The evaluation context.
     * @param expressions The list of tests.
     * @param c The continuation receiving the context holding {@code #t}
     * for an empty list, the value of the first false test, or the value
     * of the last test.
     * @return A thunk.
     */
    public static Thunk _and(
            EvalCtx ctx,
            Cons expressions,
            Cont<EvalCtx> c )
    {
        if ( expressions == Cons.NIL )
            return () -> c.accept( ctx.setValue( Bool.T ) );

        var rest = (Cons)expressions.getCdr();

        // The value of the last test is the result.
        if ( rest == Cons.NIL )
            return Primitives._eval(
                    ctx,
                    expressions.getCar(),
                    c );

        return Primitives._eval(
                ctx,
                expressions.getCar(),
                result -> Bool.isTrue( result.getValue() ) ?
                        _and( ctx, rest, c ) :
                        c.accept( result ) );
    }

    /**
     * Assign an existing value.
     *
     * @param ctx The evaluation context containing the environment and the
     * value to be assigned.  The value is not evaluated, but assigned as-is.
     * @param symbol The symbol to set.
     * @param value The value to assign.
     * @param result A continuation receiving the assigned value. This is
     * the evaluation context holding the assigned value.
     * @return A thunk.
     * @see #_define(Environment, Symbol, FirstClassObject, Cont)
     */
    public static Thunk _assign(
            EvalCtx ctx,
            Symbol symbol,
            FirstClassObject value,
            Cont<EvalCtx> result )
    {
        return () -> {
            ctx.getEnvironment().assign( symbol, value );
            return result.accept( ctx.setValue( value ) );
        };
    }

    /**
     * Define a new value.
     *
     * @param ctx The evaluation context.  Its environment receives the
     * definition.
     * @param symbol The symbol to set.
     * @param value The value.
     * @param result A continuation receiving the context holding the value.
     * @return A thunk.
     */
    public static Thunk _define(
            EvalCtx ctx,
            Symbol symbol,
            FirstClassObject value,
            Cont<EvalCtx> result )
    {
        return () -> {
            ctx.getEnvironment().define( symbol, value );
            return result.accept( ctx.setValue( value ) );
        };
    }

    /**
     * Binds a list of symbols in the environment of the passed context to
     * a value.
     *
     * @param ctx The evaluation context.  Its environment receives the
     * bindings.
     * @param symbols The symbols to bind.
     * @param value The value to bind.
     * @param c Receives the context.
     * @return A thunk.
     */
    static Thunk _defineSymbols(
            EvalCtx ctx,
            Cons symbols,
            FirstClassObject value,
            Cont<EvalCtx> c )
    {
        return () -> {
            var circular = new Cons( value, Cons.NIL );
            circular.setCdr( circular );

            return _defineList(
                    ctx,
                    symbols,
                    circular,
                    c );
        };
    }

    /**
     * Defines a list of symbols in the environment of the passed context.
     *
     * @param ctx The evaluation context.  Its environment receives the
     * definitions.
     * @param symbols The symbols to define.
     * @param values The values to define.  If the list of values is shorter
     * than the list of symbols, then the symbols to the end of the list are
     * defined to {@code Cons.NIL}.
     * @param c Receives the context.
     * @return A thunk.
     */
    static Thunk _defineList(
            EvalCtx ctx,
            Cons symbols,
            Cons values,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( symbols == Cons.NIL )
                return c.accept( ctx );

            var firstSymbol =
                    Scut.as( Symbol.class, symbols.getCar() );
            var firstValue = values == Cons.NIL ?
                    Cons.NIL:
                    values.getCar();
            var restSymbols =
                    Scut.as( Cons.class, symbols.getCdr() );
            var restValues =
                    values == Cons.NIL ?
                            Cons.NIL :
                            Scut.as( Cons.class, values.getCdr() );

            return _define(
                    ctx,
                    firstSymbol,
                    firstValue,
                    ignored -> _defineList(
                            ctx,
                            restSymbols,
                            restValues,
                            c ) );
        };
    }

    /**
     * Makes the list of values received by a multi-value binding.
     *
     * @param symbols The symbols to be bound.
     * @param evalResult The evaluated values.  If this is a single fco, it is
     * placed in a single element list.  If this is already a list it is not changed.
     * @return The list of values.
     * @throws RuntimeX If the number of values does not correspond to the
     * number of {@code symbols}.
     */
    private static Cons _valueList( Cons symbols, FirstClassObject evalResult )
            throws RuntimeX
    {
        // Make a list from the evaluation result.
        Cons v_ = ! FirstClassObject.is( Cons.class, evalResult ) ?
            // We received only a single value, transform to a
            // single-element list.
            new Cons( evalResult ) :
            // Was already a list.
            Scut.as( Cons.class, evalResult );

        var receivedValueCount = v_.length();

        if ( receivedValueCount != symbols.length() )
            throw Raise.mWrongNumberOfArguments(
                    symbols.length(),
                    receivedValueCount );

        return v_;
    }

    /**
     * Define the values for a multi-value operation.
     *
     * TODO This has been migrated to EvalCtx without further changes.
     * It looks as if this could be reworked, the reason for the evalresult parameter
     * is not clear, as well as the constant Cons.NIL in the result.
     *
     * @param target The environment to extend with the definitions.
     * @param symbols The symbols to be bound.
     * @param evalResult The evaluated values.  If this is a single fco, it is
     * placed in a single element list.  If this is already a list it is not changed.
     * The list length must correspond to the length of {@code symbols}.
     * @param c Returns Cons.NIL.
     * @return A thunk.
     */
    static public Thunk _defineValues(
            EvalCtx ctx,
            Cons symbols,
            FirstClassObject evalResult,
            Cont<EvalCtx> c)
    {
        return () -> {
            var v_ = _valueList( symbols, evalResult );

            return Primitives._defineList(
                    ctx,
                    symbols,
                    v_,
                    // Constant result of the define-values procedure.
                    // TODO: Note that the result value is not used in
                    // production code but checked in tests. See also
                    // the TODO above.
                    ignored -> c.accept( ctx.setValue( Cons.NIL ) ) );
        };
    }

    /**
     * Evaluate a list of expressions and return the value of the final element.
     *
     * @param ctx The evaluation context.
     * @param body A list of expressions.
     * @param c The continuation receiving the context holding the value
     * of the last expression, or the empty list if there is none.  If the
     * evaluation of an expression fails, the remaining expressions are not
     * evaluated.
     * @return A thunk.
     */
    public static Thunk _begin(
            EvalCtx ctx,
            Cons body,
            Cont<EvalCtx> c )
                    throws RuntimeX
    {
        if ( body == Cons.NIL )
            return c.accept( ctx.setValue( Cons.NIL ) );

        var rest = (Cons)body.getCdr();

        // The value of the last expression is the result.
        if ( rest == Cons.NIL )
            return Primitives._eval( ctx, body.getCar(), c );

        return Primitives._eval(
                ctx,
                body.getCar(),
                ignored -> _begin( ctx, rest, c ) );
    }

    /**
     * Last phase of do iteration binding.  Creates the frame for the next
     * iteration.  Each iteration gets new bindings, so closures and
     * continuations created in different iterations do not share them.
     *
     * @param ctx The evaluation context.  Its environment is set to the new
     * frame.
     * @param parent The environment surrounding the do expression.  Also
     * the parent of the new frame.
     * @param vars The list of all loop variables.
     * @param current The frame of the current iteration.  Variables without
     * a step keep their value from this frame.
     * @param toBind The (symbol . value) pairs of the evaluated steps.
     * @param c The continuation receiving the context.
     * @return A thunk.
     */
    private static Thunk _bindDoFinish(
            EvalCtx ctx,
            Environment parent,
            Cons vars,
            Environment current,
            Cons toBind,
            Cont<EvalCtx> c )
    {
        return () -> {
            // TODO ENV_EXTEND
            var frame = parent.extend( Symbol.createObject( "x_do" ) );

            for ( Cons v = vars ; v != Cons.NIL ; v = (Cons)v.getCdr() )
            {
                var variable = Scut.as( Symbol.class, v.getCar() );
                frame.define( variable, current.get( variable ) );
            }

            for ( Cons p = toBind ; p != Cons.NIL ; p = (Cons)p.getCdr() )
            {
                var pair = (Cons)p.getCar();
                frame.define(
                        Scut.as( Symbol.class, pair.getCar() ),
                        pair.getCdr() );
            }

            return c.accept( ctx.setEnvironment( frame ) );
        };
    }

    /**
     * Performs the iteration step bindings of a do expression.
     *
     * @param ctx The evaluation context.  Its environment is the frame of
     * the current iteration and is used for the evaluation of the steps.
     * @param parent The environment surrounding the do expression.
     * @param vars The list of all loop variables.
     * @param bindings The list of steps to process.
     * Format is like {@code ((<variable1> <step1>) ...)}.
     * @param temporaryBound A list of (symbol, value) pairs holding
     * the evaluation results.
     * @param c A continuation that receives the context.  Its environment is
     * the frame for the next iteration.
     * @return A thunk.
     */
    private static Thunk _bindDo(
            EvalCtx ctx,
            Environment parent,
            Cons vars,
            Cons bindings,
            Cons temporaryBound,
            Cont<EvalCtx> c )
    {
        var current = ctx.getEnvironment();

        return () -> {
            if ( bindings == Cons.NIL )
                return _bindDoFinish(
                        ctx,
                        parent,
                        vars,
                        current,
                        temporaryBound,
                        c );

            Cons step =
                    Scut.as( Cons.class, bindings.getCar() );
            Symbol variable =
                    Scut.as( Symbol.class, step.listRef(0) );
            FirstClassObject init =
                    step.listRef(1);

            Cont<EvalCtx> evalResult = result -> {
                return _bindDo(
                        ctx.setEnvironment( current ),
                        parent,
                        vars,
                        (Cons)bindings.getCdr(),
                        new Cons(
                                new Cons( variable, result.getValue() ),
                                temporaryBound ),
                        c );
            };

            return _eval(
                    ctx,
                    init,
                    evalResult );
        };
    }

    /**
     * Performs variable binding for the {@code let} and {@code do} syntax.
     * <p>
     * The {@code <init>} expressions are evaluated first.  The resulting
     * values are collected in an immutable list that is passed along the
     * continuations.  Only after the last {@code <init>} has been evaluated
     * a <em>new</em> environment frame is created and receives the bindings.
     * This ensures that a continuation captured inside an {@code <init>}
     * expression creates a new frame each time it is re-entered, and does not
     * modify the frame created by a previous entry.
     *
     * @param ctx The evaluation context.
     * @param parent The environment used to evaluate the {@code <init>}
     * expressions.  Also the parent of the new frame.
     * @param name The name of the new frame.
     * @param bindings The list of bindings to process.
     * Format is like {@code ((<variable1> <init1>) ...)}.
     * @param c A continuation that receives the evaluation context.  Its
     * environment is set to the new frame.
     * @return A thunk.
     * @see #_detach(EvalCtx, Environment)
     */
    private static Thunk _bind(
            EvalCtx ctx,
            Environment parent,
            Symbol name,
            Cons bindings,
            Cont<EvalCtx> c )
    {
        return _bind( ctx, parent, name, bindings, Cons.NIL, c );
    }

    /**
     * @param evaluated The (variable . value) pairs of the already
     * evaluated bindings, in reverse order.
     * @see #_bind(EvalCtx, Environment, Symbol, Cons, Cont)
     */
    private static Thunk _bind(
            EvalCtx ctx,
            Environment parent,
            Symbol name,
            Cons bindings,
            Cons evaluated,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
            {
                // TODO ENV_EXTEND
                var frame = parent.extend( name );

                for ( Cons p = Cons.reverse( evaluated ) ; p != Cons.NIL ; p = (Cons)p.getCdr() )
                {
                    var pair = (Cons)p.getCar();
                    frame.define(
                            (Symbol)pair.getCar(),
                            pair.getCdr() );
                }

                return c.accept( ctx.setEnvironment( frame ) );
            }

            Cons bindingElement = (Cons)bindings.getCar();
            Symbol variable = (Symbol)bindingElement.listRef(0);
            FirstClassObject init = bindingElement.listRef(1);

            Cons next = Scut.as( Cons.class, bindings.getCdr() );

            return _eval(
                    ctx.setEnvironment( parent ),
                    init,
                    result -> _bind(
                            ctx,
                            parent,
                            name,
                            next,
                            new Cons(
                                    new Cons( variable, result.getValue() ),
                                    evaluated ),
                            c ) );
        };
    }

    /**
     * Performs variable binding for the {@code let*} syntax.
     * <p>
     * Each binding creates a new frame whose parent is the frame of the
     * previous binding.  The new frame is created after the {@code <init>}
     * has been evaluated, see {@link #_bind(EvalCtx, Environment, Symbol, Cons, Cont)}.
     *
     * @param ctx The evaluation context.  Its environment is the one used
     * for the first {@code <init>}.
     * @param name The name of the new frames.
     * @param bindings The list of bindings to process.
     * Format is like {@code ((<variable1> <init1>) ...)}.
     * @param c A continuation that receives the evaluation context.  Its
     * environment is set to the last frame.
     * @return A thunk.
     */
    private static Thunk _bindStar(
            EvalCtx ctx,
            Symbol name,
            Cons bindings,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return c.accept( ctx );

            var parent = ctx.getEnvironment();

            Cons bindingElement = (Cons)bindings.getCar();
            Symbol variable = (Symbol)bindingElement.listRef(0);
            FirstClassObject init = bindingElement.listRef(1);

            Cons next = Scut.as( Cons.class, bindings.getCdr() );

            return _eval(
                    ctx,
                    init,
                    result -> {
                        // TODO ENV_EXTEND
                        var frame = parent.extend( name );
                        frame.define( variable, result.getValue() );
                        return _bindStar(
                                ctx.setEnvironment( frame ),
                                name,
                                next,
                                c );
                    } );
        };
    }

    /**
     * Performs variable binding for the {@code letrec} syntax.  In contrast
     * to {@link #_bind(EvalCtx, Environment, Symbol, Cons, Cont)} the
     * environment receiving the bindings exists before the {@code <init>}
     * expressions are evaluated.
     *
     * @param ctx The evaluation context.  Its environment is used to evaluate
     * the {@code <init>} expressions.
     * @param extended The environment receiving the bound values.
     * @param bindings The list of bindings to process.
     * Format is like {@code ((<variable1> <init1>) ...)}.
     * @param c A continuation that receives the evaluation context.  Its
     * environment is set to the extended environment.
     * @return A thunk.
     * @see #_detach(EvalCtx, Environment)
     */
    private static Thunk _bindRec(
            EvalCtx ctx,
            Environment extended,
            Cons bindings,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return c.accept( ctx.setEnvironment( extended ) );

            Cons bindingElement = (Cons)bindings.getCar();
            Symbol variable = (Symbol)bindingElement.listRef(0);
            FirstClassObject init = bindingElement.listRef(1);

            Cons next = Scut.as( Cons.class, bindings.getCdr() );

            return _eval(
                    ctx,
                    init,
                    result -> {
                        extended.define( variable, result.getValue() );
                        return _bindRec( ctx, extended, next, c );
                    } );
        };
    }

    /**
     * Splits the passed context after a binding phase.  The returned context
     * is used to evaluate in the extended environment, the passed context
     * is reset to the original environment.  This ensures that the context
     * seen by the caller never exposes the extended environment, also in
     * case of an error.
     *
     * @param bound The context returned by the binding phase.
     * @param original The environment to be restored in the passed context.
     * @return A new context for the extended environment.
     * @see #_rejoin(EvalCtx, Cont)
     */
    private static EvalCtx _detach( EvalCtx bound, Environment original )
    {
        var inner = new EvalCtx( bound.getEnvironment() );
        bound.setEnvironment( original );
        return inner;
    }

    /**
     * Creates a continuation that passes the result of an evaluation in
     * a detached context to the caller's context.
     *
     * @param ctx The caller's context.
     * @param c The continuation receiving the caller's context.
     * @return The continuation.
     * @see #_detach(EvalCtx, Environment)
     */
    private static Cont<EvalCtx> _rejoin( EvalCtx ctx, Cont<EvalCtx> c )
    {
        // Not wrapping an already existing Return keeps a call in tail
        // position of the body a proper tail call.
        return Return.of( ctx, c );
    }

    /**
     * Performs variable binding for the {@code let-values} syntax.
     * <pre>
     * (
     *   ((a b) (init1))
     *   ((c d) (init2))
     * )
     * </pre>
     *
     * @param ctx The evaluation context.
     * @param parent The environment used to evaluate the {@code <init>}
     * expressions.  Also the parent of the new frame.
     * @param name The name of the new frame.
     * @param bindings The list of bindings to process.
     * @param c A continuation that receives the evaluation context.  Its
     * environment is set to the new frame.
     * @return A thunk.
     * @see #_bind(EvalCtx, Environment, Symbol, Cons, Cont)
     */
    public static Thunk _bindValues(
            EvalCtx ctx,
            Environment parent,
            Symbol name,
            Cons bindings,
            Cont<EvalCtx> c )
    {
        return _bindValues( ctx, parent, name, bindings, Cons.NIL, c );
    }

    /**
     * @param evaluated The ((symbols) . (values)) pairs of the already
     * evaluated bindings, in reverse order.
     * @see #_bindValues(EvalCtx, Environment, Symbol, Cons, Cont)
     */
    private static Thunk _bindValues(
            EvalCtx ctx,
            Environment parent,
            Symbol name,
            Cons bindings,
            Cons evaluated,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
            {
                // TODO ENV_EXTEND
                var frame = parent.extend( name );

                for ( Cons p = Cons.reverse( evaluated ) ; p != Cons.NIL ; p = (Cons)p.getCdr() )
                {
                    var pair = (Cons)p.getCar();
                    _defineInto(
                            frame,
                            (Cons)pair.getCar(),
                            (Cons)pair.getCdr() );
                }

                return c.accept( ctx.setEnvironment( frame ) );
            }

            Cons currentBinding =
                    Scut.as( Cons.class, bindings.getCar());
            Cons remainingBindings =
                    Scut.as( Cons.class, bindings.getCdr());
            Cons symbols =
                    Scut.as( Cons.class, currentBinding.listRef(0) );
            FirstClassObject init =
                    currentBinding.listRef(1);

            return Primitives._eval(
                    ctx.setEnvironment( parent ),
                    init,
                    result -> _bindValues(
                            ctx,
                            parent,
                            name,
                            remainingBindings,
                            new Cons(
                                    new Cons(
                                            symbols,
                                            _valueList( symbols, result.getValue() ) ),
                                    evaluated ),
                            c ) );
        };
    }

    /**
     * Performs variable binding for the {@code let*-values} syntax.  Each
     * binding creates a new frame, see
     * {@link #_bindStar(EvalCtx, Symbol, Cons, Cont)}.
     *
     * @param ctx The evaluation context.  Its environment is the one used
     * for the first {@code <init>}.
     * @param name The name of the new frames.
     * @param bindings The list of bindings to process.
     * @param c A continuation that receives the evaluation context.  Its
     * environment is set to the last frame.
     * @return A thunk.
     */
    private static Thunk _bindValuesStar(
            EvalCtx ctx,
            Symbol name,
            Cons bindings,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return c.accept( ctx );

            var parent = ctx.getEnvironment();

            Cons currentBinding =
                    Scut.as( Cons.class, bindings.getCar());
            Cons remainingBindings =
                    Scut.as( Cons.class, bindings.getCdr());
            Cons symbols =
                    Scut.as( Cons.class, currentBinding.listRef(0) );
            FirstClassObject init =
                    currentBinding.listRef(1);

            return Primitives._eval(
                    ctx,
                    init,
                    result -> {
                        var values = _valueList( symbols, result.getValue() );
                        // TODO ENV_EXTEND
                        var frame = parent.extend( name );
                        _defineInto( frame, symbols, values );
                        return _bindValuesStar(
                                ctx.setEnvironment( frame ),
                                name,
                                remainingBindings,
                                c );
                    } );
        };
    }

    /**
     * Defines the symbols in the passed environment.
     *
     * @param frame The environment receiving the definitions.
     * @param symbols The symbols to define.
     * @param values The values.  Must have the same length as {@code symbols}.
     * @throws RuntimeX If the definition failed.
     */
    private static void _defineInto(
            Environment frame,
            Cons symbols,
            Cons values )
                    throws RuntimeX
    {
        while ( symbols != Cons.NIL )
        {
            frame.define(
                    Scut.as( Symbol.class, symbols.getCar() ),
                    values.getCar() );
            symbols = Scut.as( Cons.class, symbols.getCdr() );
            values = Scut.as( Cons.class, values.getCdr() );
        }
    }

    /**
     * Executes a let-values expression.
     *
     * @param ctx The evaluation context.  Its environment is used for
     * the evaluation of the {@code <init>} expressions.
     * @param name The name of the new frame.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param c Receives the context holding the result of the body
     * evaluation.  The environment of the context is the one passed in.
     * @return A thunk.
     */
    public static Thunk _let_values(
            EvalCtx ctx,
            Symbol name,
            Cons bindings,
            Cons body,
            Cont<EvalCtx> c )
    {
        var original = ctx.getEnvironment();

        // Process the body with the new frame.
        Cont<EvalCtx> begin =
                bound -> _begin(
                        _detach( bound, original ),
                        body,
                        _rejoin( ctx, c ) );

        return _bindValues(
                ctx,
                original,
                name,
                bindings,
                begin );
    }

    /**
     * Executes a let*-values expression.
     *
     * @param ctx The evaluation context.  Its environment is used for
     * the evaluation of the first {@code <init>} expression.
     * @param name The name of the new frames.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param c Receives the context holding the result of the body
     * evaluation.  The environment of the context is the one passed in.
     * @return A thunk.
     */
    public static Thunk _let_values_star(
            EvalCtx ctx,
            Symbol name,
            Cons bindings,
            Cons body,
            Cont<EvalCtx> c )
    {
        // The bindings and the body are evaluated in a context of their own.
        var inner = new EvalCtx( ctx.getEnvironment() );

        return _bindValuesStar(
                inner,
                name,
                bindings,
                bound -> _begin(
                        bound,
                        body,
                        _rejoin( ctx, c ) ) );
    }

    /**
     * Executes a let expression.
     *
     * @param ctx The evaluation context.  Its environment is used for
     * the evaluation of the {@code <init>} expressions.
     * @param name The name of the new frame.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param c Receives the context holding the result of the body
     * evaluation.  The environment of the context is the one passed in.
     * @return A thunk.
     */
    public static Thunk _let(
            EvalCtx ctx,
            Symbol name,
            Cons bindings,
            Cons body,
            Cont<EvalCtx> c )
    {
        var original = ctx.getEnvironment();

        Cont<EvalCtx> begin =
                bound -> _begin(
                        _detach( bound, original ),
                        body,
                        _rejoin( ctx, c ) );

        return _bind(
                ctx,
                original,
                name,
                bindings,
                begin );
    }

    /**
     * Executes a let* expression.
     *
     * @param ctx The evaluation context.  Its environment is used for
     * the evaluation of the first {@code <init>} expression.
     * @param name The name of the new frames.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param c Receives the context holding the result of the body
     * evaluation.  The environment of the context is the one passed in.
     * @return A thunk.
     */
    public static Thunk _let_star(
            EvalCtx ctx,
            Symbol name,
            Cons bindings,
            Cons body,
            Cont<EvalCtx> c )
    {
        // The bindings and the body are evaluated in a context of their own.
        var inner = new EvalCtx( ctx.getEnvironment() );

        return _bindStar(
                inner,
                name,
                bindings,
                bound -> _begin(
                        bound,
                        body,
                        _rejoin( ctx, c ) ) );
    }

    /**
     * Executes a letrec expression.
     *
     * @param ctx The evaluation context.  Its environment is extended
     * for the evaluation of the bindings and the body.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param symbols The symbols defined by the bindings.
     * @param c Receives the context holding the result of the body
     * evaluation.  The environment of the context is the one passed in.
     * @return A thunk.
     */
    public static Thunk _letRec(
            EvalCtx ctx,
            Cons bindings,
            Cons body,
            Cons symbols,
            Cont<EvalCtx> c )
    {
        // The bindings and the body are evaluated in a context of their own.
        // TODO ENV_EXTEND
        var inner = new EvalCtx(
                ctx.getEnvironment().extend(
                        Symbol.createObject( "x_letrec" ) ) );

        Cont<EvalCtx> begin =
                env -> _begin(
                        env,
                        body,
                        _rejoin( ctx, c ) );

        Cont<EvalCtx> bind =
                env -> _bindRec(
                        env,
                        env.getEnvironment(),
                        bindings,
                        begin );

        return _defineSymbols(
                inner,
                symbols,
                Cons.NIL,
                bind );
    }

    /**
     * Evaluate an object.
     *
     * @param ctx The evaluation context.
     * @param o The object to evaluate.
     * @param c The continuation receiving the result.
     * @return The thunk.
     */
    public static Thunk _eval(
            EvalCtx ctx,
            FirstClassObject o,
            Cont<EvalCtx> c )
    {
        return () -> FirstClassObject.ctEvalS( ctx.setValue(o), c );
    }

    /**
     * Shortcut or.
     *
     * @param ctx The evaluation context.
     * @param expressions The list of tests.
     * @param c The continuation receiving the context holding the value of
     * the first true test, or {@code #f}.
     * @return A thunk.
     */
    public static Thunk _or(
            EvalCtx ctx,
            Cons expressions,
            Cont<EvalCtx> c )
    {
        if ( expressions == Cons.NIL )
            return () -> c.accept( ctx.setValue( Bool.F ) );

        var rest = (Cons)expressions.getCdr();

        // The last test is in tail position.
        if ( rest == Cons.NIL )
            return Primitives._eval(
                    ctx,
                    expressions.getCar(),
                    c );

        return Primitives._eval(
                ctx,
                expressions.getCar(),
                result -> Bool.isTrue( result.getValue() ) ?
                        c.accept( result ) :
                        _or( ctx, rest, c ) );
    }

    /**
     * Resolves the passed symbol in the environment of the passed evaluation
     * context and passes the result to its continuation.
     *
     * @param ctx The evaluation context.
     * @param symbol The symbol to resolve.
     * @param c Receives the context holding the result of the resolution.
     * @return A thunk.
     */
    public static Thunk _resolve(
            EvalCtx ctx,
            Symbol symbol,
            Cont<EvalCtx> c )
    {
        return () -> c.accept(
                ctx.setValue( ctx.getEnvironment().get( symbol ) ) );
    }

    private static Thunk _evalCons(
            EvalCtx ctx,
            Cons result,
            Cons current,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( Cons.NIL == current )
                return c.accept( ctx.setValue( Cons.reverse( result ) ) );

            Cons next =
                    Scut.as( Cons.class, current.getCdr() );

            Cont<EvalCtx> set = evaluated -> _evalCons(
                    ctx,
                    new Cons( evaluated.getValue(), result ),
                    next,
                    c );

            return _eval(
                    ctx,
                    current.getCar(),
                    set );
        };
    }

    /**
     * Evaluates the elements in the passed list and returns a list with the
     * evaluation results to the passed continuation.
     *
     * @param ctx The evaluation context.
     * @param l The list to be evaluated.
     * @param c The continuation receiving the context holding a newly
     * allocated list with the evaluated elements.
     * @return A thunk.
     */
    public static Thunk _evalCons( EvalCtx ctx, Cons l, Cont<EvalCtx> c )
    {
        return _evalCons(
                ctx,
                Cons.NIL,
                l,
                c );
    }

    /**
     * The iteration step of a do syntax.
     *
     * @param ctx The evaluation context.  Its environment is the frame of the
     * current iteration.
     * @param parent The environment surrounding the do expression.
     * @param vars The list of all loop variables.
     * @param test The test and result expressions.
     * @param steps The variable steps.
     * @param commands The commands executed in each iteration.
     * @param c Receives the context holding the result of the do expression.
     * @return A thunk.
     */
    private static Thunk _iteration(
            EvalCtx ctx,
            Environment parent,
            Cons vars,
            Cons test,
            Cons steps,
            Cons commands,
            Cont<EvalCtx> c
            )
    {
        var current = ctx.getEnvironment();
        var results = (Cons)test.getCdr();

        // Without result expressions the value of the test is the result.
        Cont<EvalCtx> finish =
                trueResult -> results == Cons.NIL ?
                        c.accept( trueResult ) :
                        _begin( ctx.setEnvironment( current ), results, c );

        // The environment of the context is the frame of the next iteration.
        Cont<EvalCtx> restart =
                unused -> _iteration(
                        ctx,
                        parent,
                        vars,
                        test,
                        steps,
                        commands,
                        c );

        Cont<EvalCtx> loopInit =
                unused -> _bindDo(
                        ctx.setEnvironment( current ),
                        parent,
                        vars,
                        steps,
                        Cons.NIL,
                        restart );

        // Process the command list.
        Cont<EvalCtx> loopPerform =
                falseResult -> _begin(
                        ctx.setEnvironment( current ),
                        commands,
                        loopInit );
        return _if(
                ctx,
                test.getCar(),
                finish,
                loopPerform );
    }

    /**
     * The do syntax.
     *
     * @param ctx The evaluation context.  Its environment is extended for
     * the duration of the loop.
     * @param inits The variable initializations.
     * @param steps The variable steps.
     * @param test The test and result expressions.
     * @param commands The commands executed in each iteration.
     * @param c Receives the context holding the result of the do expression.
     * The environment of the context is the one passed in, also if the
     * evaluation fails.
     * @return A thunk.
     */
    public static Thunk _do(
            EvalCtx ctx,
            Cons inits,
            Cons steps,
            Cons test,
            Cons commands,
            Cont<EvalCtx> c )
    {
        var original = ctx.getEnvironment();

        // The list of all loop variables.
        Cons vars = Cons.NIL;
        for ( Cons p = inits ; p != Cons.NIL ; p = (Cons)p.getCdr() )
            vars = new Cons( ((Cons)p.getCar()).getCar(), vars );
        final var allVars = vars;

        Cont<EvalCtx> iteration =
                bound -> _iteration(
                        _detach( bound, original ),
                        original,
                        allVars,
                        test,
                        steps,
                        commands,
                        _rejoin( ctx, c ) );

        return _bind(
                ctx,
                original,
                Symbol.createObject( "x_do" ),
                inits,
                iteration );
    }

    private static Thunk _map(
            EvalCtx ctx,
            Procedure procedure,
            Cons results,
            Cons remaining,
            Cont<EvalCtx> result )
    {
        return () -> {
            if ( Cons.NIL == remaining )
                return result.accept( ctx.setValue( Cons.reverse( results ) ) );

            Cons next = Scut.as( Cons.class, remaining.getCdr() );

            Cont<EvalCtx> step = r -> {
                return _map(
                        ctx,
                        procedure,
                        new Cons( r.getValue(), results ),
                        next,
                        result );
            };

            return procedure.apply(
                    ctx,
                    new Cons( remaining.getCar() ),
                    step );
            };
    }

    /**
     * Maps a single-argument-procedure to each element in the passed list and
     * returns the results for each call in its result list.
     *
     * @param ctx The evaluation context used for evaluation.
     * @param procedure A symbol that must evaluate to a procedure.
     * @param list A list of argument lists for procedure.
     * @param c Receives the context holding the list of the results.
     * @return A thunk.
     */
    public static Thunk _map(
            EvalCtx ctx,
            Symbol procedure,
            Cons list,
            Cont<EvalCtx> c )
    {
        return _eval(
                ctx,
                procedure,
                evaluated -> _cast(
                        Procedure.class,
                        evaluated.getValue(),
                        proc -> _map(
                                ctx,
                                proc,
                                Cons.NIL,
                                list,
                                c ) ) );
    }

    /**
     * Resets the environment to its parent environment.  Used when leaving a
     * scope.
     *
     * @param c The continuation to call with the context holding the parent
     * environment.
     * @return A continuation that pops the environment of the context it
     * receives and then forwards the context to the passed continuation.
     */
    public static Cont<EvalCtx> popEnvironment( Cont<EvalCtx> ctx )
    {
        return toPop -> ctx.accept(
                toPop.setEnvironment(
                        toPop.getEnvironment().getParent() ) );
    }
    public static Cont<EvalCtx> resetEnvironment( Environment e, Cont<EvalCtx> ctx )
    {
        return toPop -> ctx.accept(
                toPop.setEnvironment(
                        e ) );
    }
}
