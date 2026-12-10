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
     * @param e The environment used for evaluating the test.
     * @param test The test.  If the test evaluates to true, then the result
     * of the evaluation is passed to the true branch.  Otherwise
     * the false branch receives false.
     * @param trueBranch Taken if test evaluates to true.
     * @param falseBranch Taken if test evaluates to false.
     * @return A thunk.
     */
    @Deprecated
    public static Thunk _if(
            Environment e,
            FirstClassObject test,
            Cont<FirstClassObject> trueBranch,
            Cont<FirstClassObject> falseBranch )
    {
        return () -> {
            Cont<FirstClassObject> branch = testResult ->
            {
                return Bool.isTrue( testResult ) ?
                        trueBranch.accept( testResult ) :
                        falseBranch.accept( testResult );
            };

            return FirstClassObject.evaluate( test, e, branch );
        };
    }
    public static Thunk _if2(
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
     * @param e The environment for evaluation.
     * @param expressions The list of tests.
     * @param previousResult The value of the previous test.
     * @param c The continuation.
     * @return A thunk.
     */
    @Deprecated
    private static Thunk _and(
            Environment e,
            Cons expressions,
            FirstClassObject previousResult,
            Cont<FirstClassObject> c )
    {
        if ( expressions == Cons.NIL )
            return () -> c.accept( previousResult );
        if ( ! Bool.isTrue( previousResult ) )
            return () -> c.accept( previousResult );

        Cont<FirstClassObject> next =
                fco -> _and(
                        e,
                        (Cons)expressions.getCdr(),
                        fco,
                        c);

        return Primitives._eval(
                e,
                expressions.getCar(),
                next );
    }

    /**
     * Shortcut and.
     *
     * @param e The environment for evaluation.
     * @param expressions The list of tests.
     * @param c The continuation.
     * @return A thunk.
     */
    @Deprecated
    public static Thunk _and(
            Environment e,
            Cons expressions,
            Cont<FirstClassObject> c )
    {
        return _and(
                e,
                expressions,
                Bool.T,
                c );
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
    public static Thunk _and2(
            EvalCtx ctx,
            Cons expressions,
            Cont<EvalCtx> c )
    {
        if ( expressions == Cons.NIL )
            return () -> c.accept( ctx.setValue( Bool.T ) );

        var rest = (Cons)expressions.getCdr();

        // The value of the last test is the result.
        if ( rest == Cons.NIL )
            return Primitives._eval2(
                    ctx,
                    expressions.getCar(),
                    c );

        return Primitives._eval2(
                ctx,
                expressions.getCar(),
                result -> Bool.isTrue( result.getValue() ) ?
                        _and2( ctx, rest, c ) :
                        c.accept( result ) );
    }

    /**
     * Assign an existing value.
     *
     * @param e The environment for evaluation.
     * @param symbol The symbol to set.
     * @param value The value to assign.  This is not evaluated, but assigned as-is.
     * @param c A continuation receiving the assigned value.
     * @return A thunk.
     * @see #_define(Environment, Symbol, FirstClassObject, Cont)
     */
    @Deprecated
    public static Thunk _assign(
            Environment e,
            Symbol symbol,
            FirstClassObject value,
            Cont<FirstClassObject> c )
    {
        return () -> {
            e.assign( symbol, value );
            return c.accept( value );
        };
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
    public static Thunk _assign2(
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
     * @param e The environment receiving the definition.
     * @param symbol The symbol to set.
     * @param value The value.
     * @param c A continuation receiving the value.
     * @return A thunk.
     */
    @Deprecated
    public static Thunk _define(
            Environment e,
            Symbol symbol,
            FirstClassObject value,
            Cont<FirstClassObject> c )
    {
        return () -> {
            e.define( symbol, value );
            return c.accept( value );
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
    public static Thunk _define2(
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
     * Binds a list of symbols in the passed environment to a value.
     *
     * @param e The environment receiving the bindings.
     * @param symbols The symbols to bind.
     * @param value The value to bind.
     * @param c The resulting environment.
     * @return A thunk.
     */
    @Deprecated
    static Thunk _defineSymbols(
            Environment e,
            Cons symbols,
            FirstClassObject value,
            Cont<Environment> c )
    {
        return () -> {
            var circular = new Cons( value, Cons.NIL );
            circular.setCdr( circular );

            return _defineList(
                    e,
                    symbols,
                    circular,
                    c );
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
    static Thunk _defineSymbols2(
            EvalCtx ctx,
            Cons symbols,
            FirstClassObject value,
            Cont<EvalCtx> c )
    {
        return () -> {
            var circular = new Cons( value, Cons.NIL );
            circular.setCdr( circular );

            return _defineList2(
                    ctx,
                    symbols,
                    circular,
                    c );
        };
    }

    /**
     * Defines a list of symbols in the passed environment and returns the
     * passed environment e.
     *
     * @param e The environment receiving the definitions.
     * @param symbols The symbols to define.
     * @param values The values to define.  If the list of values is shorter
     * than the list of symbols, then the symbols to the end of the list are
     * defined to {@code Cons.NIL}.
     * @param c returns the passed environment.
     *
     * @return A thunk.
     */
    @Deprecated
    static Thunk _defineList(
            Environment e,
            Cons symbols,
            Cons values,
            Cont<Environment> c )
    {
        return () -> {
            if ( symbols == Cons.NIL )
                return c.accept( e );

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
                    e,
                    firstSymbol,
                    firstValue,
                    ignored -> _defineList(
                            e,
                            restSymbols,
                            restValues,
                            c ) );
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
    static Thunk _defineList2(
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

            return _define2(
                    ctx,
                    firstSymbol,
                    firstValue,
                    ignored -> _defineList2(
                            ctx,
                            restSymbols,
                            restValues,
                            c ) );
        };
    }

    /**
     * Define the values for a multi-value operation.
     *
     * @param target The environment to extend with the definitions.
     * @param symbols The symbols to be bound.
     * @param evalResult The evaluated values.  If this is a single fco, it is
     * placed in a single element list.  If this is already a list it is not changed.
     * The list length must correspond to the length of {@code symbols}.
     * @param c Returns Cons.NIL.
     * @return A thunk.
     */
    @Deprecated
    static public Thunk _defineValues(
            Environment target,
            Cons symbols,
            FirstClassObject evalResult,
            Cont<FirstClassObject> c)
    {
        return () -> {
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

            return Primitives._defineList(
                    target,
                    symbols,
                    v_,
                    // Constant result of the define-values procedure.
                    ignored -> c.accept( Cons.NIL ) );
        };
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
    static public Thunk _defineValues2(
            EvalCtx ctx,
            Cons symbols,
            FirstClassObject evalResult,
            Cont<EvalCtx> c)
    {
        return () -> {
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

            return Primitives._defineList2(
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
     * @param e The environment for evaluation.
     * @param body A list of expressions.
     * @param previousResult The evaluation context of the previous expression.
     * @param c The continuation receiving the result.
     * @return A thunk.
     */
    @Deprecated
    private static Thunk _begin(
            Environment e,
            Cons body,
            FirstClassObject previousResult,
            Cont<FirstClassObject> c )
                    throws RuntimeX
    {
        if ( body == Cons.NIL )
            return c.accept( previousResult );

        Cont<FirstClassObject> next =
                (fco) -> _begin( e, (Cons)body.getCdr(), fco, c);

        return Primitives._eval( e, body.getCar(), next );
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
    public static Thunk _begin2(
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
            return Primitives._eval2( ctx, body.getCar(), c );

        return Primitives._eval2(
                ctx,
                body.getCar(),
                ignored -> _begin2( ctx, rest, c ) );
    }
    @Deprecated
    public static Thunk _begin(
            Environment e,
            Cons body,
            Cont<FirstClassObject> c )
                    throws RuntimeX
    {
        return _begin(
                e,
                body,
                Cons.NIL,
                c );
    }

    /**
     * Last phase of do iteration binding.
     *
     * @param e The environment receiving the bindings.
     * @param toBind The bindings to perform.
     * @param c The continuation receiving finally the environment
     * that contains the rebound bindings.
     * @return A thunk.
     */
    @Deprecated
    private static Thunk _bindDoFinish(
            Environment e,
            Cons toBind,
            Cont<Environment> c )
    {
        return () -> {
            if ( Cons.NIL == toBind )
                return c.accept( e );

            Cons current =
                    Scut.as( Cons.class, toBind.getCar() );
            Symbol variable =
                    Scut.as( Symbol.class, current.getCar() );
            FirstClassObject value =
                    current.getCdr();

            e.assign(
                    variable,
                    value );

            return _bindDoFinish(
                    e,
                    Scut.as( Cons.class, toBind.getCdr() ),
                    c );
        };
    }

    /**
     * Last phase of do iteration binding.
     *
     * @param ctx The evaluation context.  Its environment receives the
     * bindings.
     * @param toBind The bindings to perform.
     * @param c The continuation receiving the context.
     * @return A thunk.
     */
    private static Thunk _bindDoFinish2(
            EvalCtx ctx,
            Cons toBind,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( Cons.NIL == toBind )
                return c.accept( ctx );

            Cons current =
                    Scut.as( Cons.class, toBind.getCar() );
            Symbol variable =
                    Scut.as( Symbol.class, current.getCar() );
            FirstClassObject value =
                    current.getCdr();
            Cons remaining =
                    Scut.as( Cons.class, toBind.getCdr() );

            return _assign2(
                    ctx,
                    variable,
                    value,
                    ignored -> _bindDoFinish2( ctx, remaining, c ) );
        };
    }

    /**
     * Performs the iteration step bindings of a do expression.
     *
     * @param e The environment finally receiving the results.
     * @param bindings The list of bindings to process.
     * Format is like {@code ((<variable1> <init1>) ...)}.
     * @param temporaryBound A list of (symbol, value) pairs holding
     * the evaluation results.
     * @param c A continuation that receives the extended environment.
     * @return A thunk.
     */
    @Deprecated
    private static Thunk _bindDo(
            Environment e,
            Cons bindings,
            Cons temporaryBound,
            Cont<Environment> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return _bindDoFinish( e, temporaryBound, c );

            Cons current =
                    Scut.as( Cons.class, bindings.getCar() );
            Symbol variable =
                    Scut.as( Symbol.class, current.listRef(0) );
            FirstClassObject init =
                    current.listRef(1);

            Cont<FirstClassObject> evalResult = fco -> {
                return _bindDo(
                        e,
                        (Cons)bindings.getCdr(),
                        new Cons( new Cons( variable, fco ), temporaryBound ),
                        c );
            };

            return _eval(
                    e,
                    init,
                    evalResult );
        };
    }

    /**
     * Performs the iteration step bindings of a do expression.
     *
     * @param ctx The evaluation context.  Its environment is used for the
     * evaluation and finally receives the results.
     * @param bindings The list of bindings to process.
     * Format is like {@code ((<variable1> <init1>) ...)}.
     * @param temporaryBound A list of (symbol, value) pairs holding
     * the evaluation results.
     * @param c A continuation that receives the context.
     * @return A thunk.
     */
    private static Thunk _bindDo2(
            EvalCtx ctx,
            Cons bindings,
            Cons temporaryBound,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return _bindDoFinish2( ctx, temporaryBound, c );

            Cons current =
                    Scut.as( Cons.class, bindings.getCar() );
            Symbol variable =
                    Scut.as( Symbol.class, current.listRef(0) );
            FirstClassObject init =
                    current.listRef(1);

            Cont<EvalCtx> evalResult = result -> {
                return _bindDo2(
                        ctx,
                        (Cons)bindings.getCdr(),
                        new Cons(
                                new Cons( variable, result.getValue() ),
                                temporaryBound ),
                        c );
            };

            return _eval2(
                    ctx,
                    init,
                    evalResult );
        };
    }

    /**
     * Performs variable binding for the {@code let...} syntax.
     *
     * @param eval The environment used to evaluate the {@code <init>} expressions.
     * @param extended The environment receiving the bound values.
     * @param bindings The list of bindings to process.
     * Format is like {@code ((<variable1> <init1>) ...)}.
     * @param c A continuation that receives the extended environment.
     * @return A thunk.
     */
    @Deprecated
    private static Thunk _bind(
            Environment eval,
            Environment extended,
            Cons bindings,
            Cont<Environment> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return c.accept( extended );

            Cons bindingElement = (Cons)bindings.getCar();
            Symbol variable = (Symbol)bindingElement.listRef(0);
            FirstClassObject init = bindingElement.listRef(1);

            Cons next = Scut.as( Cons.class, bindings.getCdr() );

            return _eval(
                    eval,
                    init,
                    result -> _define(
                            extended,
                            variable,
                            result,
                            value -> _bind(
                                    eval,
                                    extended,
                                    next,
                                    c ) ) );
        };
    }

    /**
     * Performs variable binding for the {@code do}, {@code let} and
     * {@code letrec} syntax.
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
    private static Thunk _bind2(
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

            return _eval2(
                    ctx,
                    init,
                    result -> {
                        extended.define( variable, result.getValue() );
                        return _bind2( ctx, extended, next, c );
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
        return result -> c.accept( ctx.setValue( result.getValue() ) );
    }

    /**
     * (
     *   ((a b) (init1))
     *   ((c d) (init2))
     * )
     */
    @Deprecated
    public static Thunk _bindValues(
            Environment e,
            Environment extended,
            Cons bindings,
            Cont<Environment> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return c.accept( extended );

            Cons currentBinding =
                    Scut.as( Cons.class, bindings.getCar());
            Cons remainingBindings =
                    Scut.as( Cons.class, bindings.getCdr());
            Cons values =
                    Scut.as( Cons.class, currentBinding.listRef(0) );
            FirstClassObject init =
                    currentBinding.listRef(1);

            return Primitives._eval(
                    e,
                    init,
                    result -> _defineValues(
                            extended,
                            values,
                            result,
                            ignored -> _bindValues(
                                    e,
                                    extended,
                                    remainingBindings,
                                    c ) ) );
        };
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
     * @param ctx The evaluation context.  Its environment is used to evaluate
     * the {@code <init>} expressions.
     * @param extended The environment receiving the bound values.
     * @param bindings The list of bindings to process.
     * @param c A continuation that receives the evaluation context.  Its
     * environment is set to the extended environment.
     * @return A thunk.
     */
    public static Thunk _bindValues2(
            EvalCtx ctx,
            Environment extended,
            Cons bindings,
            Cont<EvalCtx> c )
    {
        return () -> {
            if ( bindings == Cons.NIL )
                return c.accept( ctx.setEnvironment( extended ) );

            Cons currentBinding =
                    Scut.as( Cons.class, bindings.getCar());
            Cons remainingBindings =
                    Scut.as( Cons.class, bindings.getCdr());
            Cons values =
                    Scut.as( Cons.class, currentBinding.listRef(0) );
            FirstClassObject init =
                    currentBinding.listRef(1);

            return Primitives._eval2(
                    ctx,
                    init,
                    result -> _defineValues2(
                            new EvalCtx( extended ),
                            values,
                            result.getValue(),
                            ignored -> _bindValues2(
                                    ctx,
                                    extended,
                                    remainingBindings,
                                    c ) ) );
        };
    }

    @Deprecated
    public static Thunk _let_values(
            Environment current,
            Environment extended,
            Cons bindings,
            Cons body,
            Cont<FirstClassObject> c )
    {
        // Process the body with the extended environment.
        Cont<Environment> begin =
                ext -> _begin(
                        ext,
                        body,
                        c );

        return () -> _bindValues(
                current,
                extended,
                bindings,
                begin );
    }

    /**
     * Executes a let-values expression.
     *
     * @param ctx The evaluation context.  Its environment is used for
     * the evaluation of the {@code <init>} expressions.
     * @param extended The environment receiving the new bindings.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param c Receives the context holding the result of the body
     * evaluation.  The environment of the context is the one passed in.
     * @return A thunk.
     */
    public static Thunk _let_values2(
            EvalCtx ctx,
            Environment extended,
            Cons bindings,
            Cons body,
            Cont<EvalCtx> c )
    {
        var original = ctx.getEnvironment();

        // Process the body with the extended environment.
        Cont<EvalCtx> begin =
                bound -> _begin2(
                        _detach( bound, original ),
                        body,
                        _rejoin( ctx, c ) );

        return () -> _bindValues2(
                ctx,
                extended,
                bindings,
                begin );
    }

    /**
     * Executes a let expression.
     *
     * @param e The environment used for evaluation of the expressions.
     * @param extended The environment receiving the new bindings.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param c Returns the result of body evaluation.
     * @return A think.
     */
    @Deprecated
    public static Thunk _let(
            Environment e,
            Environment extended,
            Cons bindings,
            Cons body,
            Cont<FirstClassObject> c )
    {
        Cont<Environment> begin =
                ext -> {
                    REGS.CENV( ext );
                    return _begin(
                        ext,
                        body,
                        c );
                };

        return _bind(
                e,
                extended,
                bindings,
                begin );
    }

    /**
     * Executes a let expression.
     *
     * @param ctx The evaluation context.  Its environment is used for
     * the evaluation of the {@code <init>} expressions.
     * @param extended The environment receiving the new bindings.
     * @param bindings The bindings.
     * @param body The body executed after the binding phase.
     * @param c Receives the context holding the result of the body
     * evaluation.  The environment of the context is the one passed in.
     * @return A thunk.
     */
    public static Thunk _let2(
            EvalCtx ctx,
            Environment extended,
            Cons bindings,
            Cons body,
            Cont<EvalCtx> c )
    {
        var original = ctx.getEnvironment();

        // TODO: This requires an intermediate step im the future
        // that keeps the evaluation results
        // and *then* creates and updates a new environment.
        Cont<EvalCtx> begin =
                bound -> _begin2(
                        _detach( bound, original ),
                        body,
                        _rejoin( ctx, c ) );

        return _bind2(
                ctx,
                extended,
                bindings,
                begin );
    }

    /**
     *
     * @param e
     * @param bindings
     * @param body
     * @param symbols
     * @param c
     * @return
     */
    @Deprecated
    public static Thunk _letRec(
            Environment e,
            Cons bindings,
            Cons body,
            Cons symbols,
            Cont<FirstClassObject> c )
    {
        Cont<Environment> begin =
                env -> _begin(
                        env,
                        body,
                        c );

        Cont<Environment> bind =
                env -> _bind(
                        env,
                        env,
                        bindings,
                        begin );

        return _defineSymbols(
                e.extend( Symbol.createObject( "x_letrec" ) ),
                symbols,
                Cons.NIL,
                bind );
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
    public static Thunk _letRec2(
            EvalCtx ctx,
            Cons bindings,
            Cons body,
            Cons symbols,
            Cont<EvalCtx> c )
    {
        // The bindings and the body are evaluated in a context of their own.
        var inner = new EvalCtx(
                ctx.getEnvironment().extend(
                        Symbol.createObject( "x_letrec" ) ) );

        Cont<EvalCtx> begin =
                env -> _begin2(
                        env,
                        body,
                        _rejoin( ctx, c ) );

        Cont<EvalCtx> bind =
                env -> _bind2(
                        env,
                        env.getEnvironment(),
                        bindings,
                        begin );

        return _defineSymbols2(
                inner,
                symbols,
                Cons.NIL,
                bind );
    }

    /**
     * Evaluate an object.
     *
     * @param e The environment for evaluation.
     * @param o The object to evaluate.
     * @param c The continuation receiving the result.
     * @return The thunk.
     */
    @Deprecated
    public static Thunk _eval(
            Environment e,
            FirstClassObject o,
            Cont<FirstClassObject> c )
    {
        return () -> FirstClassObject.evaluate( o, e, c );
    }
    /**
     * Evaluate an object.
     *
     * @param e The environment for evaluation.
     * @param o The object to evaluate.
     * @param c The continuation receiving the result.
     * @return The thunk.
     */
    public static Thunk _eval2(
            EvalCtx ctx,
            FirstClassObject o,
            Cont<EvalCtx> c )
    {
        return () -> FirstClassObject.ctEvalS( ctx.setValue(o), c );
    }

    /**
     * Shortcut or.
     *
     * @param e The environment for evaluation.
     * @param expressions The list of tests.
     * @param c The continuation.
     * @return A thunk.
     */
    @Deprecated
    public static Thunk _or(
            Environment e,
            Cons expressions,
            Cont<FirstClassObject> c )
    {
        if ( expressions == Cons.NIL )
            return () -> c.accept( Bool.F );

        return Primitives._eval(
                e,
                expressions.getCar(),
                fco -> Bool.isTrue( fco ) ?
                        c.accept( fco ) :
                        _or( e, (Cons)expressions.getCdr(), c ) );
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
    public static Thunk _or2(
            EvalCtx ctx,
            Cons expressions,
            Cont<EvalCtx> c )
    {
        if ( expressions == Cons.NIL )
            return () -> c.accept( ctx.setValue( Bool.F ) );

        return Primitives._eval2(
                ctx,
                expressions.getCar(),
                result -> Bool.isTrue( result.getValue() ) ?
                        c.accept( result ) :
                        _or2( ctx, (Cons)expressions.getCdr(), c ) );
    }

    @Deprecated
    public static Thunk _quote(
            FirstClassObject quote,
            Cont<FirstClassObject> c)
                    throws RuntimeX
    {
        return c.accept( quote );
    }

    /**
     * Quote for evaluation contexts.  The quoted value is already contained
     * in the context, so the context is passed on unchanged.
     *
     * @param ctx The evaluation context holding the quoted value.
     * @param c Receives the unchanged context.
     * @return A thunk.
     * @throws RuntimeX Never.
     */
    public static Thunk _quote2(
            EvalCtx ctx,
            Cont<EvalCtx> c)
                    throws RuntimeX
    {
        return c.accept( ctx );
    }

    /**
     * Resolves the passed symbol in the passed environment and passes
     * the result to it continuation.
     *
     * @param e The environment to use.
     * @param symbol The symbol to resolve.
     * @param c Receives the result of the resolution.
     * @return A thunk.
     */
    @Deprecated
    public static Thunk _resolve(
            Environment e,
            Symbol symbol,
            Cont<FirstClassObject> c )
    {
        return () -> c.accept( e.get( symbol ) );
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
    public static Thunk _resolve2(
            EvalCtx ctx,
            Symbol symbol,
            Cont<EvalCtx> c )
    {
        return () -> c.accept(
                ctx.setValue( ctx.getEnvironment().get( symbol ) ) );
    }

    @Deprecated
    private static Thunk _evalCons(
            Environment e,
            Cons result,
            Cons current,
            Cont<Cons> c )
    {
        return () -> {
            if ( Cons.NIL == current )
                return c.accept( Cons.reverse( result ) );

            Cons next =
                    Scut.as( Cons.class, current.getCdr() );

            Cont<FirstClassObject> set = fco -> _evalCons(
                    e,
                    new Cons( fco, result ),
                    next,
                    c );

            return FirstClassObject.evaluate(
                    current.getCar(),
                    e,
                    set );
        };
    }
    private static Thunk _evalCons2(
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

            Cont<EvalCtx> set = evaluated -> _evalCons2(
                    ctx,
                    new Cons( evaluated.getValue(), result ),
                    next,
                    c );

            return _eval2(
                    ctx,
                    current.getCar(),
                    set );
        };
    }

    /**
     * Evaluates the elements in the passed list and returns a list with the
     * evaluation results to the passed continuation.
     *
     * @param e The environment used for evaluation.
     * @param l The list to be evaluated.
     * @param c The continuation receiving a newly allocated list holding
     * the evaluated elements.
     * @return A thunk.
     */
    @Deprecated
    public static Thunk _evalCons( Environment e, Cons l, Cont<Cons> c )
    {
        return _evalCons(
                e,
                Cons.NIL,
                l,
                c );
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
    public static Thunk _evalCons2( EvalCtx ctx, Cons l, Cont<EvalCtx> c )
    {
        return _evalCons2(
                ctx,
                Cons.NIL,
                l,
                c );
    }

    /**
     * The iteration step of a do syntax.
     *
     * @param e The environment used for evaluation.
     * @param test
     * @param steps
     * @param commands
     * @param c
     * @return A thunk.
     */
    @Deprecated
    private static Thunk _iteration(
            Environment e,
            Cons test,
            Cons steps,
            Cons commands,
            Cont<FirstClassObject> c
            )
    {
        Cont<FirstClassObject> finish =
                trueValue -> _begin(
                        e,
                        (Cons)test.getCdr(),
                        trueValue,
                        c );

        Cont<Environment> restart =
                unused -> _iteration(
                        e,
                        test,
                        steps,
                        commands,
                        c );

        Cont<FirstClassObject> loopInit =
                unused -> _bindDo(
                        e,
                        steps,
                        Cons.NIL,
                        restart );

        // Process the command list.
        Cont<FirstClassObject> loopPerform =
                falseValue -> _begin(
                        e,
                        commands,
                        Cons.NIL,
                        loopInit );
        return _if(
                e,
                test.getCar(),
                finish,
                loopPerform );
    }

    /**
     * The iteration step of a do syntax.
     *
     * @param ctx The evaluation context.
     * @param test The test and result expressions.
     * @param steps The variable steps.
     * @param commands The commands executed in each iteration.
     * @param c Receives the context holding the result of the do expression.
     * @return A thunk.
     */
    private static Thunk _iteration2(
            EvalCtx ctx,
            Cons test,
            Cons steps,
            Cons commands,
            Cont<EvalCtx> c
            )
    {
        var results = (Cons)test.getCdr();

        // Without result expressions the value of the test is the result.
        Cont<EvalCtx> finish =
                trueResult -> results == Cons.NIL ?
                        c.accept( trueResult ) :
                        _begin2( ctx, results, c );

        Cont<EvalCtx> restart =
                unused -> _iteration2(
                        ctx,
                        test,
                        steps,
                        commands,
                        c );

        Cont<EvalCtx> loopInit =
                unused -> _bindDo2(
                        ctx,
                        steps,
                        Cons.NIL,
                        restart );

        // Process the command list.
        Cont<EvalCtx> loopPerform =
                falseResult -> _begin2(
                        ctx,
                        commands,
                        loopInit );
        return _if2(
                ctx,
                test.getCar(),
                finish,
                loopPerform );
    }

    @Deprecated
    public static Thunk _do(
            Environment e,
            Cons inits,
            Cons steps,
            Cons test,
            Cons commands,
            Cont<FirstClassObject> c )
    {
        Cont<Environment> iteration =
                ext -> _iteration(
                        ext,
                        test,
                        steps,
                        commands,
                        c );

        return _bind(
                e,
                e.extend( Symbol.createObject( "x_do" ) ),
                inits,
                iteration );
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
    public static Thunk _do2(
            EvalCtx ctx,
            Cons inits,
            Cons steps,
            Cons test,
            Cons commands,
            Cont<EvalCtx> c )
    {
        var original = ctx.getEnvironment();

        Cont<EvalCtx> iteration =
                bound -> _iteration2(
                        _detach( bound, original ),
                        test,
                        steps,
                        commands,
                        _rejoin( ctx, c ) );

        return _bind2(
                ctx,
                original.extend( Symbol.createObject( "x_do" ) ),
                inits,
                iteration );
    }

    @Deprecated
    private static Thunk _map(
            Environment env,
            Procedure procedure,
            Cons results,
            Cons remaining,
            Cont<FirstClassObject> result )
    {
        return () -> {
            if ( Cons.NIL == remaining )
                return result.accept( Cons.reverse( results ) );

            Cons next = Scut.as( Cons.class, remaining.getCdr() );

            Cont<FirstClassObject> step = r -> {
                return _map(
                        env,
                        procedure,
                        new Cons( r, results ),
                        next,
                        result );
            };

            return procedure.apply(
                    new Cons( remaining.getCar() ),
                    step );
            };
    }
    private static Thunk _map2(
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

            // The procedure does not yet support evaluation contexts, so the
            // result is received as a plain value.
            Cont<FirstClassObject> step = r -> {
                return _map2(
                        ctx,
                        procedure,
                        new Cons( r, results ),
                        next,
                        result );
            };

            return procedure.apply(
                    new Cons( remaining.getCar() ),
                    step );
            };
    }

    /**
     * Maps a single-argument-procedure to each element in the passed list and
     * returns the results for each call in its result list.
     *
     * @param e The environment used for evaluation.
     * @param procedure A symbol that must evaluate to a procedure.
     * @param list A list of argument lists for procedure.
     * @param c Returns a list of the results.
     * @return A thunk.
     */
    @Deprecated
    public static Thunk _map(
            Environment e,
            Symbol procedure,
            Cons list,
            Cont<FirstClassObject> c )
    {
        return _eval(
                e,
                procedure,
                fco -> _cast(
                        Procedure.class,
                        fco,
                        proc -> _map(
                                e,
                                proc,
                                Cons.NIL,
                                list, c )   ) );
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
    public static Thunk _map2(
            EvalCtx ctx,
            Symbol procedure,
            Cons list,
            Cont<EvalCtx> c )
    {
        return _eval2(
                ctx,
                procedure,
                evaluated -> _cast(
                        Procedure.class,
                        evaluated.getValue(),
                        proc -> _map2(
                                ctx,
                                proc,
                                Cons.NIL,
                                list,
                                c ) ) );
    }
}
