/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2023 Michael G. Binz
 */
package de.michab.scream.pops;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.fcos.Procedure;
import de.michab.scream.fcos.Symbol;
import de.michab.scream.fcos.Syntax;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;
import de.michab.scream.util.Scut.ConsumerX;

/**
 * {code (let <bindings> <body>)} syntax<br>
 * {code (let* <bindings> <body>)} syntax<br>
 * {code (letrec <bindings> <body>)} syntax<br>
 * <p>
 * {code r7rs 4.2.2 p16}
 */
public abstract class SyntaxLet
    extends Syntax
{
    private SyntaxLet( String name )
    {
        super( name );
    }

    /**
     * A proper list with length greater than 0 of two element lists, each having
     * a symbol as the first element.
     *
     * @return A proper list of symbols that are assigned in the binding list.
     */
    protected Cons validateBindings( Cons bindings ) throws RuntimeX
    {
        final var originalBindings = bindings;
        ConsumerX<Long> ic = s -> {
            throw Raise.mBadBinding( getName(), originalBindings );
        };

        Scut.checkProperLength(
                bindings,
                1,
                Integer.MAX_VALUE,
                ic ,
                ic );

        Cons result = Cons.NIL;

        for ( var c : bindings )
        {
            // Car is a list.
            var binding = Scut.as(
                    Cons.class,
                    c,
                    s-> {
                        throw Raise.mBadBinding( getName(), originalBindings );
                    });
            // Of length 2.
            Scut.checkProperLength(
                    binding,
                    2,
                    2,
                    ic,
                    ic );
            // First element is symbol.
            var symbol = Scut.as(
                    Symbol.class,
                    binding.getCar(),
                    s -> {
                        throw Raise.mBadBinding( getName(), binding );
                    } );

            result = new Cons( symbol, result );
        }

        return result;
    }

    /**
     * {@code (let <bindings> <body>) syntax r7rs, p16}
     * <p>
     * where bindings is ((variable1 init1) ...) and body is a sequence of
     * expressions.
     */
    static public final Syntax letSyntax = new SyntaxLet( "let" )
    {
        private Thunk namedLet(
                EvalCtx ctx,
                Cons args,
                Cont<EvalCtx> c )
            throws RuntimeX
        {
            checkArgumentCount( 3, Integer.MAX_VALUE, args );

            Symbol variable =
                    Scut.as( Symbol.class, args.listRef( 0 ) );
            Cons bindings =
                    Scut.as( Cons.class, args.listRef( 1 ) );
            var body =
                    Scut.as( Cons.class, args.listTail( 2 ) );

            var arguments = Scut.assertUnique(
                    validateBindings( bindings ) ).reverse();

            // TODO ENV_EXTEND
            var extended = ctx.getEnvironment().extend( "named-let" );

            var pbody = new Procedure(
                    extended,
                    arguments,
                    body );
            pbody.setName( variable );

            extended.define( variable, pbody );

            // Receives the context holding the list of init expressions and
            // calls the body.  Procedures do not yet support evaluation
            // contexts, so the result is received as a plain value.
            Cont<EvalCtx> exec = initList -> {
                return pbody.apply(
                        Scut.as( Cons.class, initList.getValue() ),
                        result -> c.accept( ctx.setValue( result ) ) );
            };

            // Pulls the init expressions out of the bindings and
            // executes the body.
            return Primitives._map2(
                    ctx,
                    Symbol.createObject( "cadr" ),
                    bindings,
                    mapped -> Primitives._cast(
                            Cons.class,
                            mapped.getValue(),
                            cons -> Primitives._evalCons2( ctx, cons, exec ) ) );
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
            if ( FirstClassObject.is( Symbol.class, args.getCar() ) )
                return namedLet( ctx, args, c );

            checkArgumentCount( 2, Integer.MAX_VALUE, args );

            Cons bindings =
                    Scut.as( Cons.class, args.getCar() );
            var body =
                    Scut.as( Cons.class, args.getCdr() );

            Scut.assertUnique(
                    validateBindings( bindings ) );

            return Primitives._let2(
                    ctx,
                    // TODO ENV_EXTEND
                    ctx.getEnvironment().extend( getName() ),
                    bindings,
                    body,
                    c);
        }
    };

    /**
     * {@code (let* <bindings> <body>) syntax r7rs, p16}
     * <p>
     * where bindings is ((variable1 init1) ...) and body is a sequence of
     * expressions.
     */
    static public final Syntax letAsteriskSyntax = new SyntaxLet( "let*" )
    {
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
            checkArgumentCount( 2, Integer.MAX_VALUE, args );

            var bindings =
                    Scut.as( Cons.class, args.getCar() );
            var body =
                    Scut.as( Cons.class, args.getCdr() );

            validateBindings( bindings );

            // TODO ENV_EXTEND
            var extended = ctx.getEnvironment().extend( getName() );

            // The init expressions are evaluated in the extended environment
            // to make previous bindings visible.  This is done in a context of
            // its own, the caller's context is left untouched.
            return Primitives._let2(
                    new EvalCtx( extended ),
                    extended,
                    bindings,
                    body,
                    result -> c.accept( ctx.setValue( result.getValue() ) ) );
        }
    };

    /**
     * {code (letrec <bindings> <body>)} syntax<br>
     * <p>
     * {code r7rs 4.2.2 p16}
     */
    static public final Syntax letrecSyntax = new SyntaxLet( "letrec" )
    {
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
            checkArgumentCount( 2, Integer.MAX_VALUE, args );

            var bindings =
                    Scut.as( Cons.class, args.getCar() );
            var body =
                    Scut.as( Cons.class, args.getCdr() );

            var symbols = validateBindings( bindings );

            return Primitives._letRec2(
                    ctx,
                    bindings,
                    body,
                    symbols,
                    c);
        }
    };
}
