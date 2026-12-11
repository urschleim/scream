/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2022-2023 Michael G. Binz
 */
package de.michab.scream.pops;

import java.util.HashSet;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.fcos.Bool;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.Environment;
import de.michab.scream.fcos.FirstClassObject;
import de.michab.scream.fcos.Symbol;
import de.michab.scream.fcos.Syntax;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;
import de.michab.scream.util.Scut;

/**
 * {@code (case <key> <clause₁> <clause₂> ...)} syntax
 * <p>
 * {@code r7rs 4.2.1 p15}
 */
public class SyntaxCase extends Syntax
{
    static Symbol ELSE = Symbol.createObject( "else" );

    SyntaxCase()
    {
        super( "case" );
    }

    /**
     * Validate a single clause.
     *
     * @param unifier
     * @param clause
     * @throws RuntimeX
     */
    private void validateClause( HashSet<FirstClassObject> unifier, final Cons clause )
            throws RuntimeX
    {
        // datum exp1 ...
        checkArgumentCount( 2, Integer.MAX_VALUE, clause );

        final var datum = clause.getCar();

        if ( FirstClassObject.equal( ELSE, datum ) )
        {
            // must be last clause.
            if ( Cons.NIL != clause.getCdr() )
                throw Raise.mBadClause( clause.getCdr() );
        }
        else
        {
            Cons cdatum = Scut.as(
                    Cons.class,
                    datum,
                    s -> { throw Raise.mBadClause( clause ); });
            // datum must be at least a one element list.
            checkArgumentCount(
                    1,
                    Integer.MAX_VALUE,
                    cdatum );
            Scut.assertUnique(
                    unifier,
                    cdatum );
        }
    }

    @Override
    protected Thunk _executeImpl2( EvalCtx ctx, Cons args,
            Cont<EvalCtx> c ) throws RuntimeX
    {
        checkArgumentCount( 2, Integer.MAX_VALUE, args );

        var key = args.getCar();
        var clauses = Scut.as( Cons.class, args.getCdr() );

        var unifier = new HashSet<FirstClassObject>();

        // Validate clauses
        for ( var i = clauses ; i != Cons.NIL ; i = Scut.as( Cons.class, i.getCdr() ) )
        {
            final var fi = i;
            final var ct = Scut.as(
                    Cons.class,
                    i.getCar(),
                    s -> { throw Raise.mBadClause( fi ); } );

            validateClause( unifier, ct );
        }

        return _case(
                ctx,
                key,
                clauses,
                c);
    }

    /**
     *
     * @param ctx The evaluation context.
     * @param key the evaluated key.
     * @param clauses The remaining clauses.  May be nil.
     * @param c Receives the context holding the result.
     * @return A thunk.
     * @throws RuntimeX
     */
    private static Thunk _caseImpl(
            EvalCtx ctx,
            FirstClassObject key,
            Cons clauses,
            Cont<EvalCtx> c) throws RuntimeX
    {
        if ( Cons.NIL == clauses )
            return c.accept( ctx.setValue( Cons.NIL ) );

        var currentClause = Scut.as( Cons.class, clauses.getCar() );

        if ( Symbol.createObject( "else" ).equals( currentClause.getCar() ))
        {
            return Primitives._begin2(
                    ctx,
                    Scut.as( Cons.class, currentClause.getCdr() ),
                    c );
        }
        var datums = Scut.as( Cons.class, currentClause.getCar() );
        if ( Bool.isTrue( datums.member( key ) ) )
        {
            return Primitives._begin2(
                    ctx,
                    Scut.as( Cons.class, currentClause.getCdr() ),
                    c );
        }

        return _caseImpl(
                ctx,
                key,
                (Cons)clauses.getCdr(),
                c );
    }

    private static Thunk _thunked_caseImpl(
            EvalCtx ctx,
            FirstClassObject key,
            Cons clauses,
            Cont<EvalCtx> c)
    {
        return () -> _caseImpl( ctx, key, clauses, c );
    }

    private static Thunk _case(
            EvalCtx ctx,
            FirstClassObject key,
            Cons clauses,
            Cont<EvalCtx> c) throws RuntimeX
    {
        if ( Cons.NIL == clauses )
            return c.accept( ctx.setValue( Cons.NIL ) );

        Cont<EvalCtx> next = result -> _thunked_caseImpl(
                result,
                result.getValue(),
                clauses,
                c );

        return Primitives._eval2(
                ctx,
                key,
                next );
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
        tle.setPrimitive( new SyntaxCase() );

        return tle;
    }
}
