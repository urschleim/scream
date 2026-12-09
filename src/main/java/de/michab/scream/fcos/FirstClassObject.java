/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2026 Michael G. Binz
 */
package de.michab.scream.fcos;

import java.util.Objects;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.pops.EvalCtx;
import de.michab.scream.pops.Primitives;
import de.michab.scream.util.Continuation.Cont;
import de.michab.scream.util.Continuation.Thunk;

/**
 * The base class for all Scheme first-class objects.  A first class object is
 * an object that can be bound to a symbol.
 * <p>The static versions of the methods on this object offer additional
 * NIL handling over the non-static ones.
 * <p>Implementations of FirstClassObjects represent types in Scheme.  Each
 * implementation has to provide a string attribute named TYPE_NAME as a static
 * final member for full integration with type conversion messages.
 */
public abstract class FirstClassObject
{
    /**
     * Marks an fco as constant.  Constant objects cannot be modified.
     * Non-modifiable objects are by default constant.
     */
    private boolean _isConstant;

    /**
     * Evaluates the passed scheme object and returns the result.  Handles a NIL
     * object to evaluate.
     *
     * @param fco The FirstClassObject to evaluate.
     * @param env The environment for the evaluation.
     * @param c The target continuation.
     * @return A thunk.
     * @throws RuntimeX In case the evaluation failed.
     */
    public static Thunk ctEvalS(
        EvalCtx e,
        Cont<EvalCtx> c )
        throws RuntimeX
    {
        var fco = e.getValue();

        if ( fco == Cons.NIL )
            return c.accept( e );

        return fco.ctEval( e , c );
    }

    /**
     * Evaluate this scheme object and return the result.  This default version
     * just evaluates to itself.  This must only be called if it is ensured that
     * the target object is not null.  If in doubt call FCO.evaluate( FCO, FCO ).
     *
     * @param e The environment used to evaluate the object.
     * @param c The continuation that receives the evaluation result
     * @return The thunk.
     * @throws RuntimeX In case the evaluation failed.
     */
    protected Thunk ctEval(
        EvalCtx e,
        Cont<EvalCtx> result )
    {
        e.setValue(this);

        return  () -> {
            if ( _compiled == null )
                _compiled = _compile();
            return _compiled.ctEval( e, result );
        };
    }

    /**
     * Evaluates the passed scheme object and returns the result.  Handles a NIL
     * object to evaluate.
     *
     * @param fco The FirstClassObject to evaluate.
     * @param env The environment for the evaluation.
     * @param c The target continuation.
     * @return A thunk.
     * @throws RuntimeX In case the evaluation failed.
     */
    @Deprecated
    public static Thunk evaluate(
            FirstClassObject fco,
            Environment env,
            Cont<FirstClassObject> c )
        throws RuntimeX
    {
        if ( fco == Cons.NIL )
            return c.accept( fco );

        return fco.evaluate( env, c );
    }

    /**
     * Evaluate this scheme object and return the result.  This default version
     * just evaluates to itself.  This must only be called if it is ensured that
     * the target object is not null.  If in doubt call FCO.evaluate( FCO, FCO ).
     *
     * @param e The environment used to evaluate the object.
     * @param c The continuation that receives the evaluation result
     * @return The thunk.
     * @throws RuntimeX In case the evaluation failed.
     */
    @Deprecated
    protected Thunk evaluate(
        Environment e,
        Cont<FirstClassObject> c )
    {
        return  () -> {
            if ( _compiled == null )
                _compiled = _compile();
            return _compiled.evaluate( e, c );
        };
    }

    /**
     * The implementation of the Scheme {@code eqv?} procedure.  This static
     * method also handles NIL references.
     *
     * @param left The left operand for the comparison.
     * @param right The right operand of the comparison.
     * @return The result of the comparison.
     */
    public static boolean eqv( FirstClassObject left, FirstClassObject right )
    {
        // If one of the references is NIL...
        if ( Cons.NIL == left || Cons.NIL == right )
            // ...do a reference compare.  This is only successful if both object
            // references are NIL.
            return left == right;
        else
            return left.eqv( right );
    }

    /**
     * The implementation of the Scheme {@code eqv?} procedure.  The default
     * implementation delegates the operation to the {@code eq()} method.
     *
     * @param other The object to compare with.
     * @return The result of the comparison.
     */
    protected boolean eqv( FirstClassObject other )
    {
        return eq( other );
    }

    /**
     * The implementation of the scheme {@code eq?} procedure.  Handles NIL
     * references.
     *
     * @param left The left operand for the comparison.
     * @param right The right operand of the comparison.
     * @return The result of the comparison.
     */
    public static boolean eq( FirstClassObject left, FirstClassObject right )
    {
        // If one of the references is NIL...
        if ( Cons.NIL == left || Cons.NIL == right )
            // ...do a reference compare.  This is only successful if both object
            // references are NIL.
            return left == right;
        else
            return left.eq( right );
    }

    /**
     * The implementation of the scheme eq? procedure.  The default compares the
     * references.
     *
     * @param other The object to compare with.
     * @return The result of the comparison.
     */
    protected boolean eq( FirstClassObject other )
    {
        return this == other;
    }

    /**
     * The implementation of the scheme equal? procedure.
     *
     * @param left The left operand for the comparison.
     * @param right The right operand of the comparison.
     * @return The result of the comparison.
     */
    public static boolean equal( FirstClassObject left, FirstClassObject right )
    {
        // If one of the references is NIL...
        if ( Cons.NIL == left || Cons.NIL == right )
            // ...do a reference compare.  This is only successful if both object
            // references are NIL.
            return left == right;
        else
            return left.equal( right );
    }

    /**
     * The implementation of the scheme equal? procedure.  The default is to
     * delegate the comparison to the eqv() method.
     *
     * @param other The object to compare with.
     * @return The result of the comparison.
     */
    protected boolean equal( FirstClassObject other )
    {
        return eqv( other );
    }

    /**
     * Create a human-readable string.  Best example is the Scheme character
     * type: For this the actual character is returned, not the escaped
     * notation.  This default implementation maps to {@link #toString()}.
     *
     * @return The string representation of the object.
     * @see java.lang.Object#toString
     */
    protected String forDisplay()
    {
        return toString();
    }
    public static String forDisplay( FirstClassObject fco )
    {
        if ( fco == Cons.NIL )
            return "()";

        return fco.forDisplay();
    }

    /**
     * Create a machine-readable string.  Best example is the Scheme character
     * type: For this the escaped notation is returned.
     * This default implementation maps to {@link #toString()}.
     *
     * @return The string representation of the object.
     * @see java.lang.Object#toString
     */
    protected String forRead()
    {
        return toString();
    }
    public static String forWrite( FirstClassObject fco )
    {
        if ( fco == Cons.NIL )
            return "'()";

        return fco.forRead();
    }

    /**
     * Create a string from this object.
     *
     * @return The object's string representation.
     */
    @Override
    public String toString()
    {
        return "%s : fcoId=%d".formatted( typename(), id() );
    }

    /**
     * Create a string from this object.  This is used in debugging
     * and represents by default the base for the {@link #forRead()}
     * and {@link #forDisplay()} operations.
     *
     * @param object The object to be transformed.
     * @return The passed object as a string.
     */
    static public String toString( FirstClassObject object )
    {
        if ( Cons.NIL == object )
            return "()";
        else
            return object.toString();
    }

    /**
     * Clone this scheme object.  The default implementation just returns itself.
     * This {@code static} version of this method additionally handles NIL
     * references.
     *
     * @param fco The first class object to be cloned.
     * @return A clone for the passed object.  Note that it depends on the type
     *         of the object whether this is a real clone or identical to the
     *         object passed in.
     */
    public static FirstClassObject copy( FirstClassObject fco )
            throws RuntimeX
    {
        if ( fco == Cons.NIL )
            return Cons.NIL;
        else
            return fco.copy();
    }

    /**
     * Copy this scheme object.  The default implementation returns identity.
     *
     * @return A copy of the object.
     */
    public FirstClassObject copy()
            throws RuntimeX
    {
        return this;
    }

    /**
     * Convert this {@code FirstClassObject} into its corresponding raw
     * Java representation.  If the object represents a
     * {@code SchemeDouble} this method would return an instance of
     * {@code java.lang.Double}.
     *
     * @return The corresponding object from the Java type system.
     * @throws RuntimeX
     */
    public Object toJava() throws RuntimeX
    {
        return toString();
    }

    /**
     * Get the symbolic typename.  Handles NIL references.
     *
     * @param o The object for which the typename gets computed.
     * @return The instances type name.
     * @see FirstClassObject#typename()
     */
    public static String getTypename( FirstClassObject o )
    {
        if ( o == Cons.NIL )
            return "NIL";

        return o.typename();
    }

    /**
     * Return the typename of this {@code FirstClassObject} instance.  This
     * is one of:<br>
     * {@code
     *  list
     *  symbol
     *  vector
     *  integer
     *  real
     *  string
     *  char
     *  object
     * }
     * The default implementation returns the value of the public final static
     * TYPE_NAME field. If this does not exist or is not accessible the name
     * of the class is returned.
     *
     * @return The instances type name.
     */
    public String typename()
    {
        return typename( getClass() );
    }
    public static String typename( Class<?> c )
    {
        String result = null;

        try
        {
            result = (String)c.getField( "TYPE_NAME" ).get( null );
        }
        catch ( Throwable t )
        {
            result = c.getName();
        }

        return result;
    }

    /**
     * Mark a {@code FirstClassObject} as constant. Handles NIL values.
     *
     * @param fco The {@code FirstClassObject} to modify.
     */
    public static <T extends FirstClassObject>
    T setConstant( T fco )
    {
        if ( Cons.NIL != fco )
            fco.setConstant();
        return fco;
    }

    /**
     * Mark a {@code FirstClassObject} as constant.
     */
    public FirstClassObject setConstant()
    {
        _isConstant = true;
        return this;
    }

    /**
     * Returns whether an {@code FirstClassObject} is a constant. Constant
     * objects are the self-evaluating primitives and can be created by the
     * {@code quote} syntax.
     *
     * @param fco The {@code FirstClassObject} to test.
     * @return Whether this should be seen as a constant.
     */
    public static boolean isConstant( FirstClassObject fco )
    {
        return fco == Cons.NIL || fco.isConstant();
    }

    /**
     * Returns whether an {@code FirstClassObject} is a constant. Constant
     * objects are the self-evaluating primitives and can be created by the
     * {@code quote} syntax.
     *
     * @return Whether this should be seen as a constant.
     */
    public boolean isConstant()
    {
        return _isConstant;
    }

    /**
     * Compile this {@code FirstClassObject} into a {@code Compiled}
     * representation.  The default implementation returns a compiled
     * representation quoting this object.
     *
     * @return The compiled representation.
     * @throws RuntimeX If compilation fails.
     */
    protected Compiled _compile()
        throws RuntimeX
    {
        return new Compiled(
                (Environment e, Cont<FirstClassObject> c) -> Primitives._quote(
                        this,
                    c ),
                this.toString() );
    }

    private Compiled _compiled;

    private static int _s_id = 0;

    /**
     * The fco's unique id. Used in debugging.
     */
    private final int _id = ++_s_id;

    /**
     * @return Get the unique id of this fco for debugging.
     */
    public final int id()
    {
        return _id;
    }

    /**
     * Check if the passed fco is of a certain type.
     * <p>
     * A null object results in true for the Cons.class.
     *
     * @param <T> Class type, must extend {@link FirstClassObject}.
     * @param type The target type.
     * @param fco The object to test.
     * @return true if the object is of the requested type.
     */
    public static <T extends FirstClassObject>
    boolean is( Class<T> type, FirstClassObject fco )
    {
        Objects.requireNonNull( type );

        if ( type.equals( Cons.class ) && fco == Cons.NIL )
            return true;

        if ( fco == null )
            return false;

        return type.isAssignableFrom( fco.getClass() );
    }

    /**
     * Convert to the passed class.
     *
     * @param <T> The target type.
     * @param c The target class.
     * @return The type-adjusted reference.
     * @throws RuntimeX mTypeError
     */
    public <T extends FirstClassObject> T
    as( Class<T> c )
            throws RuntimeX
    {
        try
        {
            return c.cast( this );
        }
        catch (ClassCastException e) {
            throw Raise.mTypeError( c, this );
        }
    }
}
