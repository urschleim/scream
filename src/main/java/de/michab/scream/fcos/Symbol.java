/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.fcos;

import java.util.regex.Pattern;

import org.smack.util.collections.WeakMapWithProducer;

import de.michab.scream.pops.EvalCtx;
import de.michab.scream.pops.Primitives;
import de.michab.scream.util.Trampoline.Cont;

/**
 * Represents the Scheme symbol type.
 */
public final class Symbol
extends FirstClassObject
{
    /**
     * The name of the type as used by error reporting.
     *
     * @see FirstClassObject#typename()
     */
    public static final String TYPE_NAME = "symbol";

    /**
     * This symbol's name.
     */
    private final String _name;

    /**
     *
     */
    private static WeakMapWithProducer<String, Symbol> _flyweightMap =
            new WeakMapWithProducer<>( c -> new Symbol( c ) );

    /**
     * The symbol factory.  This has to be used to create new symbols.
     *
     * @param name The new symbol's name.
     * @return The newly created symbol.
     */
    public static synchronized Symbol createObject( String name )
    {
        return _flyweightMap.get( name );
    }

    /**
     * The private constructor.  To create new symbols the static factory method
     * createObject has to be used.
     *
     * @param name The new symbol's name.
     * @see #createObject
     */
    private Symbol( String name )
    {
        _name = name;
        setConstant();
    }

    @Override
    protected Compiled _compile()
    {
        return new Compiled(
                (EvalCtx ctx, Cont<EvalCtx> c) ->
                    Primitives._resolve( ctx, this, c ),
                "resolve " + toString() );
    }

    /**
     * Tests equivalence to another object.
     *
     * @param other The other object used for the comparison.
     * @return {@code true} if the objects were equal.
     * @see FirstClassObject#eq
     */
    @Override
    public boolean eq( FirstClassObject other )
    {
        return equals( other );
    }

    /**
     * Transform this symbol to its string representation.
     *
     * @return A string representation for this object.
     * @see FirstClassObject#toString
     */
    @Override
    public String toString()
    {
        return _name;
    }

    private static final String INITIAL = "[a-zA-Z!$%&*/:<=>?^_~]";
    private static final String SUBSEQUENT = "[a-zA-Z0-9!$%&*/:<=>?^_~+\\-.@]";
    private static final String SIGN_SUBSEQUENT = "[a-zA-Z!$%&*/:<=>?^_~+\\-@]";
    private static final String DOT_SUBSEQUENT = "[a-zA-Z!$%&*/:<=>?^_~+\\-@.]";

    /**
     * Matches the names that can be written without vertical lines, i.e. the
     * r7rs identifiers that are not in vertical lines.
     */
    private static final Pattern PLAIN_IDENTIFIER = Pattern.compile(
            INITIAL + SUBSEQUENT + "*|" +
            "[+\\-]|" +
            "[+\\-]" + SIGN_SUBSEQUENT + SUBSEQUENT + "*|" +
            "[+\\-]\\." + DOT_SUBSEQUENT + SUBSEQUENT + "*|" +
            "\\." + DOT_SUBSEQUENT + SUBSEQUENT + "*" );

    /**
     * Identifiers that are read as numbers and therefore need vertical lines.
     */
    private static final Pattern NUMBER_LIKE = Pattern.compile(
            "[+\\-](i|inf\\.0|nan\\.0)",
            Pattern.CASE_INSENSITIVE );

    private String _forWrite;

    /**
     * Returns the machine-readable representation.  This is the name if the
     * name is a plain identifier.  Otherwise the name is written in vertical
     * lines, with the characters that need it escaped.
     */
    @Override
    public String forWrite()
    {
        var result = _forWrite;

        if ( result == null )
        {
            result =
                    PLAIN_IDENTIFIER.matcher( _name ).matches() &&
                    ! NUMBER_LIKE.matcher( _name ).matches() ?
                            _name :
                            "|" + escapeForVerticalLines( _name ) + "|";
            _forWrite = result;
        }

        return result;
    }

    /**
     * Escapes a name according to the r7rs symbol element rules.  Note that
     * these, other than the string rules, have no escape for the backslash,
     * a hex escape is used instead.
     */
    private static String escapeForVerticalLines( String name )
    {
        var result = new StringBuilder( name.length() );

        for ( int i = 0 ; i < name.length() ; i++ )
        {
            var c = name.charAt( i );

            switch ( c )
            {
            case '|' -> result.append( "\\|" );
            case '\\' -> result.append( "\\x5c;" );
            case 0x07 -> result.append( "\\a" );
            case '\b' -> result.append( "\\b" );
            case '\t' -> result.append( "\\t" );
            case '\n' -> result.append( "\\n" );
            case '\r' -> result.append( "\\r" );
            default -> result.append( c );
            }
        }

        return result.toString();
    }

    /**
     * Convert this object into the Java type system.  Symbols are converted into
     * a string equivalent.
     *
     * @return This symbol as a string.
     */
    @Override
    public String toJava()
    {
        return toString();
    }

    /**
     * The implementation of the standard {@code java.lang.Object.hashCode()}
     * method.
     *
     * @return An hashcode for the object instance.
     */
    @Override
    public int hashCode()
    {
        return _name.hashCode();
    }

    /**
     *
     */
    @Override
    public boolean equals( Object other )
    {
        if ( other == Cons.NIL )
            return false;

        try
        {
            return _name.equals( ((Symbol)other)._name );
        }
        catch ( ClassCastException e )
        {
            return false;
        }
    }
}
