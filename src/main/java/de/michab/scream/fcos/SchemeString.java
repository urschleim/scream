/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2026 Michael G. Binz
 */
package de.michab.scream.fcos;

import java.nio.charset.StandardCharsets;

import de.michab.scream.Raise;
import de.michab.scream.RuntimeX;
import de.michab.scream.util.Scut;

/**
 * The Scheme string type.
 *
 * Note: Do not use non-constant SchemeStrings as keys in a hash table
 * since a mutation of a string would change its hash code and
 * confuse the hash table.
 *
 * @author Michael Binz
 */
public class SchemeString
    extends FirstClassObject
{
    /**
     * The name of the type as used by error reporting.
     *
     * @see FirstClassObject#typename()
     */
    public static final String TYPE_NAME = "string";

    /**
     * This string's value.
     */
    private final StringBuilder _value;

    /**
     * Create a new string in a specified length, initialized with the passed
     * character.
     *
     * @param length The length of the new string.  Must be greater than or
     * equal to zero.
     * @param filler A character used to fill the new string.
     *
     * @throws IllegalArgumentException if {@code length} is negative.
     */
    public SchemeString( int length, char filler )
    {
        if ( length < 0 )
            throw new IllegalArgumentException( "length must be non-negative" );

        _value = new StringBuilder( length );
        // Note: After creating this StringBuffer with a length, only the capacity
        // is set to length.  Before one can access indices between 0 and length-1
        // the string length has to be set.  Not very intuitive.
        _value.setLength( length );
        // At last fill the new string with the specified character.
        uncheckedFill( filler );
    }

    private SchemeString( StringBuilder builder )
    {
        _value = builder;
    }

    /**
     * Create a {@code SchemeString} from the passed literal string.
     * @param s The value for the string.  This is taken literally,
     * escapes are not parsed.
     * @return A newly allocated non-constant string.
     */
    public static SchemeString make( String s )
    {
        return new SchemeString( new StringBuilder( s ) );
    }

    /**
     * Create a {@code SchemeString} from the content of a Scheme string
     * literal, without the surrounding double quotes.  Escape sequences are
     * replaced by the characters they represent, see
     * {@link #scUnescape(String)}.  The {@code toString()} method can be used
     * to get again the same literal, including the double quotes.
     *
     * @param s The value for the string.  This can contain escaped characters.
     * @return A newly allocated non-constant string.
     * @throws IllegalArgumentException If the passed string contains an
     * invalid escape sequence.
     */
    public static SchemeString makeEscaped( String s )
    {
        return new SchemeString( new StringBuilder( scUnescape( s ) ) );
    }

    /**
     * Get this object's value as a Java string.  This is the actual string
     * value, not the literal string representation, i.e. no escaped characters
     * like '\"' are contained in the returned string.
     *
     * @return The value of the string.
     */
    public String getValue()
    {
        return _value.toString();
    }

    /**
     * Get this string's length.
     *
     * @return This string's length.
     */
    public int length()
    {
        return _value.length();
    }

    /**
     * Set the character at the specified position.  This is only allowed for
     * non-constant strings.
     *
     * @param idx The position to set the character at.  Has to be in range 0
     *            to this.length()-1.
     * @param character The character to set.
     * @throws RuntimeX If the index is out of bounds or the string was constant.
     */
    public void setCharAt( int idx, char character )
            throws RuntimeX
    {
        if ( isConstant() )
            throw Raise.mCannotModifyConstant( this );

        try
        {
            _value.setCharAt( idx, character );
        }
        catch ( StringIndexOutOfBoundsException e )
        {
            throw Raise.mIndexOutOfBounds( idx );
        }
    }

    /**
     * Get the character at the specified position.
     *
     * @param idx The index to read.
     * @return The character from the specified position.
     * @throws RuntimeX In case the index is out of bounds.
     */
    public char getCharAt( int idx )
            throws RuntimeX
    {
        try
        {
            return _value.charAt( idx );
        }
        catch ( StringIndexOutOfBoundsException e )
        {
            throw Raise.mIndexOutOfBounds( idx );
        }
    }

    /**
     * Return a substring.
     *
     * @param start The inclusive start index of the substring in range
     * 0..length.  Must not be greater than end.
     * @param end The exclusive end index of the substring in range
     * 0..length.
     * @return The requested substring.
     * @throws RuntimeX In case one of the indices were wrong.
     */
    public SchemeString substring( int start, int end )
            throws RuntimeX
    {
        var length = length();

        if ( start < 0 || start > length )
            throw Raise.mIndexOutOfBounds( start );
        if ( end < start || end > length )
            throw Raise.mIndexOutOfBounds( end );

        return SchemeString.make( _value.substring( start, end ) );
    }

    /**
     * Creates a new {@code SchemeString} from the current one with the
     * argument String appended.
     *
     * @param other The string to append.
     * @return The concatenated string.
     */
    public SchemeString append( SchemeString other )
    {
        if ( other == null )
            return this;

        var combined = new StringBuilder( length() + other.length() );
        combined.append( _value );
        combined.append( other._value );
        return new SchemeString( combined );
    }

    /**
     * Compare this {@code SchemeString} with the passed string.
     *
     * @param other The string to compare with.
     * @return a negative integer, zero, or a positive integer as the specified
     *         String is greater than, equal to, or less than this String.
     *         Note that this is not what is expected, but compliant with
     *         {@code String.compareTo()}.
     */
    public int compareTo( SchemeString other )
    {
        return getValue().compareTo( other.getValue() );
    }

    /**
     * Compare this {@code SchemeString} with the passed string, ignoring
     * case considerations.
     *
     * @param other The string to compare with.
     * @return a negative integer, zero, or a positive integer as the specified
     *         String is greater than, equal to, or less than this String,
     *         ignoring case considerations.  Note that this is not what is
     *         expected, but compliant with
     *         {@code String.compareIgnoreCase}.
     */
    public int compareToIgnoreCase( SchemeString other )
    {
        return getValue().compareToIgnoreCase( other.getValue() );
    }

    /**
     * Create a list of characters from this string.
     *
     * @return The character list.
     */
    public Cons toCons()
    {
        FirstClassObject[] resultArray = new FirstClassObject[ length() ];

        for ( int i = 0 ; i < resultArray.length ; i++ )
            resultArray[i] = SchemeCharacter.createObject( _value.charAt( i ) );

        return Cons.create( resultArray );
    }

    public Bytevector toBytevector(
            long startIdx,
            long endIdx ) throws RuntimeX
    {
        if ( endIdx < startIdx )
            throw Raise.mIllegalArgument( "end < start" );
        var length =
                length();
        var iStart =
                Scut.assertMaxIndex( length, startIdx );
        var iEnd =
                Scut.assertMaxIndex( length, endIdx );

        return new Bytevector(
                        getValue().substring(
                                iStart,
                                iEnd ).getBytes(
                                        StandardCharsets.UTF_8 ) );
    }

    /**
     * Fill the string with the passed character.  This method is private and
     * does <i>not</i> check the string's constantness.
     *
     * @param filler The character to use for filling the entire string.
     */
    private void uncheckedFill( char filler )
    {
        for ( int i = _value.length() -1 ; i >= 0 ; i-- )
            _value.setCharAt( i, filler );
    }

    /**
     * Fills the string with the passed character.  This is only allowed for
     * non-constant strings.
     *
     * @param filler The character to use for filling the entire string.
     * @throws RuntimeX In case the string was marked as constant.
     * @see de.michab.scream.fcos.FirstClassObject#isConstant
     */
    public void fill( char filler )
            throws RuntimeX
    {
        if ( isConstant() )
            throw Raise.mCannotModifyConstant( this );

        uncheckedFill( filler );
    }

    @Override
    public boolean equals( Object obj )
    {
        return this == obj ||
                (obj instanceof SchemeString other &&
                        getValue().equals( other.getValue() ));
    }

    @Override
    public int hashCode()
    {
        return getValue().hashCode();
    }

    /**
     * The implementation of the Scheme equal? procedure.  This is the least
     * efficient one since lists and arrays are deep compared. For other types
     * eqv? is used.
     *
     * @param other The string to compare with this string.
     * @return {@code true} if the passed string is equal to this string.
     */
    @Override
    public boolean equal( FirstClassObject other )
    {
        return other instanceof SchemeString string &&
                getValue().equals( string.getValue() );
    }

    @Override
    public String forWrite()
    {
        return "\"" + scEscape( getValue() ) + "\"";
    }

    @Override
    public String forDisplay()
    {
        return getValue();
    }

    /**
     * This returns the literal representation of the string object in Scheme
     * syntax.  Use the {@code getValue()} for the physical string.
     *
     * @return A literal representation of the string.
     * @see SchemeString#getValue
     * @see FirstClassObject#toString
     */
    @Override
    public String toString()
    {
        return forWrite();
    }

    /**
     * Escapes a plain string according to the Scheme string literal rules,
     * so that the result can be placed between double quotes.  Backslash and
     * double quote are escaped, as are the mnemonic control characters
     * {@code \a \b \t \n \r}.
     *
     * @param string The plain string.
     * @return The escaped string, without surrounding double quotes.
     * @see #scUnescape(String)
     */
    public static String scEscape( String string )
    {
        var result = new StringBuilder( string.length() );

        for ( int i = 0 ; i < string.length() ; i++ )
        {
            var c = string.charAt( i );

            switch ( c )
            {
            case '\\' -> result.append( "\\\\" );
            case '"' -> result.append( "\\\"" );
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
     * Converts a Scheme escaped string, as found between the double quotes of
     * a string literal, into the corresponding plain string.  Supported are
     * the escapes {@code \a \b \t \n \r \" \\ \|}, the hex escape
     * {@code \x<hex>;} for Unicode scalar values (surrogates are rejected) and the line continuation, i.e. a backslash followed by
     * optional intraline whitespace, a line ending and optional intraline
     * whitespace, which is removed.
     *
     * @param string The escaped string, without surrounding double quotes.
     * @return The plain string.
     * @throws IllegalArgumentException If the passed string contains an
     * invalid escape sequence.
     * @see #scEscape(String)
     */
    public static String scUnescape( String string )
    {
        var length = string.length();
        var result = new StringBuilder( length );

        for ( int i = 0 ; i < length ; )
        {
            var c = string.charAt( i++ );

            if ( c != '\\' )
            {
                result.append( c );
                continue;
            }

            if ( i >= length )
                throw new IllegalArgumentException(
                        "Dangling backslash." );

            c = string.charAt( i++ );

            switch ( c )
            {
            case 'a' -> result.append( (char)0x07 );
            case 'b' -> result.append( '\b' );
            case 't' -> result.append( '\t' );
            case 'n' -> result.append( '\n' );
            case 'r' -> result.append( '\r' );
            case '"' -> result.append( '"' );
            case '\\' -> result.append( '\\' );
            case '|' -> result.append( '|' );
            case 'x' ->
            {
                var end = string.indexOf( ';', i );
                if ( end < 0 )
                    throw new IllegalArgumentException(
                            "Unterminated hex escape." );
                result.appendCodePoint( parseHexEscape( string.substring( i, end ) ) );
                i = end + 1;
            }
            case ' ', '\t', '\n', '\r' ->
                i = skipLineContinuation( string, i - 1 );
            default -> throw new IllegalArgumentException(
                    "Invalid escape: \\" + c );
            }
        }

        return result.toString();
    }

    private static int parseHexEscape( String hex )
    {
        if ( hex.isEmpty() )
            throw new IllegalArgumentException( "Empty hex escape." );

        for ( int i = 0 ; i < hex.length() ; i++ )
        {
            var c = hex.charAt( i );
            if ( ! (('0' <= c && c <= '9') ||
                    ('a' <= c && c <= 'f') ||
                    ('A' <= c && c <= 'F')) )
                throw new IllegalArgumentException(
                        "Invalid hex escape: " + hex );
        }

        try
        {
            var result = Integer.parseInt( hex, 16 );
            if ( ! Character.isValidCodePoint( result ) ||
                    (0xD800 <= result && result <= 0xDFFF) )
                throw new IllegalArgumentException(
                        "Invalid hex escape: " + hex );
            return result;
        }
        catch ( NumberFormatException e )
        {
            throw new IllegalArgumentException(
                    "Invalid hex escape: " + hex );
        }
    }

    /**
     * Skips a line continuation.
     *
     * @param string The string.
     * @param start The index of the first character after the backslash.
     * @return The index of the first character after the continuation.
     */
    private static int skipLineContinuation( String string, int start )
    {
        var length = string.length();
        var i = start;

        while ( i < length && isIntralineWhitespace( string.charAt( i ) ) )
            i++;

        if ( i < length && string.charAt( i ) == '\r' )
        {
            i++;
            if ( i < length && string.charAt( i ) == '\n' )
                i++;
        }
        else if ( i < length && string.charAt( i ) == '\n' )
        {
            i++;
        }
        else
        {
            throw new IllegalArgumentException(
                    "Invalid line continuation." );
        }

        while ( i < length && isIntralineWhitespace( string.charAt( i ) ) )
            i++;

        return i;
    }

    private static boolean isIntralineWhitespace( char c )
    {
        return c == ' ' || c == '\t';
    }

    /**
     * Creates a clone of a given {@code SchemeString} object.  Note that
     * the returned string is not constant.
     *
     * @return A clone of this object.
     * @see FirstClassObject#clone
     */
    @Override
    public SchemeString copy()
    {
        return new SchemeString( new StringBuilder( getValue() ) );
    }

    /**
     * Converts this this Scheme string object to a corresponding
     * {@code java.lang.String} object.
     *
     * @return An object representing this object in the Java type system.
     */
    @Override
    public String toJava()
    {
        return getValue();
    }
}
