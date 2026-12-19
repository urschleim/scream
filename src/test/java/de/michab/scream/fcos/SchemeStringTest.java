/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.fcos;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

import java.nio.charset.StandardCharsets;

import org.junit.jupiter.api.Test;

import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;

public class SchemeStringTest
{
    @Test
    public void basic() throws Exception
    {
        assertEquals( 3, new StringBuilder( "313" ).length() );
    }

    @Test
    public void basic_2() throws Exception
    {
        String s = "λ Hélô 丧";
        assertEquals( 8, s.length() );
        byte[] bytes = s.getBytes( StandardCharsets.UTF_8 );
        assertTrue( 8 < bytes.length );
        String s2 = new String( bytes, StandardCharsets.UTF_8 );
        assertEquals( s, s2 );
    }

    @Test
    public void copyTest() throws Exception
    {
        SchemeString s = FirstClassObject.setConstant(
                SchemeString.make( "Motörhead" ) );
        assertTrue( s.isConstant() );
        assertFalse( s.copy().isConstant() );
    }

    @Test
    public void copyPreservesEscapeSequences() throws Exception
    {
        // Backslash followed by 'n', i.e. not a newline.
        var s = SchemeString.make( "a\\nb\\\"c" );
        assertEquals( s.getValue(), s.copy().getValue() );
    }

    @Test
    public void constantness2() throws Exception
    {
        SchemeString s = FirstClassObject.setConstant(
                SchemeString.make( "Motörhead" ) );
        try
        {
            s.fill( 'x' );
            fail();
        }
        catch ( RuntimeX e )
        {
            assertEquals( Code.CANNOT_MODIFY_CONSTANT, e.getCode() );
        }
    }
    @Test
    public void constantness3() throws Exception
    {
        SchemeString s = FirstClassObject.setConstant(
                SchemeString.make( "Motörhead" ) );
        try
        {
            s.setCharAt( 0, 'x' );
            fail();
        }
        catch ( RuntimeX e )
        {
            assertEquals( Code.CANNOT_MODIFY_CONSTANT, e.getCode() );
        }
    }

    @Test
    public void toJava() throws Exception
    {
        ScreamBaseTest.toJava_(
                SchemeString.class,
                String.class,
                "micbinz",
                SchemeString::makeEscaped );
    }

    @Test
    public void constructorLengthFiller() throws Exception
    {
        final var L = 5;
        final var F = '!';

        var s = new SchemeString( L, F );
        assertEquals( L, s.length() );

        for ( var i = 0 ; i < s.length() ; i++ )
        {
            assertEquals(
                    F,
                    s.getCharAt( i ) );
        }

        var j = s.toJava();
        assertNotNull( j );
        assertInstanceOf( String.class, j );
        String js = (String)j;
        assertEquals( L, js.length() );
        for ( var i = 0 ; i < js.length() ; i++ )
        {
            assertEquals(
                    F,
                    js.charAt( i ) );
        }
    }

    @Test
    public void constructorLengthFiller_negativeLength() throws Exception
    {
        assertThrows(
                IllegalArgumentException.class,
                () -> new SchemeString( -1, 'x' ) );
    }

    @Test
    public void constructorLengthFiller_zeroLength() throws Exception
    {
        assertEquals( 0, new SchemeString( 0, 'x' ).length() );
    }

    @Test
    public void scEscape_basic() throws Exception
    {
        assertEquals( "", SchemeString.scEscape( "" ) );
        assertEquals( "plain", SchemeString.scEscape( "plain" ) );
        assertEquals( "a\\\\b", SchemeString.scEscape( "a\\b" ) );
        assertEquals( "a\\\"b", SchemeString.scEscape( "a\"b" ) );
        assertEquals(
                "\\a\\b\\t\\n\\r",
                SchemeString.scEscape( "\u0007\b\t\n\r" ) );
        assertEquals( "Düsenjäger λ", SchemeString.scEscape( "Düsenjäger λ" ) );
    }

    @Test
    public void scUnescape_basic() throws Exception
    {
        assertEquals( "", SchemeString.scUnescape( "" ) );
        assertEquals( "plain", SchemeString.scUnescape( "plain" ) );
        assertEquals( "a\\b", SchemeString.scUnescape( "a\\\\b" ) );
        assertEquals( "a\"b", SchemeString.scUnescape( "a\\\"b" ) );
        assertEquals(
                "\u0007\b\t\n\r",
                SchemeString.scUnescape( "\\a\\b\\t\\n\\r" ) );
        assertEquals( "Düsenjäger λ", SchemeString.scUnescape( "Düsenjäger λ" ) );
    }

    @Test
    public void scUnescape_backslashFollowedByLetter() throws Exception
    {
        // An escaped backslash followed by 'n' is not a newline.
        assertEquals( "a\\nb", SchemeString.scUnescape( "a\\\\nb" ) );
    }

    @Test
    public void scUnescape_hex() throws Exception
    {
        assertEquals( "A", SchemeString.scUnescape( "\\x41;" ) );
        assertEquals( "λ!", SchemeString.scUnescape( "\\x3bb;!" ) );
        assertEquals( "\uD83D\uDE00", SchemeString.scUnescape( "\\x1F600;" ) );
    }

    @Test
    public void scUnescape_lineContinuation() throws Exception
    {
        assertEquals( "ab", SchemeString.scUnescape( "a\\\nb" ) );
        assertEquals( "ab", SchemeString.scUnescape( "a\\  \t\r\n \t b" ) );
        assertEquals( "ab", SchemeString.scUnescape( "a\\\rb" ) );
    }

    @Test
    public void scUnescape_verticalBar() throws Exception
    {
        assertEquals( "a|b", SchemeString.scUnescape( "a\\|b" ) );
        assertEquals( "a|b", SchemeString.scUnescape( "a|b" ) );
    }

    @Test
    public void scUnescape_invalid() throws Exception
    {
        for ( var s : new String[]{
                "\\",
                "\\q",
                "\\x41",
                "\\x;",
                "\\xZZ;",
                "\\x110000;",
                "\\x-1;",
                "\\xD800;",
                "\\xDFFF;",
                "a\\ b" } )
        {
            assertThrows(
                    IllegalArgumentException.class,
                    () -> SchemeString.scUnescape( s ),
                    s );
        }
    }

    @Test
    public void scEscape_scUnescape_roundtrip() throws Exception
    {
        for ( var s : new String[]{
                "",
                "plain",
                "\\",
                "\\n",
                "\\\"",
                "a\\\\b\"c\nd\te\rf\u0007g\bh",
                "λ \\x41; 丧" } )
        {
            assertEquals( s, SchemeString.scUnescape( SchemeString.scEscape( s ) ) );
        }
    }

    @Test
    public void constructorFromString() throws Exception
    {
        var S = "313";
        var s = SchemeString.make( S );
        assertEquals( S.length(), s.length() );
        assertEquals( S, s.toJava() );
        assertFalse( s.isConstant() );
        s.setCharAt( 0, 'x' );
        assertEquals( "x13", s.toJava() );
        s.fill( '#' );
        assertEquals( "###", s.toJava() );
    }

    @Test
    public void compareTo() throws Exception
    {

        var thirteen = SchemeString.make( "313" );
        var fourteen = SchemeString.make( "314" );

        assertEquals( -1, thirteen.compareTo( fourteen ) );
        assertEquals( 0, fourteen.compareTo( fourteen ) );
        assertEquals( 1, fourteen.compareTo( thirteen ) );
    }

    @Test
    public void equal() throws Exception
    {

        var thirteen = SchemeString.make( "313" );
        var fourteen = SchemeString.make( "314" );
        var zero = Real.createObject( 0.0 );

        assertTrue( thirteen.equal( thirteen ) );
        assertFalse( fourteen.equal( thirteen ) );
        assertFalse( fourteen.equal( zero ) );
        assertFalse( fourteen.equal( Cons.NIL ) );
    }

    @Test
    public void equalStringsHaveEqualHashCodes() throws Exception
    {
        var a = SchemeString.make( "313" );
        var b = SchemeString.make( "313" );

        assertTrue( a.equals( b ) );
        assertEquals( a.hashCode(), b.hashCode() );
    }

    @Test
    public void appendTest() throws Exception
    {
        var thirteen = SchemeString.make( "313" );
        var thirteenNull = thirteen.append( null );

        assertTrue( thirteen.equals( thirteenNull ) );
    }
}
