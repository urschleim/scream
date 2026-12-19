/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.fcos;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;

import de.michab.scream.ScreamBaseTest;

public class SchemeCharacterTest
{
    private final Character bang = '!';


    @Test
    public void constantness() throws Exception
    {
        assertTrue(
                FirstClassObject.isConstant(
                        SchemeCharacter.createObject( bang ) ) );
    }

    @Test
    public void toJava() throws Exception
    {
        ScreamBaseTest.toJava_(
                SchemeCharacter.class,
                Character.class,
                bang,
                SchemeCharacter::createObject );
    }

    @Test
    public void identity() throws Exception
    {
        SchemeCharacter c = SchemeCharacter.createObject( bang );
        assertNotNull( c );
        assertTrue( c ==  SchemeCharacter.createObject( bang ) );
    }

    @Test
    public void newline() throws Exception
    {
        SchemeCharacter c = SchemeCharacter.createObject( '\n' );
        assertNotNull( c );
        assertTrue( c == SchemeCharacter.NEWLINE );
        assertEquals( "#\\newline", c.forWrite() );
    }

    @Test
    public void space() throws Exception
    {
        SchemeCharacter c = SchemeCharacter.createObject( ' ' );
        assertNotNull( c );
        assertTrue( c == SchemeCharacter.SPACE );
        assertEquals( "#\\space", c.forWrite() );
    }

    @Test
    public void namedCharacters() throws Exception
    {
        for ( var e : new Object[][]{
                { (char)0x07, "#\\alarm" },
                { (char)0x08, "#\\backspace" },
                { (char)0x7f, "#\\delete" },
                { (char)0x1b, "#\\escape" },
                { '\n', "#\\newline" },
                { (char)0x00, "#\\null" },
                { '\r', "#\\return" },
                { ' ', "#\\space" },
                { '\t', "#\\tab" } } )
        {
            var c = SchemeCharacter.createObject( (char)e[0] );

            assertEquals( e[1], c.forWrite(), e[1].toString() );
            assertEquals(
                    c,
                    ScreamBaseTest.parse( (String)e[1] ),
                    e[1].toString() );
        }
    }

    @Test
    public void ascii() throws Exception
    {
        SchemeCharacter c = SchemeCharacter.createObject( '8' );
        assertNotNull( c );
        assertEquals( "#\\8", c.forWrite() );
    }
}
