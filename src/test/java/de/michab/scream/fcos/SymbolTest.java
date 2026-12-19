/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2022 Michael G. Binz
 */
package de.michab.scream.fcos;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;

import de.michab.scream.ScreamBaseTest;
import de.michab.scream.ScreamEvaluator;
import de.michab.scream.frontend.SchemeParser;

public class SymbolTest extends ScreamBaseTest
{
    @Test
    public void constantness() throws Exception
    {
        assertTrue( s1.isConstant() );
    }

    @Test
    public void toJava() throws Exception
    {
        ScreamBaseTest.toJava_(
                Symbol.class,
                String.class,
                "micbinz",
                Symbol::createObject );
    }

    @Test
    public void forWrite() throws Exception
    {
        for ( var e : new String[][]{
                { "donald", "donald" },
                { "Hello", "Hello" },
                { "list->vector", "list->vector" },
                { "set!", "set!" },
                { "a.b", "a.b" },
                { "+", "+" },
                { "-", "-" },
                { "...", "..." },
                { "->x", "->x" },
                { "", "||" },
                { "donald duck", "|donald duck|" },
                { "(a)", "|(a)|" },
                { "a|b", "|a\\|b|" },
                { "a\\b", "|a\\x5c;b|" },
                { "a\tb\n", "|a\\tb\\n|" },
                { "1", "|1|" },
                { "+1", "|+1|" },
                { "1+", "|1+|" },
                { ".", "|.|" },
                { "+i", "|+i|" },
                { "-inf.0", "|-inf.0|" },
                { "λ", "|λ|" } } )
        {
            assertEquals(
                    e[1],
                    FirstClassObject.forWrite( Symbol.createObject( e[0] ) ),
                    e[0] );
        }
    }

    @Test
    public void forWriteRoundtrip() throws Exception
    {
        for ( var name : new String[]{
                "donald", "", "donald duck", "a|b", "a\\b", "a\tb\r\n\u0007\b",
                "1", "+1", ".", "+i", "-nan.0", "λ", "\"quoted\"", "a;b",
                "#t", "'a" } )
        {
            var symbol = Symbol.createObject( name );
            var written = FirstClassObject.forWrite( symbol );

            assertEquals(
                    symbol,
                    new SchemeParser( written ).getExpression(),
                    written );
        }
    }

    @Test
    public void forDisplay() throws Exception
    {
        assertEquals(
                "donald duck",
                FirstClassObject.forDisplay( Symbol.createObject( "donald duck" ) ) );
    }

    @Test
    public void arrowSymbolTest() throws Exception
    {
        ScreamEvaluator se = scriptEngine();

        var result = se.evalFco(
                """
                '=>
                """ );
        assertEquals( s("=>"), result );
    }

}
