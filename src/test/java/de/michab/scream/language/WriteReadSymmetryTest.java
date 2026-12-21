/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2026 Michael G. Binz
 */
package de.michab.scream.language;

import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;

import org.junit.jupiter.api.Test;

import de.michab.scream.ScreamBaseTest;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.SchemeString;

/**
 * Systematically tests the symmetry of {@code write} and {@code read}.
 * <p>
 * For each datum the test writes the datum into a string port, reads it back
 * and checks that the result is {@code equal?} to the original and that
 * writing the result again creates the same text.
 * <p>
 * Each test checks a group of data and reports all failures of the group.
 */
public class WriteReadSymmetryTest extends ScreamBaseTest
{
    private static final String SCRIPT =
"""
            (let ((x (quote DATUM))
                  (out (open-output-string))
                  (out2 (open-output-string))
                  (in #f))
              (define (cleanup)
                (close-output-port out)
                (close-output-port out2)
                (if in (close-input-port in)))
              (guard (e (#t (cleanup) (raise e)))
                (write x out)
                (let ((text (get-output-string out)))
                  (set! in (open-input-string text))
                  (let ((y (read in)))
                    (write y out2)
                    (let ((text2 (get-output-string out2)))
                      (cleanup)
                      (list EQUAL text2 text))))))
""";

    /**
     * Checks the data of a group.
     *
     * @param checkEqual If {@code false} the {@code equal?} check is skipped.
     * This is needed for data for which {@code equal?} is not defined or does
     * not terminate, e.g. circular lists or NaN.
     * @param data The data in Scheme source notation.
     */
    private void check( boolean checkEqual, String... data ) throws Exception
    {
        var se = scriptEngine();
        var failures = new ArrayList<String>();

        for ( var datum : data )
        {
            var script = SCRIPT
                    .replace( "DATUM", datum )
                    .replace( "EQUAL", checkEqual ? "(equal? x y)" : "#t" );

            try
            {
                var result = (Cons)se.evalFco( script );

                var equal = bTrue.equals( result.listRef( 0 ) );
                var text2 = ((SchemeString)result.listRef( 1 )).getValue();
                var text = ((SchemeString)result.listRef( 2 )).getValue();

                if ( ! equal )
                    failures.add(
                            "%s: written as '%s', not equal after reading."
                            .formatted( datum, text ) );
                else if ( ! text.equals( text2 ) )
                    failures.add(
                            "%s: written as '%s', written again as '%s'."
                            .formatted( datum, text, text2 ) );
            }
            catch ( Exception e )
            {
                failures.add(
                        "%s: %s".formatted( datum, e.getMessage() ) );
            }
        }

        assertTrue(
                failures.isEmpty(),
                () -> "\n" + String.join( "\n", failures ) );
    }

    @Test
    public void booleans() throws Exception
    {
        check( true,
                "#t",
                "#f" );
    }

    @Test
    public void integers() throws Exception
    {
        check( true,
                "0",
                "1",
                "-1",
                "313",
                "-313",
                "1000000000000" );
    }

    @Test
    public void reals() throws Exception
    {
        check( true,
                "0.5",
                "-0.5",
                "3.1415",
                "1e10",
                "1.5e-5",
                "+inf.0",
                "-inf.0" );
    }

    @Test
    public void realNan() throws Exception
    {
        check( false,
                "+nan.0" );
    }

    @Test
    public void characters() throws Exception
    {
        check( true,
                "#\\a",
                "#\\A",
                "#\\8",
                "#\\(",
                "#\\)",
                "#\\\"",
                "#\\\\",
                "#\\;",
                "#\\|",
                "#\\λ",
                "#\\x41",
                "#\\x0" );
    }

    @Test
    public void charactersNamed() throws Exception
    {
        check( true,
                "#\\space",
                "#\\newline",
                "#\\tab",
                "#\\alarm",
                "#\\backspace",
                "#\\delete",
                "#\\escape",
                "#\\null",
                "#\\return" );
    }

    @Test
    public void strings() throws Exception
    {
        check( true,
                "\"\"",
                "\"abc\"",
                "\"a b\"",
                "\"a\\\"b\"",
                "\"a\\\\b\"",
                "\"a\\nb\"",
                "\"a\\tb\\r\"",
                "\"a\\ab\\b\"",
                "\"\\x41;\"",
                "\"\\x0;\"",
                "\"λ丧\"",
                "\"a|b\"",
                "\"a\\|b\"",
                "\"'q'\"",
                "\"(a . b)\"",
                "\"#\\a\"",
                "\";\"",
                // Raw newline and line continuation.
                "\"a\nb\"",
                "\"a\\\n   b\"" );
    }

    @Test
    public void symbols() throws Exception
    {
        check( true,
                "a",
                "donald",
                "hello->world",
                "set!",
                "+",
                "-",
                "...",
                "->x" );
    }

    @Test
    public void symbolsInVerticalLines() throws Exception
    {
        check( true,
                "|a b|",
                "||",
                "|a\\|b|",
                "|a\\x5c;b|",
                "|a\\tb|",
                "|1|",
                "|+1|",
                "|.|",
                "|+i|",
                "|-inf.0|",
                "|λ|",
                "|\"q\"|",
                "|a;b|",
                "|#t|" );
    }

    @Test
    public void emptyList() throws Exception
    {
        check( true,
                "()" );
    }

    @Test
    public void lists() throws Exception
    {
        check( true,
                "(1 2 3)",
                "(a . b)",
                "(1 2 . 3)",
                "((a b) (c d))",
                "(1 (2 (3)))",
                "(a (b . c) . d)",
                "(quote a)",
                "(quote (a b))" );
    }

    @Test
    public void listsWithEmptyLists() throws Exception
    {
        check( true,
                "(())",
                "(1 () 2)",
                "(() . ())" );
    }

    @Test
    public void listsWithMixedElements() throws Exception
    {
        check( true,
                "(\"s\" #\\c |s y| 1.5 #t)",
                "(#\\a #\\space #\\newline)",
                "(\"a\\\\b\" |a\\|b|)" );
    }

    @Test
    public void vectors() throws Exception
    {
        check( true,
                "#()",
                "#(1 2 3)",
                "#(a \"b\" #\\c |d e|)",
                "#(#(1) (2) ())",
                "#((1 . 2))" );
    }

    @Test
    public void bytevectors() throws Exception
    {
        check( true,
                "#u8()",
                "#u8(0 1 255)" );
    }

    @Test
    public void circularLists() throws Exception
    {
        // equal? does not terminate for circular lists.
        check( false,
                "#0=(a b c . #0#)",
                "(1 #0=(11 . #1=(12 . #0#)) 2 . #1#)" );
    }
}
