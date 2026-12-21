/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 1998-2024 Michael G. Binz
 */
package de.michab.scream.language;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;
import org.smack.util.io.Redirect;
import org.smack.util.io.Redirect.StdStream;

import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.fcos.Cons;
import de.michab.scream.fcos.SchemeString;

/**
 * scream extensions
 */
public class Scream_Extensions_Test extends ScreamBaseTest
{
    @Test
    public void cons_s_scream$circularq()
            throws Exception
    {
        var t = makeTester();

        t.expectFco(
                "(define circular0 (scream:make-circular! (list 1)))",
                Cons.NIL );
        t.expectFco(
                "(scream:circular? circular0)",
                bTrue );
        t.expectFco(
                "(define circular1 (scream:make-circular! (list 2)))",
                Cons.NIL );
        t.expectFco(
                "(scream:circular? circular0 circular1)",
                bTrue );
        t.expectFco(
                "(scream:circular? circular0 circular1 (list 3))",
                bFalse );
    }

    @Test
    public void basic_s_scream$display_ln()
            throws Exception
    {
        try ( var stdout = new Redirect( StdStream.out ) )
        {
            expectFco(
                    "(scream:display-ln 1)",
                    Cons.NIL );

            assertArrayEquals(
                    "1 \n".getBytes(),
                    stdout.contentRaw() );
        }
    }

    @Test
    public void ScreamEvaluator_scream$eval()
            throws Exception
    {
        var t = makeTester();

        t.expectFco(
                "(scream:eval '(+ 300 10 3))",
                i313 );

        t.execute( """
                (define (offer-donaldian q-expression)
                  (define donaldian 313)
                  (scream:eval q-expression))
                """ );
        assertEqualq(
                s("donaldian"),
                t.expectError( "donaldian", Code.SYMBOL_NOT_DEFINED ).getArgument( 0 ) );

        t.expectFco(
                "(offer-donaldian '(+ 1 donaldian))",
                "314" );

        t.expectError(
                "(scream:eval 1 2)",
                Code.WRONG_NUMBER_OF_ARGUMENTS );
        t.expectError(
                "(scream:eval)",
                Code.WRONG_NUMBER_OF_ARGUMENTS );
        t.expectError(
                "(scream:eval '(1 2))",
                Code.CALLED_NON_PROCEDURAL );
        t.expectError(
                "(scream:eval '(+ 1 2 3 4 5 6 7 8 9 'donald))",
                Code.TYPE_ERROR );
    }

    @Test
    public void basic_s_scream$make_transitive()
            throws Exception
    {
        var t = makeTester();

        t.expectFco(
                "(define numbers? (scream:make-transitive number?))",
                Cons.NIL );
        t.expectFco(
                "(numbers? 1 2 3 4 5)",
                bTrue );
        t.expectFco(
                "(numbers?)",
                bFalse );
        t.expectFco(
                "(numbers? 1 'a 3 4 5)",
                bFalse );
    }

    @Test
    public void runtime$scream_typename()
            throws Exception
    {
        var t = makeTester();

        t.expectFco(
                "(scream:typename '())",
                str( "NIL" ) );
        t.expectFco(
                "(scream:typename #t)",
                str( "boolean" ) );
        t.expectFco(
                "(scream:typename 1)",
                str( "integer" ) );
        t.expectFco(
                "(scream:typename 3.14)",
                str( "real" ) );
        t.expectFco(
                "(scream:typename \"donald\")",
                str( "string" ) );
        t.expectFco(
                "(scream:typename '(1 2))",
                str( "cons" ) );
        t.expectFco(
                "(scream:typename '#(1 2))",
                str( "vector" ) );
    }

    @Test
    public void runtime$scream_assert()
            throws Exception
    {
        var t = makeTester();

        // String.
        t.expectError(
                "(scream:assert:string 'mic '())",
                Code.TYPE_ERROR );
        t.expectFco(
                "(scream:assert:string 'mic \"symbol\")",
                str( "symbol" ) );

        // Symbol.
        t.expectError(
                "(scream:assert:symbol 'mic '())",
                Code.TYPE_ERROR );
        t.expectFco(
                "(scream:assert:symbol 'mic 'symbol)",
                "symbol" );

        // Vector.
        t.expectError(
                "(scream:assert:vector 'test '())",
                Code.TYPE_ERROR );
        t.expectFco(
                "(scream:assert:vector 'test '#())",
                "#()" );
    }

    @Test
    public void repl_s_scream$repl()
            throws Exception
    {
        var t = makeTester();

        t.execute( "(define in (open-input-string \"(+ 1 2) (car 1) exit (+ 3 4)\"))" );
        t.execute( "(define out (open-output-string))" );
        t.execute( "(scream:repl in out \"test-engine\")" );

        var output = ((SchemeString)t.execute(
                "(get-output-string out)" )).getValue();

        t.execute( "(close-port in)" );
        t.execute( "(close-port out)" );

        assertTrue( output.startsWith( "Welcome to test-engine\nscream> " ) );
        assertTrue( output.matches( "(?s).*=> 3\\n.*" ), output );
        assertTrue( output.contains( "error: " ), output );
        assertTrue( output.endsWith( "Bye, bye und auf Wiedersehen ...\n" ), output );
        // Nothing after exit is evaluated.
        assertFalse( output.contains( "=> 7" ), output );
    }

    @Test
    public void repl_s_scream$repl_prompt()
            throws Exception
    {
        var t = makeTester();

        t.execute( "(define in (open-input-string \"(+ 1 2) (+ 3 4)\\n\"))" );
        t.execute( "(define out (open-output-string))" );
        t.execute( "(scream:repl in out \"test-engine\")" );

        var output = ((SchemeString)t.execute(
                "(get-output-string out)" )).getValue();

        t.execute( "(close-port in)" );
        t.execute( "(close-port out)" );

        // One prompt initially, none between the two expressions, and one
        // after the results, before EOF is detected.
        assertEquals( 2, output.split( "scream> ", -1 ).length - 1, output );
        assertTrue( output.contains( "=> 3\n" ), output );
        assertTrue( output.contains( "=> 7\n" ), output );
        assertTrue(
                output.indexOf( "=> 7" ) < output.lastIndexOf( "scream> " ),
                output );
    }

    @Test
    public void repl_s_scream$repl_eof()
            throws Exception
    {
        var t = makeTester();

        t.execute( "(define in (open-input-string \"\"))" );
        t.execute( "(define out (open-output-string))" );
        t.execute( "(scream:repl in out \"test-engine\")" );

        var output = ((SchemeString)t.execute(
                "(get-output-string out)" )).getValue();

        t.execute( "(close-port in)" );
        t.execute( "(close-port out)" );

        assertEquals(
                "Welcome to test-engine\nscream> Bye, bye und auf Wiedersehen ...\n",
                output );
    }

    @Test
    public void runtime$scream_assert_2()
            throws Exception
    {
        var t = makeTester();

        var rx = t.expectError(
                "(scream:assert:string 'mic 0 1)",
                Code.TYPE_ERROR );
        assertEqualq(
                s("mic"),
                rx.getOperationName() );
        assertEqualq( str("string"), rx.getArgument( 0 ) );
        assertEqualq( str("integer"), rx.getArgument( 1 ) );
        assertEqualq( parse("1"), rx.getArgument( 2 ) );
    }
}
