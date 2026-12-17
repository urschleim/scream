/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2023 Michael G. Binz
 */
package de.michab.scream.language;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;
import org.smack.util.io.Redirect;
import org.smack.util.io.Redirect.StdStream;

import de.michab.scream.RuntimeX;
import de.michab.scream.RuntimeX.Code;
import de.michab.scream.ScreamBaseTest;
import de.michab.scream.fcos.SchemeString;

/**
 * rsr7 6.11 Exceptions, p54
 *
 * @author micbinz
 */
public class R7rs_6_11_Exceptions_Test extends ScreamBaseTest
{
    /**
     * r7rs 6.11 p54
     */
    @Test
    public void withExceptionHandler() throws Exception
    {
        try ( var stdout = new Redirect( StdStream.out ) )
        {
            expectFco(
"""
            (call-with-current-continuation
              (lambda (k)
                (with-exception-handler
                  (lambda (x)
                    (display "condition: ")
                    (write x)
                    (newline)
                    (k 'exception))
              (lambda ()
                (+ 1 (raise 'an-error))))))
""",
                "exception" );

            assertEquals(
                    "condition: an-error",
                    stdout.content().get( 0 ) );
        }
    }

    /**
     * r7rs 6.11 p54
     */
    @Test
    public void withExceptionHandler2() throws Exception
    {
        try ( var stdout = new Redirect( StdStream.out ) )
        {
            expectError(
"""
            (with-exception-handler
              (lambda (x)
                (display "something went wrong\\n"))
              (lambda ()
                (+ 1 (raise 'an-error))))
""",
              Code.NOT_CONTINUABLE );

            assertEquals(
                    "something went wrong",
                    stdout.content().get( 0 ) );
        }
    }

    /**
     * r7rs 6.11 p54
     */
    @Test
    public void raiseContinuable() throws Exception
    {
        try ( var stdout = new Redirect( StdStream.out ) )
        {
            expectFco(
"""
            (with-exception-handler
              (lambda (con)
                (cond
                  ((string? con)
                   (display con))
                  (else
                   (display "a warning has been issued")))
                42)
              (lambda ()
                (+ (raise-continuable "should be a number")
                   23)))
""",
              "65" );

            assertEquals(
                    "should be a number",
                    stdout.content().get( 0 ) );
        }
    }

    /**
     * Leaving the scope of a handler through a continuation removes the
     * handler.
     */
    @Test
    public void handlerIsRemovedWhenScopeIsLeft() throws Exception
    {
        expectError(
"""
            (call-with-current-continuation
              (lambda (k)
                (with-exception-handler
                  (lambda (x) 0)
                  (lambda () (k 1)))))
            (raise 'oops)
""",
              Code.RAISE );
    }

    /**
     * Reentering the scope of a handler through a continuation installs the
     * handler again.
     */
    @Test
    public void handlerIsRestoredWhenScopeIsReentered() throws Exception
    {
        expectFco(
"""
            (define k #f)
            (define count 0)
            (define result '())
            (with-exception-handler
              (lambda (e) 100)
              (lambda ()
                (let ((v (call/cc (lambda (c) (set! k c) 0))))
                  (set! result (cons (+ v (raise-continuable 'oops)) result))
                  v)))
            (set! count (+ count 1))
            (if (< count 2) (k 5))
            result
""",
              "(105 100)" );
    }

    /**
     * The handlers of a nested scope are removed when the scope is left
     * normally, the outer handler stays active.
     */
    @Test
    public void nestedHandlers() throws Exception
    {
        expectFco(
"""
            (with-exception-handler
              (lambda (e) 1)
              (lambda ()
                (with-exception-handler
                  (lambda (e) 2)
                  (lambda () 0))
                (raise-continuable 'oops)))
""",
              "1" );
    }

    /**
     * r7rs 6.11 p54
     */
    @Test
    public void callWithCc_errorInHandler() throws Exception
    {
            expectError(
"""
            (with-exception-handler
              (lambda (con)
                not-defined)
              (lambda ()
                (raise 'not-used)))
""",
              Code.SYMBOL_NOT_DEFINED );
    }

    /**
     * r7rs 6.11 p54
     */
    @Test
    public void callWithCc_errorInThunk() throws Exception
    {
            expectError(
"""
            (with-exception-handler
              (lambda (con)
                1)
              (lambda ()
                not-defined
                (raise 'not-used)))
""",
              Code.SYMBOL_NOT_DEFINED );
    }

    /**
     * https://www.scheme.com/tspl4/exceptions.html
     */
    @Test
    public void schemeCom_11_1_RaisingAndHandlingExceptions_1() throws Exception
    {
            expectFco(
"""
            (list
              (call/cc
                (lambda (k)
                  (vector
                    (with-exception-handler
                      (lambda (x) (k (+ x 5)))
                      (lambda () (+ (raise 17) 8)))))))
""",
                "(22)" );

    }

    /**
     * https://www.scheme.com/tspl4/exceptions.html
     */
    @Test
    public void schemeCom_11_1_RaisingAndHandlingExceptions_2() throws Exception
    {
            expectFco(
"""
            (list
              (vector
                (with-exception-handler
                  (lambda (x) (+ x 5))
                  (lambda () (+ (raise-continuable 17) 8)))))
""",
                "(#(30))" );
    }

    /**
     * https://www.scheme.com/tspl4/exceptions.html
     */
    @Test
    public void schemeCom_11_1_RaisingAndHandlingExceptions_3() throws Exception
    {
            expectError(
"""
            (list
              (vector
                (with-exception-handler
                  (lambda (x) (+ x 5))
                  (lambda () (+ (raise 17) 8)))))
""",
                Code.NOT_CONTINUABLE );
    }

    /**
     * https://www.scheme.com/tspl4/exceptions.html
     */
    @Test
    public void error_formatting() throws Exception
    {
        var t = makeTester();

        RuntimeX x;

        x = t.expectError(
                "(error donald 1 2 3)",
                Code.SYMBOL_NOT_DEFINED );
        assertEqualq(
                s("donald"),
                x.getArgument( 0 ) );

        x = t.expectError(
                "(error 'donald 1 2 3)",
                Code.TYPE_ERROR );
        assertEqualq(
                str(SchemeString.TYPE_NAME),
                x.getArgument( 0 ) );
        assertEqualq(
                str("symbol=donald"),
                x.getArgument( 1 ) );

        x = t.expectError(
                "(error \"donald\" 1 2 3)",
                Code.ERROR );
        assertEquals(
                "ERROR : tle-common : donald 1 2 3",
                x.getMessage() );

        x = t.expectError(
                "(error \"operation:EXPECTED_PROPER_LIST\" 1 2 3)",
                Code.EXPECTED_PROPER_LIST );
        assertEquals(
                "EXPECTED_PROPER_LIST : operation : EXPECTED_PROPER_LIST 1 2 3",
                x.getMessage() );
        x = t.expectError(
                "(error \"operation : EXPECTED_PROPER_LIST\" 1 2 3)",
                Code.EXPECTED_PROPER_LIST );
        assertEquals(
                "EXPECTED_PROPER_LIST : operation : EXPECTED_PROPER_LIST 1 2 3",
                x.getMessage() );

        x = t.expectError(
                "(error \"operation:EXPECTED_PROPER_LIST\" '(1 . 2))",
                Code.EXPECTED_PROPER_LIST );
        assertEqualq(
                parse("(1 . 2)"),
                x.getArgument(0) );
        assertEqualq(
                parse("((1 . 2))"),
                x.getIrritants() );
    }
}
