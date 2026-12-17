/*
 * Scream @ https://github.com/urschleim/scream
 *
 * Copyright © 2023 Michael G. Binz
 */
package de.michab.scream.language;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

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
     * Errors raised by the system can be caught by a handler.
     */
    @Test
    public void primitiveErrorIsCatchable() throws Exception
    {
        expectFco(
"""
            (call/cc
              (lambda (k)
                (with-exception-handler
                  (lambda (e) (k 'caught))
                  (lambda () (+ 1 (car 1))))))
""",
              "caught" );
    }

    /**
     * Errors raised by {@code (error ...)} can be caught by a handler.
     * The handler receives the error as an object.
     */
    @Test
    public void errorIsCatchable() throws Exception
    {
        try ( var stdout = new Redirect( StdStream.out ) )
        {
            expectFco(
"""
            (call/cc
              (lambda (k)
                (with-exception-handler
                  (lambda (e) (display e) (k 'caught))
                  (lambda () (error "op: a: b" 1 2)))))
""",
              "caught" );

            assertEquals(
                    "ERROR : op : a: b 1 2",
                    stdout.content().get( 0 ) );
        }
    }

    /**
     * If the handler returns from a system error, the original error is
     * passed on to the outer handler.
     */
    @Test
    public void returningHandlerPassesOnOriginalError() throws Exception
    {
        expectFco(
"""
            (call/cc
              (lambda (k)
                (with-exception-handler
                  (lambda (e) (k 'outer))
                  (lambda ()
                    (with-exception-handler
                      (lambda (e) 'inner)
                      (lambda () (car 1)))))))
""",
              "outer" );

        expectError(
"""
            (with-exception-handler
              (lambda (e) 'ignored)
              (lambda () (car 1)))
""",
              Code.TYPE_ERROR );
    }

    /**
     * Raising a caught error object again passes on the original error.
     */
    @Test
    public void raiseErrorObject() throws Exception
    {
        expectError(
"""
            (with-exception-handler
              (lambda (e) (raise e))
              (lambda () (car 1)))
""",
              Code.TYPE_ERROR );
    }

    /**
     * An error in an evaluation does not terminate a repl-like loop.
     */
    @Test
    public void replSurvivesErrors() throws Exception
    {
        expectFco(
"""
            (define (try expr)
              (call/cc
                (lambda (k)
                  (with-exception-handler
                    (lambda (e) (k 'failed))
                    (lambda () (eval expr (interaction-environment)))))))
            (define (repl exprs)
              (if (null? exprs)
                  '()
                  (cons (try (car exprs)) (repl (cdr exprs)))))
            (repl '((+ 1 2) (car 1) undefined-symbol (error "x") 7))
""",
              "(3 failed failed failed 7)" );
    }

    /**
     * An uncaught raise of an arbitrary object produces a printable error.
     */
    @Test
    public void uncaughtRaiseHasMessage() throws Exception
    {
        var x = makeTester().expectError(
                "(raise 'oops)",
                Code.RAISE );

        assertTrue( x.getMessage().contains( "oops" ) );
    }

    /**
     * r7rs 6.11 p54
     */
    @Test
    public void errorObjectAccessors() throws Exception
    {
        expectFco(
"""
            (define (catch thunk)
              (call/cc
                (lambda (k)
                  (with-exception-handler
                    (lambda (e) (k e))
                    thunk))))
            (define e (catch (lambda () (error "op: message" 1 "two"))))
            (list
              (error-object? e)
              (error-object? 'oops)
              (error-object-message e)
              (error-object-irritants e)
              (file-error? e)
              (read-error? e)
              (file-error? 'oops))
""",
              "(#t #f \"message\" (1 \"two\") #f #f #f)" );
    }

    @Test
    public void errorObjectAccessors_wrongType() throws Exception
    {
        expectError( "(error-object-message 'oops)", Code.TYPE_ERROR );
        expectError( "(error-object-irritants 1)", Code.TYPE_ERROR );
    }

    @Test
    public void fileAndReadError() throws Exception
    {
        expectFco(
"""
            (define (catch thunk)
              (call/cc
                (lambda (k)
                  (with-exception-handler
                    (lambda (e) (k e))
                    thunk))))
            (list
              (read-error? (catch (lambda () (read (open-input-string ")")))))
              (file-error? (catch (lambda () (open-input-file "/does/not/exist.txt")))))
""",
              "(#t #t)" );
    }

    @Test
    public void guard() throws Exception
    {
        expectFco(
"""
            (define local 10)
            (list
              (guard (e (#t 'caught)) (car 1))
              (guard (e ((symbol? e) (list 'symbol e))) (raise 'oops))
              (guard (e ((string? e) 'string) (else (+ local 1))) (raise 42))
              (guard (e ((error-object? e) (error-object-message e)))
                (error "op: msg" 1))
              (guard (e (#t 'unused)) (+ local 5)))
""",
              "(caught (symbol oops) 11 \"msg\" 15)" );
    }

    /**
     * If no clause matches the condition is raised again.
     */
    @Test
    public void guardReraise() throws Exception
    {
        expectFco(
"""
            (guard (outer (#t (list 'outer (error-object? outer))))
              (guard (inner ((string? inner) 'string))
                (car 1)))
""",
              "(outer #t)" );

        expectError(
"""
            (guard (e ((string? e) 'string))
              (car 1))
""",
              Code.TYPE_ERROR );
    }

    /**
     * The clauses of a guard are evaluated after leaving the guard body,
     * so a repl loop can be continued from a clause.
     */
    @Test
    public void guardInLoop() throws Exception
    {
        expectFco(
"""
            (define (loop exprs result)
              (if (null? exprs)
                  (reverse result)
                  (guard (e (#t (loop (cdr exprs) (cons 'failed result))))
                    (loop (cdr exprs)
                          (cons (eval (car exprs) (interaction-environment))
                                result)))))
            (loop '((+ 1 2) (car 1) undefined-symbol 7) '())
""",
              "(3 failed failed 7)" );
    }

    /**
     * r7rs 6.10 p53
     */
    @Test
    public void dynamicWind_reentry() throws Exception
    {
        expectFco(
"""
            (let ((path '())
                  (c #f))
              (let ((add (lambda (s) (set! path (cons s path)))))
                (dynamic-wind
                  (lambda () (add 'connect))
                  (lambda () (add (call/cc (lambda (c0) (set! c c0) 'talk1))))
                  (lambda () (add 'disconnect)))
                (if (< (length path) 4)
                    (c 'talk2)
                    (reverse path))))
""",
              "(connect talk1 disconnect connect talk2 disconnect)" );
    }

    @Test
    public void dynamicWind_normalExitReturnsThunkValue() throws Exception
    {
        expectFco(
"""
            (define log '())
            (define result
              (dynamic-wind
                (lambda () (set! log (cons 'before log)))
                (lambda () 42)
                (lambda () (set! log (cons 'after log)))))
            (list result (reverse log))
""",
              "(42 (before after))" );
    }

    @Test
    public void dynamicWind_nestedEscapeRunsAfterThunksInnerFirst() throws Exception
    {
        expectFco(
"""
            (define log '())
            (define (note s) (set! log (cons s log)))
            (call/cc
              (lambda (k)
                (dynamic-wind
                  (lambda () (note 'in1))
                  (lambda ()
                    (dynamic-wind
                      (lambda () (note 'in2))
                      (lambda () (k 'escaped))
                      (lambda () (note 'out2))))
                  (lambda () (note 'out1)))))
            (reverse log)
""",
              "(in1 in2 out2 out1)" );
    }

    /**
     * An error caught by guard leaves the dynamic extent.
     */
    @Test
    public void dynamicWind_guard() throws Exception
    {
        expectFco(
"""
            (define log '())
            (define (note s) (set! log (cons s log)))
            (define result
              (guard (e (#t (note 'handled) 'recovered))
                (dynamic-wind
                  (lambda () (note 'before))
                  (lambda () (car 1))
                  (lambda () (note 'after)))))
            (list result (reverse log))
""",
              "(recovered (before after handled))" );
    }

    /**
     * A handler runs inside the dynamic extent of the raise.
     */
    @Test
    public void dynamicWind_handlerRunsInsideExtent() throws Exception
    {
        expectFco(
"""
            (define log '())
            (define (note s) (set! log (cons s log)))
            (with-exception-handler
              (lambda (e) (note 'handler) 1)
              (lambda ()
                (dynamic-wind
                  (lambda () (note 'before))
                  (lambda () (raise-continuable 'oops))
                  (lambda () (note 'after)))))
            (reverse log)
""",
              "(before handler after)" );
    }

    /**
     * A repl that survives errors.
     */
    @Test
    public void repl() throws Exception
    {
        try ( var stdout = new Redirect( StdStream.out ) )
        {
            expectFco(
"""
            (define (report-error e)
              (display "Error: ")
              (if (error-object? e)
                  (display e)
                  (begin (display "uncaught object: ") (write e)))
              (newline))

            (define (internal-error? e)
              (and (error-object? e)
                   (equal? (error-object-message e) "INTERNAL_ERROR")))

            ;; Reports e.  Returns #t if the repl may continue.  Only after an
            ;; internal error the user is asked.
            (define (survive? e in)
              (report-error e)
              (or (not (internal-error? e))
                  (begin
                    (display "Internal error. Continue? (y/n) ")
                    (flush-output-port (current-output-port))
                    (eq? 'y (read in)))))

            ;; Returns (ok value) or (error condition).
            (define (try thunk)
              (guard (e (#t (list 'error e)))
                (list 'ok (thunk))))

            (define (repl . args)
              (let ((in (if (null? args) (current-input-port) (car args))))

                (define (stop message)
                  (display message)
                  (newline))

                (define (loop)
                  (display "scheme> ")
                  (flush-output-port (current-output-port))

                  (let ((read-result (try (lambda () (read in)))))
                    (if (eq? 'error (car read-result))
                        (if (survive? (cadr read-result) in)
                            (loop)
                            (stop "REPL terminated."))
                        (let ((input (cadr read-result)))
                          (cond
                            ;; Exit cleanly on EOF.
                            ((eof-object? input)
                             (newline)
                             (stop "Exiting REPL."))

                            ((or (eq? input 'exit) (eq? input 'quit))
                             (stop "Goodbye!"))

                            (else
                             (let ((eval-result
                                    (try
                                      (lambda ()
                                        (eval input (interaction-environment))))))
                               (cond
                                 ((eq? 'ok (car eval-result))
                                  (write (cadr eval-result))
                                  (newline)
                                  (loop))
                                 ((survive? (cadr eval-result) in)
                                  (loop))
                                 (else
                                  (stop "REPL terminated."))))))))))

                (loop)))

            (repl (open-input-string "(+ 1 2) (car 1) undefined-symbol (error \\"op: failed\\" 1) (raise 'oops) 42 exit"))
""",
              "()" );

            var all = String.join( "\n", stdout.content() );

            // The messages are localized, so only the structure is checked.
            assertTrue( all.contains( "scheme> 3" ) );
            assertEquals(
                    4,
                    all.lines().filter( l -> l.contains( "Error: " ) ).count() );
            assertTrue( all.contains( "Error: uncaught object: oops" ) );
            assertTrue( all.contains( "scheme> 42" ) );
            assertTrue( all.contains( "Goodbye!" ) );
        }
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
