;
; Scream @ https://github.com/urschleim/scream
;
; Copyright © 2026 Michael G. Binz
;

#|
 | (scream:repl)
 |
 | The read-eval-print-loop used when scream is connected to a terminal.
 |#
(define (scream:repl inport outport engine-name)

  ; On error this returns an error-object, otherwise
  ; the read s-expression.
  (define (safe-read)
    (guard (err
           ((error-object? err) err)
           (else err))
     (read inport)
    )
  )

  ; Again returns an error-object on failure, otherwise
  ; the evaluated result.
  (define (safe-eval input)
    (guard (err
           ((error-object? err) err)
           (else err))
      (eval input (interaction-environment))
    )
  )

  (define (leave)
    (display "Bye, bye und auf Wiedersehen ..." outport)
    (newline outport)
  )

  (define (print-error error)
    (display "error: " outport)
    (display error outport)
    (newline)
  )
  (define (print-result result)
    (display "=> " outport)
    (display result outport)
    (newline)
  )

  (define (loop)

    (display "scream> " outport)
    (flush-output-port outport)

    (let ((sexpr (safe-read)))
      (cond
        ; Exit on EOF (Ctrl+D in terminal).
        ((eof-object? sexpr)
          (leave)
        )

        ; Handle the error.
        ((error-object? sexpr)
          (print-error sexpr)
          (loop)
        )

        ; Allow typing 'exit' or 'quit' to stop the loop
        ((or (eq? sexpr 'exit) (eq? sexpr 'quit))
          (leave)
        )

        (else
          (let ((result (safe-eval sexpr)))
            ((if (error-object? result) print-error print-result) result)
          )
          (loop)
        )
      )
    )
  )

  (display "Welcome to ")
  (display engine-name)
  (newline)

  ; Let the games begin ...
  (loop)
)
