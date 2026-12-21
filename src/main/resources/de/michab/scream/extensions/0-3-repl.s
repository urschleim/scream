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
           (else err))
     (read inport)
    )
  )

  ; Again returns an error-object on failure, otherwise
  ; the evaluated result.
  (define (safe-eval input)
    (guard (err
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
  )
  (define (print-result result)
    (display "=> " outport)
    (display result outport)
  )

  ; Compute the overhead of the port-based evaluation.
  (define const-overhead
    (let*
      (
        (input-string (open-input-string "'()"))
        (thunk-count-start (scream:thunk-count))
        (ignored (safe-eval input-string))
        (thunk-count-end (scream:thunk-count))
      )

      (close-port input-string)
      (- thunk-count-end thunk-count-start)
    )
  )

  (define (loop)

    ; Only prompt if the next read can block.
    (if (not (scream:datum-pending? inport))
      (begin
        (display "scream> " outport)
        (flush-output-port outport)
      )
    )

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
          (let* (
              (start-thunk-count (scream:thunk-count))
              (result (safe-eval sexpr))
              ; The overhead is removed to get the net thunk count.
              (end-thunk-count (- (scream:thunk-count) start-thunk-count const-overhead))
            )
            (display "thunk-count:" outport)
            (display end-thunk-count outport)
            (display " \n" outport)
            ((if (error-object? result) print-error print-result) result)
            (newline outport)
          )
          (loop)
        )
      )
    )
  )

  (display "Welcome to " outport)
  (display engine-name outport)
  (newline outport)

  ; Let the games begin ...
  (loop)
)
