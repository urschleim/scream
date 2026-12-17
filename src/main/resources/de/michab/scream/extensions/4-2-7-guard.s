;
; Scream @ https://github.com/urschleim/scream
;
; Copyright © 2026 Michael G. Binz
;

#|
 | (guard (<variable> <clause> ...) <body>) exception handling, r7rs 4.2.7 p20
 |
 | The clauses are evaluated after leaving the dynamic extent of the guard
 | body.  If no clause matches and there is no else clause, the condition is
 | raised again from the guard expression.  Note that in contrast to r7rs the
 | re-raise is not continuable.
 |#
(%syntax (guard spec . body)
  (define variable (car spec))
  (define clauses (cdr spec))

  (define (ends-with-else? clauses)
    (cond
      ((null? clauses) #f)
      ((null? (cdr clauses))
        (and (pair? (car clauses)) (eq? 'else (caar clauses))))
      (else
        (ends-with-else? (cdr clauses)))))

  (scream:eval
    `((call-with-current-continuation
        (lambda (scream:guard-k)
          (with-exception-handler
            (lambda (scream:guard-condition)
              (scream:guard-k
                (lambda ()
                  (let ((,variable scream:guard-condition))
                    (cond
                      ,@clauses
                      ,@(if (ends-with-else? clauses)
                          '()
                          (list
                            (list 'else
                              (list 'raise 'scream:guard-condition)))))))))
            (lambda ()
              (let ((scream:guard-result ((lambda () ,@body))))
                (lambda () scream:guard-result)))))))))
