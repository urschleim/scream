;
; Scream @ https://github.com/urschleim/scream
;
; Copyright © 1998-2023 Michael G. Binz
;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; scream specific
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (scream:exec:textual:input operation port)
  (let
    (
      (port
        (cond
          ((null? port)
            (current-input-port))
          ((= 1 (length port))
            (scream:assert-type (car port) input-port? scream:type:input-port) )
          (else
            (scream:error:wrong-number-of-arguments 1 (length port)))))
      (operation
        (scream:assert-type operation string? scream:type:symbol))
    )
    (if (not (textual-port? port))
      (error "EXPECTED_TEXTUAL_PORT" port)
      (scream:eval
        (quasiquote ((object port) ((unquote operation))))
      )
    ) ; if
  ) ; let
)

(define (scream:exec:with:textual:input::port operation port)
  (let
    (
      (port
        (cond
          ((null? port)
            (current-input-port))
          ((= 1 (length port))
            (scream:assert-type (car port) input-port? scream:type:input-port) )
          (else
            (scream:error:wrong-number-of-arguments 1 (length port)))))
      (operation
        (scream:assert-type operation procedure? scream:type:procedure))
    )
    (if (not (textual-port? port))
      (error "EXPECTED_TEXTUAL_PORT" port)
      (operation port)
    ) ; if
  ) ; let
)

(define (scream:exec:with:binary:input::port operation port)
  (let
    (
      (port
        (cond
          ((null? port)
            (current-input-port))
          ((= 1 (length port))
            (scream:assert-type (car port) input-port? scream:type:input-port) )
          (else
            (scream:error:wrong-number-of-arguments 1 (length port)))))
      (operation
        (scream:assert-type operation procedure? scream:type:procedure))
    )
    (if (not (binary-port? port))
      (error "EXPECTED_BINARY_PORT" port)
      (operation port)
    ) ; if
  ) ; let
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; scream:datum-pending? procedure
;;
;; #t if a further datum is already buffered and read can therefore not block.
;; Trailing whitespace is ignored.
(define (scream:datum-pending? . port)
  (scream:exec:textual:input "datumPending" port))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; r7rs 6.13.2 Input p57
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read library procedure
;;
(define (read . port)
  (scream:exec:textual:input "read" port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-char procedure
;;
(define (read-char . port)
  (scream:exec:textual:input "readCharacter" port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; peek-char procedure
;;
(define (peek-char . port)
  (scream:exec:textual:input "peekCharacter" port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-line procedure
;;
(define (read-line . port)
  (scream:exec:with:textual:input::port 
    (lambda (port) 
      ((object port) ("readLine")))
    port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; eof-object? procedure
;;
(define (eof-object? obj)
  (eq? (eof-object) obj))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; eof-object procedure
;;
(define eof-object
  (let
    (
      (cached ((make-object "de.michab.scream.fcos.Port") "EOF"))
    )
    (lambda () cached)
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; char-ready? procedure
;;
(define (char-ready? . port)
  (scream:exec:textual:input "charReady" port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-string procedure
;;
(define (read-string k . port)
  (scream:exec:with:textual:input::port 
    (lambda (port) 
      ((object port) ("readString:int" k)))
    port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-u8 procedure
;;
(define (read-u8 . port)
  (scream:exec:with:binary:input::port 
    (lambda (port) 
      ((object port) ("readByte")))
    port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; peek-u8 procedure
;;
(define (peek-u8 . port)
  (scream:exec:with:binary:input::port 
    (lambda (port) 
      ((object port) ("peekByte")))
    port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; u8-ready? procedure
;;
(define (u8-ready? . port)
  (scream:exec:with:binary:input::port 
    (lambda (port) 
      ((object port) ("byteReady")))
    port))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-bytevector procedure
;; #109
(define (read-bytevector k . port)
  (scream:error:not-implemented "(read-bytevector)"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; read-bytevector! procedure
;; #109
(define (read-bytevector! bytevector port start end)
  (scream:error:not-implemented "(read-bytevector!)"))
