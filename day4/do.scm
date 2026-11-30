(import (srfi 1)
	(srfi 95))

(define (valid? passphrase)
  (define (loop word lst)
    (cond ((null? lst) #t)
          ((memq word lst) #f)
          (else (loop (car lst) (cdr lst)))))
  (loop (car passphrase) (cdr passphrase)))

(define (sort-letters sym)
  (string->symbol (list->string (sort (string->list (symbol->string sym)) char<?))))

(define (valid-part-2? passphrase)
  (valid? (map sort-letters passphrase)))

(load "input.scm")
(display (count valid? input))
(newline)
(display (count valid-part-2? input))
(newline)
