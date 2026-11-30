(import (srfi 1))

(define (valid? passphrase)
  (define (loop word lst)
    (cond ((null? lst) #t)
          ((memq word lst) #f)
          (else (loop (car lst) (cdr lst)))))
  (loop (car passphrase) (cdr passphrase)))

(load "input.scm")
(display (count valid? input))
(newline)
