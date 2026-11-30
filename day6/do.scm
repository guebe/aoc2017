(import (srfi 1))

(define (distribute-once banks)
  (let* ((max-value (apply max banks))
         (len (length banks))
         (i (list-index (lambda (x) (= x max-value)) banks))
         (q (quotient max-value len))
         (r (remainder max-value len))
         (r-lst (append (make-list r (+ q 1)) (make-list (- len r 1) q) (list (- q max-value))))
         (shuffle (- len 1 i))
         (r-lst-shuf (append (drop r-lst shuffle) (take r-lst shuffle))))
    (map + banks r-lst-shuf)))

(define (distribute banks)
  (define (loop banks cycle seen)
    (if (member banks seen)
        cycle
        (loop (distribute-once banks) (+ cycle 1) (cons banks seen))))
  (loop banks 0 '()))

(display (distribute '(0 2 7 0)))
(newline)
(display (distribute '(14 0 15 12 11 11 3 5 1 6 8 4 9 1 8 4)))
(newline)
