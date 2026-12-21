(define (run prog pc f)
  (define (loop pc steps)
    (cond ((or (< pc 0) (>= pc (vector-length prog))) steps)
          (else
            (let ((offset (vector-ref prog pc)))
              (vector-set! prog pc (f offset))
              (loop (+ pc offset) (+ steps 1))))))
  (loop pc 0))

(define (jump-part-1 offset)
  (+ offset 1))

(define (jump-part-2 offset)
  (if (>= offset 3)
      (- offset 1)
      (+ offset 1)))

(define (vector-copy vec)
  (list->vector (vector->list vec)))

(display (run #(0 3 0 1 -3) 0 jump-part-1))
(newline)
(load "input.scm")
(display (run (vector-copy input) 0 jump-part-1))
(newline)
(display (run #(0 3 0 1 -3) 0 jump-part-2))
(newline)
(display (run (vector-copy input) 0 jump-part-2))
(newline)
