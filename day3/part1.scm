
; translation from python https://en.wikipedia.org/wiki/Integer_square_root
(define (exact-integer-sqrt-binary-search n L R)
  (if (= L (- R 1))
      L
      (let ((M (quotient (+ L R) 2)))
        (if (<= (* M M) n)
            (exact-integer-sqrt-binary-search n M R)
            (exact-integer-sqrt-binary-search n L M)))))

(define (exact-integer-sqrt n)
  (exact-integer-sqrt-binary-search n 0 (+ n 1)))


; idea comes from
; https://metacpan.org/pod/Math::PlanePath::SquareSpiral
; however, all formulas were created from scratch and 
; all calculations are done using integer math!
(define (dimension->n d)
  (+ (expt (- (* 2 d) 1) 2) 1))

(define (n->dimension n)
  (quotient (+ 1 (exact-integer-sqrt (- n 1))) 2))

(define (n->x.y n)
  (let*  ((d (n->dimension n))
          (n-base (dimension->n d))
          (n-offset (- n n-base)))
    (cond ((<= n (- (+ (* 2 d) n-base) 1)) (cons d (+ (- n-offset d) 1))) 
          ((<= n (- (+ (* 4 d) n-base) 1)) (cons (- (- n-offset -1 (* 3 d))) d))
          ((<= n (- (+ (* 6 d) n-base) 1)) (cons (- d) (- (- n-offset -1 (* 5 d)))))
          ((<= n (- (+ (* 8 d) n-base) 1)) (cons (- n-offset -1 (* 7 d)) (- d))))))

(define (manhattan-distance x.y)
  (let ((x (car x.y))
        (y (cdr x.y)))
    (+ (abs x) (abs y))))

(define (all-dirs x.y)
  (let ((x (car x.y))
        (y (cdr x.y)))
    (list (cons (+ x 1) y)
          (cons (+ x 1) (+ y 1))
          (cons (+ x 1) (- y 1))
          (cons x (+ y 1))
          (cons x (- y 1))
          (cons (- x 1) y)
          (cons (- x 1) (+ y 1))
          (cons (- x 1) (- y 1)))))

(define (make-value-lookup grid)
  (lambda (x.y)
    (let ((entry (assoc x.y grid)))
      (if entry (cdr entry) 0))))

(define (part-2 limit)
  (define (loop n grid)
    (let* ((x.y (n->x.y n))
           (sum (apply + (map (make-value-lookup grid) (all-dirs x.y)))))
      (if (> sum limit)
          sum
          (loop (+ n 1) (cons (cons x.y sum) grid)))))
  (loop 2 (list (cons (cons 0 0) 1))))

(display (map n->dimension '(1 2 9 10 25 26 49 50 81 82)))
(newline)
(display (map dimension->n '(0 1 2 3 4 5)))
(newline)
(display (map n->x.y '(2 3 4 5 6 7 8 9)))
(newline)
(display (map n->x.y '(50 53 57 61 65 69 73 77 81)))
(newline)
(display (manhattan-distance (n->x.y 1)))
(newline)
(display (manhattan-distance (n->x.y 12)))
(newline)
(display (manhattan-distance (n->x.y 23)))
(newline)
(display (manhattan-distance (n->x.y 1024)))
(newline)
(display (n->x.y 347991))
(newline)
(display (manhattan-distance (n->x.y 347991)))
(newline)
(display (part-2 347991))
(newline)
