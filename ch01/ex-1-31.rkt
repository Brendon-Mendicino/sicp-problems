#lang sicp


(define (prod f a next b)
  (define (iter a result)
    (if (<= a b)
        (iter (next a) (* (f a) result))
        result))
  (iter a 1))

(define (pi)
  (define (f n)
    (cond ((= n 1) (/ 2 3))
          ((odd? n) (/ (* (dec n) 2) (inc (* n 2))))
          (else (/ (* n 2) (inc (* (dec n) 2)))) ))
  (* 4 (prod f 1 inc 100)))

(pi)
