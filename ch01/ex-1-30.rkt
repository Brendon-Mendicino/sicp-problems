#lang sicp


(define (sum f a next b)
  (define (iter a result)
    (if (<= a b)
        (iter (next a) (+ (f a) result))
        result))
  (iter a 0))

(sum identity 1 inc 10)

