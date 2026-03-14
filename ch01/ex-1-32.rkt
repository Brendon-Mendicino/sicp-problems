#lang sicp

(define (accumulator combiner null-value term a next b)
  (define (iter a prev)
    (if (<= a b)
        (iter (next a) (combiner prev (term a)))
        prev))
  (iter a null-value))

(define (sum term a next b)
  (define (add p n) (+ p n))
  (accumulator add 0 term a next b))

(define (prod term a next b)
  (define (mul p n) (* p n))
  (accumulator mul 1 term a next b))

(sum identity 1 inc 10) ; 55

(prod identity 1 inc 6) ; 720
