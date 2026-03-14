#lang sicp

(define (repeated f n)
  (define (iter i result)
    (if (> i n)
        result
        (iter (inc i) (f result))))
  (if (<= n 0)
      (error "n shoud be greater than 0")
      (lambda (x) (iter 2 (f x)))))

(define (square x) (* x x))

((repeated square 2) 5)
