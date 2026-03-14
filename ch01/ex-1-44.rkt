#lang sicp

(define (repeated f n)
  (define (iter i result)
    (if (> i n)
        result
        (iter (inc i) (f result))))
  (if (<= n 0)
      (error "n shoud be greater than 0")
      (lambda (x) (iter 2 (f x)))))

(define dx 0.1)

(define (avg f)
  (lambda (x) (/ (+ (f (- x dx)) (f x) (f (+ x dx))) 3)))

(define (n-fold-smooth f n)
  ((repeated avg n) f))

(define (step x) (if (< x 0) 0 1))

((n-fold-smooth step 3) 0)
; 17/27
((n-fold-smooth step 3) 0.1)
; 23/27

((avg (avg (avg step))) 0)
; 17/27
((avg (avg (avg step))) 0.1)
; 23/27
