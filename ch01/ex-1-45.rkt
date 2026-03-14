#lang sicp

(define (repeated f n)
  (define (iter i result)
    (if (> i n)
        result
        (iter (inc i) (f result))))
  (if (<= n 0)
      (error "repeated: n shoud be greater than 0")
      (lambda (x) (iter 2 (f x)))))

(define tolerance 0.00001)
(define (fixed-point f first-guess)
  (define (close-enough? v1 v2)
    (< (abs (- v1 v2))
       tolerance))
  (define (try guess)
    (let ((next (f guess)))
      (if (close-enough? guess next)
          next
          (try next))))
  (try first-guess))

(define (average . xs)
  (/ (apply + xs)
     (length xs)))

(define (average-damp f)
  (lambda (x) (average x (f x))))

(define (square x) (* x x))

(define (pow x n)
  (cond ((= n 0) 1)
        ((odd? n) (* x (pow x (dec n))))
        (else (square (pow x (/ n 2))))))

(define (ilog2 n)
  (define (iter n k)
    (if (< n 2)
        k
        (iter (/ n 2) (+ k 1))))
  (iter n 0))

; y |-> x/y^n-1
(define (n-th-root n x)
  (fixed-point
   ((repeated average-damp (max (ilog2 n) 1)) (lambda (y) (/ x (pow y (dec n)))))
   1.0))

(define (iter i stop)
  (cond ((> i stop) '())
        (else
         (display i)
         (display "@")
         (display (pow 2 i))
         (display " : ")
         (display (n-th-root i (pow 2 i)))
         (newline)
         (iter (inc i) stop))))

(iter 1 300)

