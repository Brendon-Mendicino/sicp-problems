#lang sicp

(define (cont-frac n d k)
  (define (iter i result)
    (if (= i 0)
        result
        (iter (dec i) (/ (n i) (+ (d i) result))) ))
  (iter k 0))

(define (euler-expansion k)
  (let ((n (lambda (_) 1.0))
        (d (lambda (i) (if (= (remainder (inc i) 3) 0)
                           (* (/ (inc i) 3) 2)
                           1))))
    (+ 2 (cont-frac n d k))))

(euler-expansion 20) ; 2.718281828459045

