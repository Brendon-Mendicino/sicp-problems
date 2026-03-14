#lang sicp

(define (gcd n r)
  (if (= r 0)
      (abs n)
      (gcd r (remainder n r))))

(define (make-rat n d)
  (let ((g (gcd n d)))
    (cond ((and (negative? n) (negative? d)) (cons (/ (- n) g) (/ (- d) g)))
          ((or (negative? n) (negative? d)) (cons (/ (- (abs n)) g) (/ (abs d) g)))
          (else (cons (/ n g) (/ d g))))))

(define (numer x) (car x))
(define (denom x) (cdr x))

(define (print-rat x)
  (newline)
  (display (numer x))
  (display "/")
  (display (denom x)))

(print-rat (make-rat -1 2))
