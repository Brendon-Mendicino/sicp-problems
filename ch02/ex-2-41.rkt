#lang sicp

;; Exercise 2.41: Write a procedure to ﬁnd all ordered triples
;; of distinct positive integers i, j, and k less than or equal to
;; a given integer n that sum to a given integer s.

(define (range start stop)
  (if (> start stop)
      nil
      (cons start (range (inc start) stop))))

(define (accumulate op initial seq)
  (if (null? seq)
      initial
      (op (car seq) (accumulate op initial (cdr seq)))))

(define (filter pred? seq)
  (cond ((null? seq) nil)
        ((pred? (car seq)) (cons (car seq) (filter pred? (cdr seq))))
        (else (filter pred? (cdr seq)))))

(define (flatmap f seq)
  (accumulate append nil (map f seq)))

(define (k-tuple k n)
  (if (= k 0)
      (list nil)
      (flatmap (lambda (i)
                 (map (lambda (prev) (cons i prev))
                      (k-tuple (dec k) (dec i))))
               (range 1 n))))

(display (k-tuple 3 5))

(define (sum seq)
  (accumulate + 0 seq))

(define (eq-trip s n)
  (filter (lambda (x) (= (sum x) s)) (k-tuple 3 n)))


(display (eq-trip 10 15))

