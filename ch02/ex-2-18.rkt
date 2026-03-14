#lang sicp

;; Exercise 2.18: Define a procedure reverse that takes a list
;; as argument and returns a list of the same elements in re-
;; verse order:

(define (reverse l)
  (define (iter left acc)
    (if (null? left)
        acc
        (iter (cdr left) (cons (car left) acc))))
  (iter l nil))


(display (reverse (list 1 4 9 16 25))) ; (25 16 9 4 1)









