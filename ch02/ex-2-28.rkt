#lang sicp

;; Exercise 2.28: Write a procedure fringe that takes as argu-
;; ment a tree (represented as a list) and returns a list whose
;; elements are all the leaves of the tree arranged in le-to-
;; right order. For example,
;; (define x (list (list 1 2) (list 3 4)))
;; (fringe x)
;; (1 2 3 4)
;; (fringe (list x x))
;; (1 2 3 4 1 2 3 4)

(define (fringe t)
  (cond ((null? t) '())
        ((pair? (car t)) (append (fringe (car t)) (fringe (cdr t))))
        (else (cons (car t) (fringe (cdr t))))))

(define x (list (list 1 2) (list 3 4)))
(display (fringe x)) ; (1 2 3 4)
(display (fringe (list x x))) ; (1 2 3 4 1 2 3 4)
