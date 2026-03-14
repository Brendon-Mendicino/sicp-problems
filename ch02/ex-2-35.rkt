#lang sicp

;; Exercise 2.35: Redeﬁne count-leaves from Section 2.2.2
;; as an accumulation:

(define (accumulate op initial seq)
  (if (null? seq)
      initial
      (op (car seq) (accumulate op initial (cdr seq)))))

(define (count-leaves t)
  (accumulate + 0 (map (lambda (x) (if (pair? x) (count-leaves x) 1)) t)))

(define t (list 1 2 (list 3 (list 4 5) (list 6)) 7 8))
(count-leaves t) ; 8
