#lang sicp

;; Exercise 2.27: Modify your reverse procedure of Exercise
;; 2.18 to produce a deep-reverse procedure that takes a list
;; as argument and returns as its value the list with its ele-
;; ments reversed and with all sublists deep-reversed as well.
;; For example,
;; (define x (list (list 1 2) (list 3 4)))
;; x
;; ((1 2) (3 4))
;; (reverse x)
;; ((3 4) (1 2))
;; (deep-reverse x)
;; ((4 3) (2 1))


(define (deep-reverse l)
  (define (rec l acc)
    (cond ((null? l) acc)
          ((not (pair? (car l))) (rec (cdr l) (cons (car l) acc)))
          (else (rec (cdr l) (cons (deep-reverse (car l)) acc)))))
  (rec l nil))

(define x (list (list 1 2) (list 3 4)))
(display (deep-reverse x))
