#lang sicp

;; Exercise 2.40: Deﬁne a procedure unique-pairs that, given
;; an integer n, generates the sequence of pairs (i, j) with 1 ≤
;; j < i ≤ n. Use unique-pairs to simplify the deﬁnition of
;; prime-sum-pairs given above.


(define (range start stop)
  (if (> start stop)
      nil
      (cons start (range (inc start) stop))))

(define (accumulate op initial seq)
  (if (null? seq)
      initial
      (op (car seq) (accumulate op initial (cdr seq)))))

(define (flatmap f seq)
  (accumulate append nil (map f seq)))

(define (unique-pairs n)
  (flatmap (lambda (i)
             (map (lambda (j) (list i j))
                  (range 1 (dec i))))
           (range 1 n)))

(display (unique-pairs 5)) ; ((2 1) (3 1) (3 2) (4 1) (4 2) (4 3) (5 1) (5 2) (5 3) (5 4))

