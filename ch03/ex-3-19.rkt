#lang sicp

(define (any-null? . nulls)
  (cond ((null? nulls) #f)
        ((null? (car nulls)) #t)
        (else (apply any-null? (cdr nulls)))))

(define (last-pair seq)
  (if (null? (cdr seq))
      seq
      (last-pair (cdr seq))))

(define (make-cycle seq)
  (set-cdr! (last-pair seq) seq)
  seq)

(define (contains? item l)
  (cond ((null? l) #f)
        ((eq? item (car l)) #t)
        (else (contains? item (cdr l)))))

(define (contains-cycle? seq)
  (define (cycle? l r)
    (cond ((eq? l r) #t)
          ((or (null? r) (null? (cdr r)) (null? (cddr r))) #f)
          (else (cycle? (cdr l) (cddr r)))))
  (cycle? seq (cdr seq)))


(define seq '(a b c d e))
(define cyc (make-cycle '(a b c d)))

(display seq)
(display cyc)

(contains-cycle? cyc)
(contains-cycle? seq)

