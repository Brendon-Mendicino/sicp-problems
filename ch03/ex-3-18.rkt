#lang sicp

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

(define (contains-cycle? l)
  (let ((seen '()))
    (define (cycle? l)
      (cond ((not (pair? l)) #f)
            ((contains? l seen) #t)
            (else (set! seen (append seen (list l)))
                  (or (cycle? (car l)) (cycle? (cdr l))))))
    (cycle? l)))


(define seq '(a b c d e))
(define cyc (make-cycle '(a b c d)))

(display seq)
(display cyc)

(contains-cycle? cyc)
(contains-cycle? seq)

