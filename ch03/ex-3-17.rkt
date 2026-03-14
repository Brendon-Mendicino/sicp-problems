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

(define (count-pairs l)
  (let ((seen '()))
    (define (count l)
      (cond ((not (pair? l)) 0)
            ((contains? l seen) 0)
            (else (set! seen (append seen (list l)))
                  (+ 1 (count (car l)) (count (cdr l))))))
    (count l)))


(define seq '(a b c d e))
(define cyc (make-cycle seq))

(display cyc)

(count-pairs cyc)

