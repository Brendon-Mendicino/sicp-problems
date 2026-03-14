#lang sicp

(define (for-each f l)
  (cond ((null? l) nil)
        (else
         (f (car l))
         (for-each f (cdr l)))))

(for-each
 (lambda (x) (newline) (display x))
 (list 1 2 3 4 5 6))
