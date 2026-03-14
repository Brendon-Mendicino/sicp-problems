#lang sicp


(define (reverse! x)
  (define (loop x y)
    (if (null? x)
        y
        (let ((temp (cdr x)))
          (set-cdr! x y)
          (loop temp x))))
  (loop x '()))


(define w '(a b c d))
(define v (reverse! w))

(display w) ; (a)
(display v) ; (d c b a)
