#lang sicp

(define f
  (let ((executed 0))
    (lambda (x)
      (if (eq? executed 1)
          0
          (begin (set! executed 1)
                 x)))))

(+ (f 0) (f 1))
