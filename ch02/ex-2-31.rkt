#lang sicp

(define (tree-map f tree)
  (map (lambda (t)
         (if (pair? t)
             (tree-map f t)
             (f t)))
       tree))

(define (square x) (* x x))
(define (square-tree tree) (tree-map square tree))

(display (square-tree
          (list 1
                (list 2 (list 3 4) 5)
                (list 6 7)))) ; (1 (4 (9 16) 25) (36 49))
