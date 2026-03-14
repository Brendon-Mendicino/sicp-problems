#lang sicp

(define (range start stop)
  (if (> start stop)
      nil
      (cons start (range (inc start) stop))))

(define (accumulate op initial seq)
  (if (null? seq)
      initial
      (op (car seq) (accumulate op initial (cdr seq)))))

(define (filter pred? seq)
  (cond ((null? seq) nil)
        ((pred? (car seq)) (cons (car seq) (filter pred? (cdr seq))))
        (else (filter pred? (cdr seq)))))

(define (flatmap f seq)
  (accumulate append nil (map f seq)))

(define empty-board nil)

(define (p . args)
  (define (iter a)
    (if (null? a) '() (begin (display (car a)) (display " ") (iter (cdr a)))))
  (iter args)
  (newline))

(define (safe? first-row pos)
  (define (already-contained? row queen others)
    (if (null? others)
        true
        (let ((curr-queen (car others))
              (diag-dist (abs (- first-row row))))
          (let ((diag1 (- curr-queen diag-dist))
                (diag2 (+ curr-queen diag-dist)))
            (cond ((= queen curr-queen) false)
                  ((= queen diag1) false)
                  ((= queen diag2) false)
                  (else (already-contained? (dec row) queen (cdr others))))))))

  (already-contained? (dec first-row) (car pos) (cdr pos)))

(define (adjoin-position new-row _ rest-of-queens)
  (cons new-row rest-of-queens))

(define (queens board-size)
  (define (queen-cols k)
    (if (= k 0)
        (list empty-board)
        (filter
         (lambda (positions) (safe? k positions))
         (flatmap
          (lambda (rest-of-queens)
            (map (lambda (new-row)
                   (adjoin-position
                    new-row k rest-of-queens))
                 (range 1 board-size)))
          (queen-cols (- k 1))))))
  (queen-cols board-size))

(length (queens 8)) ; 92
(p (queens 8))


(define (l-eq? a b)
  (cond ((and (null? a) (null? b)) true)
        ((or (null? a) (null? b)) false)
        ((= (car a) (car b)) (l-eq? (cdr a) (cdr b)))
        (else false)))

;; This was shown in the example of the exercise
(display (filter (lambda (q) (l-eq? q (list 6 3 1 7 5 8 2 4))) (queens 8)))
