#lang sicp

;; Exercise 2.36: e procedure accumulate-n is similar to
;; accumulate except that it takes as its third argument a se-
;; quence of sequences, which are all assumed to have the
;; same number of elements. It applies the designated accu-
;; mulation procedure to combine all the ﬁrst elements of the
;; sequences, all the second elements of the sequences, and so
;; on, and returns a sequence of the results. For instance, if s
;; is a sequence containing four sequences, ((1 2 3) (4 5 6)
;; (7 8 9) (10 11 12)), then the value of (accumulate-n +
;; 0 s) should be the sequence (22 26 30). Fill in the missing
;; expressions in the following deﬁnition of accumulate-n:

(define (accumulate op initial seq)
  (if (null? seq)
      initial
      (op (car seq) (accumulate op initial (cdr seq)))))

(define (accumulate-n op init seqs)
  (if (null? (car seqs))
      nil
      (cons (accumulate op init (map car seqs))
            (accumulate-n op init (map cdr seqs)))))

(define s '((1 2 3) (4 5 6) (7 8 9) (10 11 12)))

(display (accumulate-n + 0 s)) ; (22 26 30)
