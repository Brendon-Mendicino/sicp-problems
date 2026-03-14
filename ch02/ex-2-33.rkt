#lang sicp

;; Exercise 2.33: Fill in the missing expressions to complete
;; the following deﬁnitions of some basic list-manipulation
;; operations as accumulations:
;; (define (map p sequence)
;;   (accumulate (lambda (x y) ⟨??⟩) nil sequence))
;; (define (append seq1 seq2)
;;   (accumulate cons ⟨??⟩ ⟨??⟩))
;; (define (length sequence)
;;   (accumulate ⟨??⟩ 0 sequence))


(define (accumulate op initial seq)
  (if (null? seq)
      initial
      (op (car seq) (accumulate op initial (cdr seq)))))

(define (map p sequence)
  (accumulate (lambda (x y) (cons (p x) y)) nil sequence))

(define (append seq1 seq2)
  (accumulate cons seq2 seq1))

(define (length sequence)
  (accumulate (lambda (_ b) (inc b)) 0 sequence))

(define (range start stop)
  (if (= start stop)
      (cons start nil)
      (cons start (range (inc start) stop))))

(display
 (map (lambda (x) (* x x)) (range 1 10))) ; (1 4 9 16 25 36 49 64 81 100)

(display
 (append (range 1 5) (range 6 10))) ; (1 2 3 4 5 6 7 8 9 10)

(display
 (length (range 1 10))) ; 10

