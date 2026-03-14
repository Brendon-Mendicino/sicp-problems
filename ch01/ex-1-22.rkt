#lang sicp

(define (square x) (* x x))

(define (find-divisor n test-divisor)
  (cond ((> (square test-divisor) n) n)
        ((divides? test-divisor n) test-divisor)
        (else (find-divisor n (+ test-divisor 1)))))
(define (divides? a b) (= (remainder b a) 0))

(define (smallest-divisor n) (find-divisor n 2))

(define (prime? n)
  (= n (smallest-divisor n)))

(define (start-prime-test? n start-time)
  (if (prime? n)
      (begin
        (newline)
        (display n)
        (report-prime (- (runtime) start-time))
        true)
      false
      )
  )

(define (report-prime elapsed-time)
  (display " *** ")
  (display elapsed-time))

; (start-prime-test? 11 (runtime))
;
; 11 *** 6

(define (search-for-primes-iter start stop counter)
  (cond
    ((= counter 3) true)
    ((even? start) (search-for-primes-iter (+ start 1) stop counter))
    ((< start stop)
     (if (start-prime-test? start (runtime))
         (search-for-primes-iter (+ start 2) stop (inc counter))
         (search-for-primes-iter (+ start 2) stop counter))
     )
    (else false)
    )
  )

(define (search-for-primes start stop)
  (let ((start-time (runtime)))
    (begin
      (search-for-primes-iter start stop 0)
      (newline)
      (display start)
      (display " - ")
      (display stop)
      (display " *** ")
      (display (- (runtime) start-time) )
      )
    )
  )

(search-for-primes 100 1000)
;
; 101 *** 13
; 103 *** 1
; 107 *** 1
; 100 - 1000 *** 28


(search-for-primes 1000 10000)
;
; 1009 *** 25
; 1013 *** 3
; 1019 *** 2
; 1000 - 10000 *** 56

(search-for-primes 10000 100000)
;
; 10007 *** 12
; 10009 *** 4
; 10037 *** 4
; 10000 - 100000 *** 44

(search-for-primes 100000 1000000)
;
; 100003 *** 23
; 100019 *** 12
; 100043 *** 16
; 100000 - 1000000 *** 104
;
(search-for-primes 1000000 10000000)
;
; 1000003 *** 77
; 1000033 *** 43
; 1000037 *** 61
; 1000000 - 10000000 *** 301
