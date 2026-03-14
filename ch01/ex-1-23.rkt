#lang sicp

(define (square x) (* x x))

;; Enanched function, only test for even numbers
(define (find-divisor n test-divisor)
  (define (next n)
    (if (even? n) (+ n 1) (+ n 2)))

  (cond ((> (square test-divisor) n) n)
        ((divides? test-divisor n) test-divisor)
        (else (find-divisor n (next test-divisor)))))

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

(search-for-primes 1000 10000)

(search-for-primes 10000 100000)

(search-for-primes 100000 1000000)

(search-for-primes 1000000 10000000)
