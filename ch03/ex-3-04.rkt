#lang sicp

(define (call-the-cops) (error "Calling cops"))

(define (make-account balance passwd)
  (define incorrect-passwd 0)
  (define (withdraw amount)
    (if (>= balance amount)
        (begin (set! balance (- balance amount))
               balance)
        "Insufficient funds"))
  (define (deposit amount)
    (set! balance (+ balance amount))
    balance)
  (define (dispatch m)
    (cond ((eq? m 'withdraw) withdraw)
          ((eq? m 'deposit) deposit)
          (else (error "Unknown request: MAKE-ACCOUNT"
                       m))))
  (define (check-pass typed . args)
    (cond ((= incorrect-passwd 7)
           (call-the-cops))
          ((eq? typed passwd)
           (set! incorrect-passwd 0)
           (apply dispatch args))
          (else
           (set! incorrect-passwd (inc incorrect-passwd))
           (error "Incorrect password"))))

  check-pass)

(define acc (make-account 100 'secret-password))

((acc 'secret-password 'withdraw) 40) ; 20

((acc 'some-other-password 'deposit) 50)
; ; Incorrect password [,bt for context]
;
;

