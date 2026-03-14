#lang sicp

(define (kar l)
  (if (pair? l)
      (car l)
      '()))

(define (call-the-cops) (error "Calling cops"))

(define (make-base-account balance)
  (define (withdraw amount)
    (if (>= balance amount)
        (begin (set! balance (- balance amount))
               balance)
        "Insufficient funds"))
  (define (deposit amount)
    (set! balance (+ balance amount))
    balance)
  (define (get)
    balance)
  (define (dispatch m)
    (cond ((eq? m 'withdraw) withdraw)
          ((eq? m 'deposit) deposit)
          ((eq? m 'get) get)
          (else (error "Unknown request: MAKE-BASE-ACCOUNT"
                       m))))
  dispatch)

(define (make-passwd-account account passwd)
  (define incorrect-passwd 0)
  (define (check-pass typed . args)
    (cond ((= incorrect-passwd 7) (call-the-cops))
          ((eq? typed passwd) (set! incorrect-passwd 0)
                              (if (eq? (kar args) 'get-account)
                                  account
                                  (apply account args)))
          (else (set! incorrect-passwd (inc incorrect-passwd))
                (error "Incorrect password"))))
  check-pass)

(define (make-account balance passwd)
  (make-passwd-account (make-base-account balance) passwd))

(define (make-joint old-acc old-pass new-pass)
  (make-passwd-account (old-acc old-pass 'get-account) new-pass))


(define paul-acc (make-account 100 'paul))
((paul-acc 'paul 'withdraw) 20) ; 80

(define john-acc (make-joint paul-acc 'paul 'john))
((john-acc 'john 'get)) ; 80
((john-acc 'john 'withdraw) 20) ; 60

((paul-acc 'paul 'get)) ; 60
