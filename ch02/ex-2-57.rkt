#lang sicp

(define (pow x n)
  (define (square x) (* x x))
  (cond ((= n 0) 1)
        ((odd? n) (* x (pow x (dec n))))
        (else (square (pow x (/ n 2))))))

(define (=number? exp num) (and (number? exp) (= exp num)))

(define (variable? x) (symbol? x))

(define (same-variable? v1 v2)
  (and (variable? v1) (variable? v2) (eq? v1 v2)))

(define (sum? x) (and (pair? x) (eq? (car x) '+)))

(define (addend s) (cadr s))

(define (augend s)
  (cond ((> (length s) 3) (cons '+ (cddr s)))
        (else (caddr s))))

(define (product? x) (and (pair? x) (eq? (car x) '*)))

(define (multiplier p) (cadr p))

(define (multiplicand p)
  (cond ((> (length p) 3) (cons '* (cddr p)))
        (else (caddr p))))

(define (pow? x) (and (pair? x) (eq? (car x) '**)))

(define (base x) (cadr x))

(define (expo x) (caddr x))


(define (make-sum a1 a2)
  (cond ((=number? a1 0) a2)
        ((=number? a2 0) a1)
        ((and (number? a1) (number? a2))
         (+ a1 a2))
        (else (list '+ a1 a2))))

(define (make-product m1 m2)
  (cond ((or (=number? m1 0) (=number? m2 0)) 0)
        ((=number? m1 1) m2)
        ((=number? m2 1) m1)
        ((and (number? m1) (number? m2)) (* m1 m2))
        (else (list '* m1 m2))))

(define (make-pow b e)
  (cond ((=number? e 0) 1)
        ((=number? b 0) 0)
        ((=number? e 1) b)
        ((=number? b 1) 1)
        ((and (number? b) (number? e)) (pow b e))
        (else (list '** b e))))

(define (deriv exp var)
  (cond ((number? exp) 0)
        ((variable? exp) (if (same-variable? exp var) 1 0))
        ((sum? exp) (make-sum (deriv (addend exp) var)
                              (deriv (augend exp) var)))
        ((product? exp)
         (make-sum
          (make-product (multiplier exp)
                        (deriv (multiplicand exp) var))
          (make-product (deriv (multiplier exp) var)
                        (multiplicand exp))))
        ((pow? exp)
         (make-product (expo exp)
                       (make-product (make-pow (base exp)
                                               (make-sum (expo exp) -1))
                                     (deriv (base exp) var))))
        (else
         (error "unknown expression type: DERIV" exp))))


(display
 (deriv '(* x y (+ x 2 z)) 'x)) ; (+ (* x y) (* y (+ x 2 z)))

