#lang sicp

; phi
; 1.6180327868852458


(define (cont-frac n d k)
  (define (cont-frac-rec i)
    (if (>= i k)
        (/ (n i) (d i))
        (/ (n i) (+ (d i) (cont-frac-rec (inc i))))))
  (cont-frac-rec 1))

(define (cont-frac-i n d k)
  (define (iter i result)
    (if (= i 0)
        result
        (iter (dec i) (/ (n i) (+ (d i) result))) ))
  (iter k 0))

(/ 1
   (cont-frac (lambda (_) 1.0)
              (lambda (_) 1.0)
              20)) ; 1.6180339985218037

(/ 1
   (cont-frac-i (lambda (_) 1.0)
                (lambda (_) 1.0)
                20)) ; 1.6180339985218037
