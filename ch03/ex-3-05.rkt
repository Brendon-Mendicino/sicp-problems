#lang sicp


(define (random-in-range low high)
  (let ((range (- high low)))
    (+ low (random range))))

(define (monte-carlo trials experiment)
  (define (iter trials-remaining trials-passed)
    (cond ((= trials-remaining 0)
           (/ trials-passed trials))
          ((experiment)
           (iter (- trials-remaining 1)
                 (+ trials-passed 1)))
          (else
           (iter (- trials-remaining 1)
                 trials-passed))))
  (iter trials 0))

(define (estimate-integral trials predicate x1 x2 y1 y2)
  (define (inside-region)
    (let ((x (random-in-range x1 x2))
          (y (random-in-range y1 y2)))
      (predicate x y)))
  (let ((rect-area (* (abs (- x1 x2)) (abs (- y1 y2)))))
    (* (monte-carlo trials inside-region) rect-area)))

(define (square x) (* x x))

(define (inside-circ x y)
  (<= (+ (square (- x 5)) (square (- y 7))) (square 3)))

(estimate-integral 1000 inside-circ 3.0 9.0 4.0 10.0)

(define (estimate-pi trials)
  (define (circ x y) (<= (+ (square x) (square y)) 1.0))
  (estimate-integral trials circ -1.0 1.0 -1.0 1.0))

(estimate-pi 1000000)
