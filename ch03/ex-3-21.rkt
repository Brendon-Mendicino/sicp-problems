#lang sicp

(define (make-dispatch table)
  (lambda (m)
    (let ((entry (assoc m table)))
      (if entry
          (lambda args (apply m args))
          (error "Unknown request: " m " Available methods: " table)))))

(define (make-queue)
  (define front '())
  (define rear '())

  (define (front-ptr) front)
  (define (rear-ptr) rear)

  (define (set-front-ptr! item)
    (set! front item))

  (define (set-rear-ptr! item)
    (set! rear item))

  (define (empty-queue?)
    (null? front))

  (define (front-queue)
    (if (empty-queue?)
        (error "FRONT called with an empty queue")
        (car front)))

  (define (insert-queue! item)
    (let ((new-pair (cons item '())))
      (cond ((empty-queue?)
             (set-front-ptr! new-pair)
             (set-rear-ptr! new-pair)
             dispatch)
            (else
             (set-cdr! rear new-pair)
             (set-rear-ptr! new-pair)
             dispatch))))

  (define (delete-queue!)
    (cond ((empty-queue?)
           (error "DELETE! called with an empty queue"))
          (else (set-front-ptr! (cdr front))
                dispatch)))

  (define (print-queue)
    (display front))

  (define (dispatch m)
    (cond ((eq? 'front-ptr m) front-ptr)
          ((eq? 'rear-ptr m) rear-ptr)
          ((eq? 'set-front-ptr! m) set-front-ptr!)
          ((eq? 'set-rear-ptr! m) set-rear-ptr! )
          ((eq? 'empty-queue? m) empty-queue?)
          ((eq? 'front-queue m) front-queue)
          ((eq? 'insert-queue! m) insert-queue!)
          ((eq? 'delete-queue! m) delete-queue!)
          ((eq? 'print-queue m) print-queue)
          (error "Unknown request: " m)))

  dispatch)


(define q1 (make-queue))
((q1 'insert-queue!) 'a)
((q1 'insert-queue!) 'b)
((q1 'print-queue))

