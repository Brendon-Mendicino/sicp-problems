#lang sicp

(define (assoc same? key records)
  (cond ((null? records) false)
        ((same? key (caar records)) (car records))
        (else (assoc same? key (cdr records)))))

(define (last seq)
  (if (not (pair? (cdr seq)))
      seq
      (last (cdr seq))))

(define (make-table same-key?)
  (define (assoc-set! same? key table default)
    (cond ((and (pair? table) (not (pair? (cdr table))))
           (set-cdr! table (list (cons key default)))
           (cadr table))
          ((pair? table)
           (let ((record (assoc same? key (cdr table))))
             (if record
                 record
                 (let ((last-record (last table)))
                   (set-cdr! last-record (list (cons key default)))
                   (cadr last-record)))))
          (else (error "Talbe is not a pair: assoc-set!: " table))))

  (let ((local-table (list '*table*)))
    (define (lookup . keys)
      (define (look-table table keys)
        (cond ((not table) false)
              ((null? keys) table)
              (else (look-table (assoc same-key? (car keys) (car table)) (cdr keys)))))
      (look-table local-table keys))

    (define (insert! value . keys)
      (define (get-last! table keys)
        (cond ((not (pair? (cdr keys))) table)
              (else (get-last! (assoc-set! same-key?
                                           (car keys)
                                           table
                                           '())
                               (cdr keys)))))

      (let ((last-tab (get-last! local-table keys))
            (last-key (car (last keys))))
        (let ((last-record (assoc-set! same-key? last-key last-tab value)))
          (set-cdr! last-record value)
          last-record)))

    (define (print-tab)
      (display local-table))

    (define (dispatch m)
      (cond ((eq? m 'lookup) lookup)
            ((eq? m 'insert!) insert!)
            ((eq? m 'print-tab) print-tab)
            (else (error "Unknown operation: TABLE" m))))

    dispatch))


(define t1 (make-table equal?))

((t1 'insert!) 1 'a) ; (mcons 'a 1)
((t1 'insert!) 2 'b) ; (mcons 'b 2)
((t1 'insert!) 3 'c 'd) ; (mcons 'd 3)
((t1 'print-tab)) ; (*table* (a . 1) (b . 2) (c (d . 3)))
((t1 'insert!) 4 'a 'b) ; (mcons 'b 4)
((t1 'print-tab)) ; (*table* (a (b . 4)) (b . 2) (c (d . 3)))
((t1 'insert!) 5 'a) ; (mcons 'a 5)
((t1 'print-tab)) ; (*table* (a . 5) (b . 2) (c (d . 3)))

