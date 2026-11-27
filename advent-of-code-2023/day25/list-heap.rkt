#lang racket

(provide heap-add!
         heap-change-key!
         heap-count
         heap-min!
         heap-remove!
         make-heap
         (struct-out element)
         (struct-out heap))

(struct heap (len lst compare) #:transparent #:mutable)
(struct element (key obj) #:transparent #:mutable)

(define (make-heap compare?)
  (heap 0 '() compare?))

(define (heap-add! queue obj key)
  (define compare? (heap-compare queue))
  
  (define (helper lst)
    (if (null? lst)
        (list (element key obj))
        (let ([ elem (car lst) ])
          (if (compare? key (element-key elem))
              (cons (element key obj) lst)
              (cons elem (helper (cdr lst)))))))
    
  (set-heap-lst! queue (helper (heap-lst queue)))
  (set-heap-len! queue (add1 (heap-len queue))))

(define (heap-change-key! queue obj key [ same? equal? ])
  (define compare? (heap-compare queue))
  
  (define (replace)
    (heap-remove! queue obj same?)
    (heap-add! queue obj key))
    
  (define (helper prev-key lst)
    (let ([ elem (car lst) ])
      (if (same? obj (element-obj elem))
          (if prev-key
              ;; Previous exists
              (if (null? (cdr lst))
                  ;; Next does not exist
                  (if (compare? prev-key key)
                      (set-element-key! elem key)
                      (replace))
                  ;; Next exists
                  (if (and (compare? prev-key key)
                           (compare? key (element-key (cadr lst))))
                      (set-element-key! elem key)
                      (replace)))
              ;; Previous does not exist
              (cond [ (null? (cdr lst))
                      ;; Next does not exist
                      (set-element-key! elem key) ]
                    [ else
                      ;; Next exists
                      (if (compare? key (element-key (cadr lst)))
                          (set-element-key! elem key)
                          (replace)) ]))
          (helper (element-key elem) (cdr lst)))))

  (helper #f (heap-lst queue)))

(define (heap-count queue)
  (heap-len queue))

(define (heap-min! queue)
  (let ([ elem (car (heap-lst queue)) ])
    (set-heap-lst! queue (cdr (heap-lst queue)))
    (set-heap-len! queue (sub1 (heap-len queue)))
    (values (element-obj elem) (element-key elem))))

(define (heap-remove! queue obj [ same? equal? ])
  (define (helper lst)
    (if (null? lst)
        '()
        (let ([ elem (car lst) ])
          (if (same? obj (element-obj elem))
              (cdr lst)
              (cons elem (helper (cdr lst)))))))
          
  (set-heap-lst! queue (helper (heap-lst queue)))
  (set-heap-len! queue (sub1 (heap-len queue))))

;; Tests --------------------------------------------------------------------------------------

(module+ test
  (require rackunit)
  
  ;; heap-add! / heap-remove! / heap-min! -----------------------------------------------------

  (let ([ queue (make-heap <) ])
    (heap-add! queue 'b 2)
    (heap-add! queue 'a 1)
    (check-equal? (heap-lst queue) (list (element 1 'a) (element 2 'b)))
    (heap-add! queue 'c 3/2)
    (check-equal? (heap-lst queue) (list (element 1 'a) (element 3/2 'c) (element 2 'b)))
    (heap-add! queue 'd 3)
    (heap-remove! queue 'b)
    (check-equal? (heap-lst queue) (list (element 1 'a) (element 3/2 'c) (element 3 'd)))
    (check-equal? (heap-len queue) 3)

    (let ([ obj (heap-min! queue) ])
      (check-equal? obj 'a)
      (check-equal? (heap-lst queue) (list (element 3/2 'c) (element 3 'd)))))

  ;; heap-change-key! -------------------------------------------------------------------------

  (let ([ queue (make-heap <) ])
    (heap-add! queue 'b 2)
    (heap-add! queue 'a 1)
    (heap-add! queue 'c 3)

    ;; Change head of list (e.g. no previous) in a compatible way
    (heap-change-key! queue 'a 3/2)
    (check-equal? (heap-lst queue) (list (element 3/2 'a) (element 2 'b) (element 3 'c)))

    ;; Change tail of list (e.g. no next) in a compatible way
    (heap-change-key! queue 'c 4)
    (check-equal? (heap-lst queue) (list (element 3/2 'a) (element 2 'b) (element 4 'c)))

    ;; Change middle of list (e.g. both prev and next) in a compatible way
    (heap-change-key! queue 'b 3)
    (check-equal? (heap-lst queue) (list (element 3/2 'a) (element 3 'b) (element 4 'c)))

    ;; Change head of list (e.g. no previous) in an incompatible way
    (heap-change-key! queue 'a 7/2)
    (check-equal? (heap-lst queue) (list (element 3 'b) (element 7/2 'a) (element 4 'c)))

    ;; Change tail of list (e.g. no next) in an incompatible way
    (heap-change-key! queue 'c 3.25)
    (check-equal? (heap-lst queue) (list (element 3 'b) (element 3.25 'c) (element 7/2 'a)))

    ;; Change middle of list (e.g. both prev and next) in an incompatible way
    (heap-change-key! queue 'c 2)
    (check-equal? (heap-lst queue) (list (element 2 'c) (element 3 'b) (element 7/2 'a)))

    )
  

  )


