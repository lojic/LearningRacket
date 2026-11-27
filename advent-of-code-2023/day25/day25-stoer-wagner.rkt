#lang racket
(require "../advent.rkt" data/heap/unsafe)

(define-values (g N index label merged vertices lines)
  (let* ([ lines     (parse-aoc 25 words) ]
         [ vertices  (let ([ st (mutable-set) ])
                       (for ([ line (in-list lines) ])
                         (for ([ v (in-list line) ])
                           (set-add! st v)))
                       st) ]
         [ e         (enumerate (set->list vertices)) ]
         [ index     (make-immutable-hash e) ]
         [ label     (make-immutable-hash (map (λ (pair)
                                                 (cons (cdr pair) (car pair)))
                                               e)) ]
         [ N         (set-count vertices) ]
         [ merged    (make-vector N #f) ]
         [ g         (make-vector (* N N) #f) ])
    (for ([ v (in-set vertices) ])
      (let ([ i (hash-ref index v) ])
        (vector-set! merged i (mutable-set i))))
    (values g N index label merged (list->mutable-set (hash-keys label)) lines)))

;; Graph functions ----------------------------------------------------------------------------

(define (add-edge! v1 v2 [ w 1 ])
  (vset! v1 v2 w)
  (vset! v2 v1 w))

(define (get-neighbors v)
  (for/fold ([ neighbors '() ])
            ([ i (in-range N) ]
             #:when (not (= i v)))
    (if (vget v i)
        (cons i neighbors)
        neighbors)))

(define (index-for s) (hash-ref index s))
(define (label-for i) (hash-ref label i))

(define (remove-edge! v1 v2)
  (vset! v1 v2 #f)
  (vset! v2 v1 #f))

(define (vget v1 v2)
  (vector-ref g (+ (* v1 N) v2)))
(define has-edge? vget)

(define (vset! v1 v2 w)
  (vector-set! g (+ (* v1 N) v2) w))

;; Initialize graph with edges
(for ([ line (in-list lines) ])
  (let ([ v1 (car line) ])
    (for ([ v2 (in-list (cdr line)) ])
      (add-edge! (hash-ref index v1) (hash-ref index v2)))))

;; --------------------------------------------------------------------------------------------

(define (merge! v1 v2)
  ;; Remove edge between v1 & v2
  (remove-edge! v1 v2)

  ;; Add v2 (and its merged vertices) to the list of merged vertices in v1
  (set-union! (vector-ref merged v1) (vector-ref merged v2))

  ;; For any neighbor of v1, v, that is also a neighbor of v2, create an
  ;; edge between v & v1 that is the sum of weight(v, v1) & weight (v,
  ;; v2), and remove the edge (v v2).
  (for ([ v (in-list (get-neighbors v1)) ])
    (when (has-edge? v v2)
      (let ([ w1 (vget v v1) ]
            [ w2 (vget v v2) ])
        ;; (printf "~a to ~a = ~a\n" (label-for v) (label-for v1) w1)
        ;; (printf "~a to ~a = ~a\n" (label-for v) (label-for v2) w2)
        (add-edge! v v1 (+ w1 w2))
        (remove-edge! v v2))))

  ;; Any remaining neighbors of v2 should have their edge transferred
  ;; to v1
  (for ([ v (in-list (get-neighbors v2)) ])
    (add-edge! v v1 (vget v v2))
    (remove-edge! v v2))

  (set-remove! vertices v2))

(define (format-list lst)
  (map label-for lst))
    
(define (format-set st)
  (format-list (set->list st)))

(struct connected (v w) #:transparent #:mutable)

(define (extract-max! queue)
  (let ([ obj (heap-min queue) ])
    (heap-remove-min! queue)
    obj))

(define (print-queue queue)
  (for ([ obj (in-heap queue) ])
    (printf "v: ~a, w: ~a\n" (label-for (connected-v obj)) (connected-w obj))))

(define (st-min-cut a)
  ;; Note: a & b reversed to prioritize largest weight
  (define queue (make-heap (λ (a b) (<= (connected-w b) (connected-w a)))))

  ;; Add all vertices other than a to queue
  (for ([ u (in-set vertices) ]
        #:when (not (= u a)))
    (let* ([ w   (or (vget u a) 0) ]
           [ obj (connected u w)   ])
      (heap-add! queue obj)))

  (let loop ([ s #f ][ t #f ][ cut #f ])
    (if (zero? (heap-count queue))
        (values cut s t)
        (let* ([ obj (extract-max! queue) ]
               [ u   (connected-v obj)    ]
               [ cut (connected-w obj)    ]
               [ s   t                    ]
               [ t   u                    ])
          #;(printf "cut: ~a, s: ~a, t: ~a\n"
                  cut
                  (format-set (if s (vector-ref merged s) (set)))
                  (format-set (vector-ref merged t)))
          (for ([ obj (in-heap queue) ])
            (let* ([ v  (connected-v obj) ]
                   [ w  (connected-w obj) ]
                   [ w* (vget u v)        ])
              (when w*
                (let ([ obj* (connected v (+ w w*)) ])
                  (heap-remove-eq! queue obj)
                  (heap-add! queue obj*)))))
          (loop s t cut)))))
       
(define (minimum-cut a)
  (let-values ([ (cut s t) (st-min-cut a) ])
;    (printf "* cut: ~a, s: ~a, t: ~a\n" cut (if s (label-for s) "nil") (format-set (vector-ref merged t)))
    (cond [ (< cut 4)
            (values cut t) ]
          [ (merge! s t)
            (minimum-cut a) ])))
                     
(define (part1)
  (let-values ([ (_ t) (minimum-cut 500) ])
    (let ([ len (set-count (vector-ref merged t)) ])
      (* len (- N len)))))

;; Tests --------------------------------------------------------------------------------------

(check-equal? (time (part1)) 592171)
  

