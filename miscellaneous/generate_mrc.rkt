#lang racket

;; Generate MRC files for use in Trainer Road
;; Each tuple is: (minutes begin-percent end-percent)

; Endurance
#;(define intervals
  '((5 50 50)
    (5 60 60)
    (2 70 70)
    (2 60 60)
    (120 70 70)
    (3 40 40)))

;; Touchstone 3 x 10 x Ms/Ns @ 416 2/3 watts where M -> 40s and N -> 20s over time

;; Did this workout on 1/16/2024, but the Wahoo Bolt ate the data :(
;; I completed the first 2 sets, then dropped the 3rd set to 99% and finished 6 intervals.
;; Leave as is, and try and finish all 3 sets next time
(define intervals
  '(;; Warmup

    (5.0   40  70)
    (10.0  70  70)
    (0.34 110 110)
    (0.50  30  30)
    (0.34 130 130)
    (0.50  30  30)
    (0.34 150 150)
    (2.0 30 30)
    
    ;; Set 1

    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)

    ;; RBS
    
    (3.5 40 40)

    ;; Set 2

    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)

    ;; RBS
    
    (3.5 40 40)
    
    ;; Set 3

    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    (0.51  48  48)
    (0.49 150 150)
    
    ;; Cool down

    (7.0 50 30)))

;; 2 x 5 x 3m / 1m @ 105% Norwegian Threshold
#;(define intervals
  '((5.0 50 70)
    (6.5 70 70)
    (2.0 105 105)
    (1.5 40 40)

    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)

    (3.0 40 40)

    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)
    (1.0 30 30)
    (3.0 105 105)

    (7.0 50 25)))

;; 3 x 9 x 60s/23s @ 110% Norwegian Threshold
#;(define intervals
  '((5.0 50 70)
    (7.5 70 70)
    (1.0 110 110)
    (1.5 40 40)

    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)

    (3.0 40 40)
    
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)

    (3.0 40 40)
    
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)
    (0.40 30 30)
    (1.0 110 110)

    (7.0 50 25)))

(define (write-footer)
  (displayln "[END COURSE DATA]"))

(define (write-header)
  (displayln "[COURSE HEADER]")
  (displayln "VERSION = 2")
  (displayln "UNITS = ENGLISH")
  (displayln "DESCRIPTION = Touchstone") ; I think Trainer Road ignores this
  (displayln "FILE NAME = ATouch.mrc")   ; I think Trainer Road ignores this
  (displayln "MINUTES PERCENT")
  (displayln "[END COURSE HEADER]")
  (displayln "[COURSE DATA]"))

(define (write-interval interval cursor)
  (let* ([len (car interval)]
         [beg-percent (cadr interval)]
         [end-percent (caddr interval)]
         [beg-time cursor]
         [end-time (+ cursor len)])
    (displayln (format "~a\t~a" (~0.1r beg-time) beg-percent))
    (displayln (format "~a\t~a" (~0.1r end-time) end-percent))
    end-time))

(define (write-intervals intervals)
  (let loop ([intervals intervals] [cursor 0])
    (if (null? intervals)
        #f
        (loop (cdr intervals)
              (write-interval (car intervals) cursor)))))

(define (~0.1r x)
  (~r x #:precision (list '= 2)))

(define (write-mrc intervals)
  (write-header)
  (write-intervals intervals)
  (write-footer))

(write-mrc intervals)
