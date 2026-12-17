

;; This stuff messes with the concept of global time.

(define *fn-time* 0.0)

(define (set-time u) (set! *fn-time* u))

(define (set-time-by-frame start-time time-per-frame this-frame)
  (set! *fn-time* (+ start-time (* this-frame time-per-frame)))
  )

(define (fraction x) (- x (floor x)))




;; Using global time, these routines provide pulse functions 
;; period is in degrees/second 

(define (rh-sin-p period amplitude offset) 
  (+ offset (* amplitude (dsin (* period *fn-time*))))
  )

(define (rh-cos-p p a o)
  (+ o (* a (dcos (* d *fn-time*))))
  )


;; freq is in cycles/sec

(define (rh-sin-f freq amplitude offset) 
  (+ offset (* amplitude (dsin (* freq *fn-time*))))
  )

(define (rh-cos-f freq amplitude offset) 
  (+ offset (* amplitude (dsin (* freq *fn-time*))))
  )
