

;; a set of helper functions

;; an approximation of the "for" routine. 
;; "fun" is a function of a single variable.

(define (for start stop step fun)
  (if (> start stop)
    't
    (begin
      (fun start)
      (for (+ start step) stop step fun)
      )))



;; EZ text debugging help

(define (tg ob) (display ob) (newline))



;; degree-based trig-- DIE, RADIANS, DIE. 

(define (dsin x) (sin (* x 0.017453293)))
(define (dcos x) (cos (* x 0.017453293)))
(define (dtan x) (tan (* x 0.017453293)))

