
;; Routines that use the variable *ri-time*




;; This one makes stuff below it spin; 
;; "ax" is a vector, an axis, and "rate" is scalar.
(define (ri-spinner ax rate thing)
  (lambda (msg)
    (ri-puts "TransformBegin")
    (ri-indent++)
    (ri-puts (string-append "Rotate " 
			    (n-s (* rate *ri-time*)) 
			    (v3-s ax)))
    (thing 'recite)
    (ri-indent--)
    (ri-puts "TransformEnd")
    ))









;; oscillatory motion along "amp"

(define (ri-weave rate amp thing)
  (lambda (msg)
    (ri-puts "TransformBegin")
    (ri-indent++)
    (ri-puts (string-append "Translate " 
			    (v3-s (sc-mult amp (sin (* rate *ri-time*))))))
    (thing 'recite)
    (ri-indent--)
    (ri-puts "TransformEnd")
    ))









;; scale scaled by sin(rate*time)

(define (ri-pulse rate amp thing)
  (lambda (msg)
    (ri-puts "TransformBegin")
    (ri-indent++)
    (ri-puts (string-append "Scale " (v3-s (sc-mult amp (sin (* rate *ri-time*))))))
    (thing 'recite)
    (ri-indent--)
    (ri-puts "TransformEnd")
    ))










;; rotation magnitude == amp * sin(rate time)

(define (ri-beat ax rate amp thing)
  (lambda (msg)
    (ri-puts "TransformBegin")
    (ri-indent++)
    (ri-puts (string-append "Rotate " 
			    (* amp (sin (* rate *ri-time*))) 
			    (v3-s ax)))
    (thing 'recite)
    (ri-indent--)
    (ri-puts "TransformEnd")
    ))












