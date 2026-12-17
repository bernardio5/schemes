


;; These routines allow some motion to be built into 
;; oi scene graphs. They use the "timeOut" stuff in OI,
;; which I think is general.

;; ************** These routines are not compatible with VRML.



;; This one makes stuff below it spin; 
;; "ax" is a vector, an axis, and "rate" is scalar.
(define (oi-spinner-xyz ax rate)
  (lambda (msg)
    (oi-puts "RotationXYZ {")
    (oi-indent++)
    (oi-puts (string-append "axis " ax))
    (oi-puts (string-append "angle 0 = ElapsedTime { speed "
			    (n-s rate)
			    " } . timeOut"))
    (oi-indent--)
    (oi-puts "}")
    ))



;; this one contains itself; it spins only its thing.

(define (oi-spin-thing ax rate thing)
  (lambda (msg)
    (oi-puts "TransformSeparator {")
    (oi-puts "RotationXYZ {")
    (oi-indent++)
    (oi-puts (string-append "axis " ax))
    (oi-puts (string-append "angle 0 = ElapsedTime { speed "
			    (n-s rate)
			    " } . timeOut"))
    (oi-indent--)
    (oi-puts "}")
    (thing 'recite)
    (oi-indent--)
    (oi-puts "}")
    ))



;; oscillatory motion along x-axis

(define (oi-osc rate amp thing)
  (lambda (msg)
    (oi-puts "TransformSeparator {")
    (oi-indent++)
    (oi-puts "Scale { scaleFactor 1.0 0.0001 0.0001 }")
    (oi-puts "RotationXYZ { axis X")
    (oi-puts (string-append "   angle 0 = ElapsedTime { speed "
			    (n-s rate)
			    " } . timeOut }"))
    (oi-puts (string-append "Translation { translation " 
			    (n-s amp) 
			    " 0 0 }"))
    (oi-puts "Scale { scaleFactor 1.0 10000.0 10000.0 }")
    (thing 'recite)
    (oi-indent--)
    (oi-puts "}")
    ))
