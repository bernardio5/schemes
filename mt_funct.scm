

;; These routines perform various operations on
;; point lists, which are taken to represent samples
;; of functions. The functions are interpolated using 
;; hermetian splines.

;; The functions have only single parameters.

;; This routine returns a point-list of length n
;; that is the convolution of function a with fn b
;; tlo and thi give the domain of a and b.

(define (mt-convolve a b n tlo thi)
  (let* ( (tstep (/ (- thi tlo) n))
	  (result '())
	  (samplea '())
	  (sampleb '())
	  )
    (for tlo thi tstep (lambda (t)
			 (set! samplea (car (mt-catmull-rom a t)))
			 (set! sampleb (car (mt-catmull-rom b t)))

			 (set! result (cons (* a b) result))
			 ))
    (reverse result)
    ))




;; This routine does a numerical integration of the function a.
;; It does it with n samples, and over the range tlo to thi.

;; Since catmull-roms are used to interpolate the samples, several
;; consequences:
;;    1) integration is always "really" carried out over the range 0->1,
;;        since that's where the catmull-roms are defined.
;;    2) you have a tricky task in setting up your integration ranges,
;;        since there's no way to determine what the range is just
;;        from looking at "a"
;;    3) any four points defines a continuous function that you 
;;        can integrate. Yes, you have to have at least four.

(define (mt-num-integrate-cr ptl n tlo thi)
  (let* ( (dt (/ 1.0 n))
	  (da (/ (- thi tlo) n))
	  (result (sc-mult (mt-catmull-rom ptl 0.1) 0.0))
	  )
    (for 0.0 1.0 dt (lambda (t)
		      (set! result (v-add 
				    (sc-mult (mt-catmull-rom ptl t) da)
				    result))
		      ))
    result
    ))



;; This one works just like the one above, except now, instead of 
;; integrating over a spline, you provide a function of one variable,
;; which is fed the numbers over the specified range. The function
;; should return a SINGLE NUMBER, not a list like above.

;; This one goes about 100 times faster than the one above.

(define (mt-num-integrate-sc f-of-t n tlo thi)
  (let* ( (dt (/ (- thi tlo) n))
	  (result 0.0)
	  )
    (for tlo thi dt (lambda (t)
		      (set! result (+ (* dt (f-of-t t))
				      result))
		      ))
    result
    ))




;; (define (mt-num-integrate a n tlo thi)
;;   (mt-num-integrate-helper a tlo thi (/ (- thi tlo)) 0.0))
;; 
;; (define (mt-num-integrate-helper a t thi dt result)
;;   (if (> t thi)
;;       result
;;       (mt-num-integrate-helper a 
;; 			       (+ t dt) 
;; 			       thi 
;; 			       dt 
;; 			       (+ (* dt (car (mt-catmull-rom a t))) result))
;;       ))

