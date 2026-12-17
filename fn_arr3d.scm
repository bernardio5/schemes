

;; just like arr.scm, but giving functions in 3D that ususally
;; take 2 parameters, u and v.


;; on a sphere if up and left are the same length.
;; up and left are vectors.
(define (on-an-ovoid center up left u v)
  (let* ( (in (sc-mult (v-norm (v-cross up left)) (v-length up)))
	  (theta (* 2.0 u 3.1415927))
	  (phi (- (* v 3.1415927) 1.5707963))
	  )
    (v-add center 
	   (sc-mult left (* (cos phi) (cos theta)))
	   (sc-mult up (sin phi))
	   (sc-mult in (- 0.0 (* (cos phi) (sin theta))))
	   )))


;; on a sphere if up and left are the same length.
;; up and left are vectors. "sweep" is an angle in degrees.
(define (on-a-wedge center up left sweep  u v)
  (let* ( (in (sc-mult (v-norm (v-cross up left)) (v-length up)))
	  (theta (* 2.0 u sweep))
	  (phi (- (* v 3.1415927) 1.5707963))
	  )
    (v-add center
	   (sc-mult left (* (cos phi) (cos theta)))
	   (sc-mult up (sin phi))
	   (sc-mult in (- 0.0 (* (cos phi) (sin theta))))
	   )))


;; cylinder
(define (on-a-cylinder center up left u v)
  (let* ( (in (sc-mult (v-norm (v-cross up left)) (v-length up)))
	  (theta (* 3.1415927 2 u))
	  )
    (v-add center
	   (sc-mult left (cos theta))
	   (sc-mult up v)
	   (sc-mult in (sin theta))
	   )))


  

