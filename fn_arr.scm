
;; this library of routines requires the use of "vectors.scm".
;; So have it loaded already.


; these are "arranger" routines. They all return vectors.
; you can use them to arrange objects in space, to provide
; velocities, to arrange lights, or whatever. 

;; ALL ANGLES SHOULD BE MEASURED IN DEGREES.
;; As proof, I offer these:
;;(define (dsin x) (sin (* x 0.017453293)))
;;(define (dcos x) (cos (* x 0.017453293)))
;;(define (dtan x) (tan (* x 0.017453293)))
;; Which are defined in "helper.scm".

;; Another way of thinking about these routines is as a set of
;; parametric functions in 2 or 3 D. In this library, it's mostly 2D.






; this one returns a point along a helix. 
; The helix is on a cylinder. Axis gives the axis of the cyl. "source"
; gives the center of the base. "radius" gives the radius. "theta" is the
; angle around the cyl measured in radians.

; source and axis are vectors; radius and theta are scalars.


(define (on-a-helix source axis radius theta)
  (let* ( (cr (sc-mult (v-norm (v-cross axis radius)) (v-length radius)))
	  (height (sc-mult axis (/ theta 360.0)))
	  (flat (v-add (sc-mult radius (dcos theta)) 
		       (sc-mult cr (dsin theta))))
	  )
    (v-add (v-add source flat) height)
    ))



;; On this one, "rate" is the number of times the helix goes around per 
;; axis-height, and "t" is the parameter.

(define (on-a-helix2 source axis radius rate t)
  (let* ( (cr (sc-mult (v-norm (v-cross axis radius)) (v-length radius)))
	  (height (sc-mult axis t))
	  (flat (v-add (sc-mult radius (dcos (* 360.0 rate t))) 
		       (sc-mult cr (dsin (* 360.0 rate t)))))
	  )
    (v-add (v-add source flat) height)
    ))






; this one returns a point along a circle of given center, normal, and radius

; center and norm are vec3's; radius and norm are scalars.

(define (on-a-circle center norm radius theta)
  (let* ((cr (sc-mult (v-norm (v-cross norm radius)) (v-length radius)))
	 (flat (v-add (sc-mult radius (dcos theta)) 
		      (sc-mult cr (dsin theta))))
	  )
    (v-add center flat)
    ))





; this one returns a point along a line. duh!

(define (on-a-line p1 p2 t)
  (v-lerp p1 p2 t))







; this one returns a point along a spiral. Which is flat, you know.
; NOTE: "slope" is a constant and a measure of how quickly the spiral
;        spirals out.

; center and norm are vec3's; radius slope and theta are scalars.


(define (on-a-spiral center norm radius slope theta)
  (let* ((cr (sc-mult (v-norm (v-cross norm radius)) (v-length radius)))
	 (flat (v-add (sc-mult radius (dcos theta)) 
		      (sc-mult cr (dsin theta))))
	 )
      (v-add center (sc-mult flat (* slope (/ theta 360.0))))
      ))






; remember cardioids? I think I do! They fall right out of polar-coordinate
; geometry. Standard equation: r=sin(theta)

; origin up and across are vectors. t and speeds are scalars.

(define (on-a-cardioid origin sin-vec cos-vec speed-s speed-c t)
  (let ((sn (dsin (* 360.0 (* speed-s t))))
	(cs (dcos (* 360.0 (* speed-c t)))))
    (v-add origin 
	   (v-add (sc-mult sin-vec sn) 
		  (sc-mult cos-vec cs)
		  ))
    ))







; this one returns a point on a plane. The plane is defined by an origin,
; and two vectors that correspond to x and y axes. (i,j) is the coords
; of the point in this new plane.

; x and y are vectors; i and j are scalars.

(define (on-a-plane origin x y i j)
  (v-add (v-add origin (sc-mult x i)) (sc-mult y j)))



;; helper function! Ignore me!
(define (inrange a t b)
  (and (< a t) (< t b)))








; this one returns a point along the perimeter of a parallelogram 
; (hence the name). "source" is one corner, and "x" and "y" are vectors
; along two of the sides.

; corner s1 and s2 are vec3's; t is a scalar

(define (on-a-square corner s1 s2 t) 
  (cond ((inrange 0 t 0.25) 
	 (v-add corner (sc-mult s1 (* 4 t))) )
	((inrange 0.25 t 0.5) 
	 (v-add corner (v-add s1 (sc-mult s2 (* 4 (- t 0.25))))) )
	((inrange 0.5 t 0.75) 
	 (v-add corner (v-add s2 (sc-mult s1 (- 1 (* 4 (- t 0.5)))))) )
	((inrange 0.75 t 1.0) 
	 (v-add corner (sc-mult s2 (- 1 (* 4 (- t 0.75))))) )
	))





; this one returns a point along the perimeter of a triangle 

; corner s1 and s2 are vec3's; t is scalar.

(define (on-a-triangle corner s1 s2 t)
  (cond ((inrange 0 t 0.3333) 
	 (v-add corner (sc-mult s1 (* 3 t))))
	((inrange 0.3333 t 0.6666) 
	 (v-add corner (v-add s1 (sc-mult s2 (* 3 (- t 0.3333))))))
	((inrange 0.6666 t 1.0) 
	 (v-add corner (sc-mult (v-add s1 s2) (* 3 (- t 0.6666)))))
	))













