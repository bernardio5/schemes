

;; These routines generate rays.
;; Rays are pairs of points.
;; Rays can then be intersected with primitives
;; to generate points. Since the ray generators
;; generate many points, you get a list of points.
;; From the point-list you can generate polygons.


;; This routine takes a ray and a ray-gprim
;; And returns a list of points.

(define (pl-from-ray ray gprim n)
  (let ( (result '())
	 (this '())
	 )
    (for 0.0 1.0 (/ 1.0 n)
	 (lambda (t)
	   (set! this (ray t))
	   (display this)
	   (newline)
	   (set! this (gprim (ray t)))
	   (if (not (eq? this '()))
	       (set! result (cons this result)))
	   ))
    (reverse result)
    ))




(define (pll-from-ray-grid grid gprim i j)
  (let ( (result '())
	 (current-l '())
	 (this '())
	 )
    (for 0.0 1.0 (/ 1.0 i)
	 (lambda (u)
	   (for 0.0 1.0 (/ 1.0 j)
		(lambda (v)
		  (set! this (gprim (grid u v)))
		  (if (not (eq? this '()))
		      (set! current-l (cons this current-l))
		      )
		  ))
	   (if (not (eq? current-l '()))
	       (begin
		 (set! result (cons (reverse current-l) result))
		 (set! current-l '())
		 ))
	   ))
    (reverse result)
    ))





;; This ray generator makes rays going through
;; point a and the line segment bc.

(define (ray-fan a b c)
  (lambda (t) (list a (v-lerp b c t))))



;; This ray-gernerator makes rays from point a
;; to a point on a spiral. Theta should vary from 0->360.0 =>
;; t should vary from 0->1.

(define (ray-spiral a center norm radius slope)
  (lambda (t) (list a 
		    (on-a-spiral center 
				 norm 
				 radius 
				 slope 
				 (* 360.0 t)
				 ))))



;; This ray-generator makes rays in a cone.

(define (ray-cone a center norm radius)
  (lambda (t) (list a 
		    (on-a-circle center
				 norm
				 radius
				 (* 360.0 t)
				 ))))




;; This one makes a grid of parallel rays
;; Look at how it takes the wrong number of arguments.


(define (ray-grid origin up across dir)
  (lambda (u v) (let ( (p0 (v-add origin (sc-mult up u) (sc-mult across v)))
		       )
		  
		  (list p0 (v-add p0 dir))
		  )))



;; This ray-generator makes rays from one arbitrary
;; function on 0->1 to another

(define (ray-ize fna fnb)
  (lambda (t) (list (fna t) (fnb t))))

;; Have a ball.




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; GPRIMS

;; Gprims are all functions that take a ray and return a point.
;; The point represents the intersection of the ray with the gprim 
;; surface that is closest to the FIRST point of the ray.

;; If the given ray doesn't intersect anything, a '() should be 
;; returned.

;; Spheres. Phooey, I forgot the formula. Be right back.

(define (gprim-sphere r center)
  (lambda (ray)
    (let* ( (p1 (car ray))
	    (p2 (cadr ray))
	    (ur (v-norm (v-sub p2 p1)))
	    (c (v-sub center p1))
	    (v-len (v-dot ur c))
	    (disc (- (* r r) (- (v-dot c c) (* v-len v-len))))
	    )
      (if (< disc 0.0)
	  '()
	  (v-add p1 (sc-mult ur (- v-len (sqrt disc))))
	  )
      )))



;; Planes. Phooey forgot.
;; To specify a plane, give one point lying on it 
;; and its normal.

(define (gprim-plane pt norm)
  (let* ( (A (car norm))
	  (B (cadr norm))
	  (C (caddr norm))
	  (D (- 0.0 
		(* (car pt) (car norm))
		(* (cadr pt) (cadr norm))
		(* (caddr pt) (caddr norm))
		))
	  )
    (lambda (ray)
      (let* ( (p0 (car ray))
	      (p1 (cadr ray))
	      (del (v-sub p1 p0))
	      (denom (v-dot (list A B C) del))
	      )
	(if (< (abs denom) 0.000001)
	    '()
	    (v-add p0 (sc-mult p1 (/ (- 0.0 (v-dot (list A B C) p0) D) 
				     denom)))
	    )))
    ))



;;;;;;;;;;;;;; Conic Sections:
;; All of these are centered about the origin
;; and are symmetric about the various axes.
;; If you want something else, either translate the 
;; results of these routines or write your own.



;; Ellipsoids

(define (gprim-ellipsoid a b c)
  (let* ( (aabb (* a a b b))
	  (aacc (* a a c c))
	  (bbcc (* b b c c))
	  (abc (list bbcc aacc aabb))
	  (abc2 (sc-mult abc 2.0))
	  )
    (lambda (ray)
      (let* ( (p0 (car ray))
	      (p1 (cadr ray))
	      (d  (v-sub p1 p0))
	      (ap (v-dot abc (v-mult d d)))
	      (bp (v-dot abc2 (v-mult p0 d)))
	      (cp (- (v-dot abc (v-mult p0 p0)) (* a a b b c c)))
	      (disc (- (* bp bp) (* 4.0 ap cp)))
	      )
	(if (< disc 0.0)
	    '()
	    (v-add p0 (sc-mult d 
			       (/ (- (sqrt disc) bp) (* 2.0 ap))
			       ))
	    )))
    ))




;; Hyperboloids of one sheet
(define (gprim-hyperboloid-1 a b c)
  (let* ( (aabb (* a a b b))
	  (aacc (* a a c c))
	  (bbcc (* b b c c))
	  (abc (list bbcc aacc (- 0.0 aabb))) ;;<= only difference from ellipsoids
	  (abc2 (sc-mult abc 2.0))
	  )
    (lambda (ray)
      (let* ( (p0 (car ray))
	      (p1 (cadr ray))
	      (d  (v-sub p1 p0))
	      (ap (v-dot abc (v-mult d d)))
	      (bp (v-dot abc2 (v-mult p0 d)))
	      (cp (- (v-dot abc (v-mult p0 p0)) (* a a b b c c)))
	      (disc (- (* bp bp) (* 4.0 ap cp)))
	      )
	(if (< disc 0.0)
	    '()
	    (v-add p0 (sc-mult d 
			       (/ (- (sqrt disc) bp) (* 2.0 ap))
			       ))
	    )))
    ))

;; Hyperboloids of two sheets
(define (gprim-hyperboloid-1 a b c)
  (let* ( (aabb (* a a b b))
	  (aacc (* a a c c))
	  (bbcc (* b b c c))
	  (abc (list bbcc aacc (- 0.0 aabb)))
	  (abc2 (sc-mult abc 2.0))
	  )
    (lambda (ray)
      (let* ( (p0 (car ray))
	      (p1 (cadr ray))
	      (d  (v-sub p1 p0))
	      (ap (v-dot abc (v-mult d d)))
	      (bp (v-dot abc2 (v-mult p0 d)))
	      (cp (+ (v-dot abc (v-mult p0 p0)) (* a a b b c c)))  ;; diff from 1
	      (disc (- (* bp bp) (* 4.0 ap cp)))
	      )
	(if (< disc 0.0)
	    '()
	    (v-add p0 (sc-mult d 
			       (/ (- (sqrt disc) bp) (* 2.0 ap))
			       ))
	    )))
    ))



;; blobs. Requires "fn_map.scm"-- the "field-map" obj.

;; This one, given a field object, an isosurface value, and a ray,
;; finds the surface-crossing of the field closest to the ray's first point.

;; Method for surface-finding:
;;   1) take a ray as input.
;;   2) cut the ray into "steps" number of parts.
;;   3) call the "gprim-blob-iterator" to find which part crosses
;;      the isosurface.
;;   4) Use that part as input for another call to the iterator,
;;      which will cut it into "steps" parts and return the 
;;      part that crosses.
;;   5) Do this recursion "loops" number of times, then return
;;      the first point of the segment.


;; Return the section during which the field value changes sign.

(define (gprim-blob-iterator field p0 dp t0 dt oldf zero)
  (if (> t0 1.0)
      '()
      (let* ( (newp (v-add p0 dp))
	      (newf (- ((field 'figure) newp) zero))
	      )
	(if (> 0.0 (* oldf newf))
	    (list p0 oldf)
	    (gprim-blob-iterator field newp dp (+ t0 dt) dt newf zero)
	    ))))


(define (gprim-blob field zero steps loops)
  (lambda (ray)
    (let* ( (del (/ 1.0 steps)) 
	    (p0 (car ray))
	    (p1 (cadr ray))
	    (d1 (sc-mult (v-sub p1 p0) del))
	    (oldf (- ((field 'figure) p0) zero))
	    (result (list p0 oldf))
	    )

      (define (loopy count)
	(if (> count loops)
	    (car result)
	    (begin
	       (set! result (gprim-blob-iterator field 
						 (car result)
						 d1 
						 0.0 
						 del 
						 (cadr result)
						 zero))
	       (if (eq? result '())
		   '()
		   (begin
		     (set! d1 (sc-mult d1 del))
		     (loopy (+ 1 count))
		     ))
	       )))

      (loopy 1)
      )))















