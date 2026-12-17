
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; SPLINES
;; Routines implementing interpolation of point-lists and point-list-lists.

;; Helper functions for catmull-rom splines.


;; returns items "first" through "first"+4 of "pt-list"
;; in a list.
(define (mt-get-4 pt-list first)
  (if (eq? pt-list '())
      (display "mt-get-4:: not enough points")

      (if (> first 0)
	  (mt-get-4 (cdr pt-list) (- first 1))

	  (if (< (length pt-list) 4)
	      (display "mt-get-4::: not enough points")

	      (list (car pt-list)
		    (cadr pt-list)
		    (caddr pt-list)
		    (cadddr pt-list))
	      ))))




;; T = [t^3 t^2 t 1].
;; Used for parametric interpretations of splines.
;; This is a matrix, so it's a list of a list.
(define (mt-make-T t)
  (list (list (* t t t) (* t t) t 1.0)))



;; duplicate the first and last points of a point-list.

(define (mt-cap-pl pl)
  (append (list (car pl))
	  pl
	  (list (list-ref pl (- (length pl) 1)))
	  ))




;; All of my formulae are defined to work on sets of ~4 points,
;; but they generate curves that can be continuous over many points.
;; To find out which point to use first, you need to look at your
;; parameter, which will imply a chunk of points to use.

(define (mt-which-chunk t num-points)
  (if (> num-points 3)
      (inexact->exact (floor (* (- num-points 1) t)))
      (display "which-chunk:: less than four points in the list")
      ))
  









;;;;;;;;;;;;;   Catmull-Rom Interpolation
;; This set of routines & definitions implements Catmull-Rom splines.
;; To interpolate the first and last points, you have to add two points.
;; I'm adding points that are 


(define *mt-cat-rom* (list (list -0.5  1.5 -1.5  0.5 )
			   (list  1.0 -2.5  2.0 -0.5 )
			   (list -0.5  0.0  0.5  0.0 )
			   (list  0.0  1.0  0.0  0.0 ) )) 


;; over each chunk, t has to range from 0->1.
(define (mt-local-t t n-pts)
  (- (* t (- n-pts 1))
     (floor (* t (- n-pts 1)))))


(define (mt-catmull-rom pt-list t)
  (let* ( (ptl (length pt-list))
	  (chunk (mt-which-chunk t ptl))
	  (lt (mt-local-t t ptl))
	  (big-t (mt-make-T lt))
	  (points '())
	  (p1 '())
	  (p2 '())
	  (p3 '())
	  (p4 '())
	  (p5 '())
	  )
    ;;(display (list t lt chunk))
    ;;(newline)
          ;; first chunk? add a pt at the beginning.
    (cond ( (eq? chunk 0) 
	    (begin
	      (set! p1 (car pt-list))
	      (set! p2 (cadr pt-list))
	      (set! p3 (caddr pt-list))
	      (set! p4 (sc-mult p1 2.0))
	      (set! p5 (v-sub p4 p2)) 
	      (set! points (list p5 p1 p2 p3))
	      ) )
	  ;; Last chunk? add a pt at the end
	  ( (= chunk (- ptl 2)) 
	    (begin 
	      (set! p1 (list-ref pt-list (- ptl 3)))
	      (set! p2 (list-ref pt-list (- ptl 2)))
	      (set! p3 (list-ref pt-list (- ptl 1)))
	      (set! p4 (sc-mult p3 2.0))
	      (set! p5 (v-sub p4 p2))
	      (set! points (list p1 p2 p3 p5))
	      ) )
	  ( (= chunk (- ptl 1)) 
	    (begin 
	      (set! p1 (list-ref pt-list (- ptl 2)))
	      (set! p2 (list-ref pt-list (- ptl 1)))
	      (set! p3 (sc-mult p3 2.0))
	      (set! p5 (v-sub p4 p2))
	      (set! points (list p1 p2 p3 p3))
	      ) )
	  ( 't 
	    (set! points (mt-get-4 pt-list (- chunk 1)))
	    ) )

    (car (mx-mult big-t (mx-mult *mt-cat-rom* points)))
    ))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;NURBS Interpolation
;; Plus helper routines.

;; Look in the "Inventor Mentor" , ch.8, 
;; for the discussion I used to write this code.

;; Formulae are from Piegl and Tiller's "Curve and surface constructions
;; using rational B-splines" Computer Aided Design (vol 9 num 9) Nov, 1987.

;; Simplistic overview: to make a NURBS curve, you need 3 things: a set of
;; points, a weighting for each point (typically 0<wt<1), and a set of knot
;; values. The points are interpolated to make the curve. The greater the
;; point's weight, the closer the curve goes to it.

;; The meaning of the knot values is complex. Basically it's a way of
;; being able to define an interpolation method for a fixed number of points
;; and then extrapolating that definition to arbitrarily many points.
;; What is then done is, the domain of the parametric function is cut into 
;; many pieces, with each piece interpolating a different subset of the 
;; points. The knot values are the boundaries of these pieces.
;; The knot values have to be non-decreasing or you mess up the boundaries.
;; This gives you a simplistic idea of what's happening; for details, 
;; read the paper.

;; Last detail: there's a value called "order" flaoting around.
;; order is defined to be the number of knots minus the number of points.
;; Bigger orders give smoother curves, but you have to have at least "order"
;; number of points, and orders bigger than 6 will make your NURBS curve
;; uncontrollable. The "mt-*-knot" functions take a a point-count and a 
;; desired order, and return appropriate lists of knot values. The "mt_nurbs"
;; function doesn't take an "order" argument; it's implicitly given
;; by the lengths of "pt-list" and "knots".

;; Anyway, RTFP! :) It only took me three days.

;; For the code below, n is the number of points to be interpolated.
;; m is the number of knots <=> order+n

;; Bugs: RUNS SLOW AS CHRISTMAS. Not much I can do about it.
;; Execution time is spent in "cox-deboor". A faster implementation
;; would cache c-db results in the rational basis function, 


;; First, let's define some functions for generating common knot sequences.

;; Uniform cubic B-spline, without endpoint interpolation:
;;   (0, 1/n, 2/n, 3/n, 4/n, ... n/n)
(define (mt-ucbswei-knot n order)
  (mt-ucbswei-helper-guy (+ order n -1) (+ order n -1) '()))

(define (mt-ucbswei-helper-guy n m so-far)
  (if (< n 1)
      (cons n so-far)
      (mt-ucbswei-helper-guy (- n 1) m (cons (/ n m) so-far))))



;; Endpoint-interpolating Uniform cubic b-spline.
;; You must want more than 2*order knots!!! That means AT LEAST order-1 
;; control points!!!!! Which you have to have anyway.
(define (mt-iucbs-knot n order)
  (let* ( (m (+ n order))
	 (num-interior (- m (* order 2) -1))  ;; n-int = m - 2(o-1)
	 )
  (append (mt-make-ptl (- order 1) 0.0)
	  (mt-ucbswei-helper-guy num-interior num-interior '())
	  (mt-make-ptl (- order 1) 1.0)
	  )))






;; These routines make sure the values in a knot-list are nondecreasing.

(define (mt-knot-insurance knot-list)
  (mt-knot-insurance-helper-guy knot-list '()))

(define (mt-knot-insurance-helper-guy kl so-far)
  (if (eq? kl '())
      (reverse so-far)
      (if (>= (car kl) (car so-far))
	  (mt-knot-insurance-helper-guy (cdr kl) (cons kl so-far))
	  (mt-knot-insurance-helepr-guy (cdr kl) (cons (car so-far) so-far))
	  )))








;; This routine defines the N(t) function in the paper, but "N" is a 
;; crappy name for a function. Eqn #1 in the paper.

(define (mt-cox-deboor i p t knots)
  (if (< p 1)
      (if (and (<= (list-ref knots i) t)
	       (and (< t (list-ref knots (+ i 1)))
		    (< (list-ref knots i) (list-ref knots (+ i 1)))))
	  1.0
	  0.0)
      (let* ( (pi (list-ref knots i))
	      (pip1 (list-ref knots (+ i p 1)))
	      (an (- t pi))
	      (ad (- (list-ref knots (+ i p)) pi))
	      (bn (- pip1 t))
	      (bd (- pip1 (list-ref knots (+ i 1))))
	      (a 0.0)
	      (b 0.0)
	      )
	(begin
	  (if (> (abs ad) 1.0e-6) (set! a (/ an ad)))
	  (if (> (abs bd) 1.0e-6) (set! b (/ bn bd)))
	  
	  (+ (* a (mt-cox-deboor i (- p 1) t knots))
	     (* b (mt-cox-deboor (+ i 1) (- p 1) t knots)))
	  )
	)))








;; Rational basis function (R for short, but that also is a crappy name).
;; Eqn #3 in the paper.

(define (mt-rat-b-s i p t n weights knots)
  (let ( (res (* (list-ref weights i)
		 (mt-cox-deboor i p t knots)))
	 (den 0.0)
	 )
    (for 0 (- n 1) 1 
	 (lambda (j)
	   (set! den (+ den (* (list-ref weights j)
			       (mt-cox-deboor j p t knots))))
	   ))
    (if (< (abs den) 1.0e-6) 0.0
	(/ res den))
    ))



		 
;; Ta Da! 
;; Must have:
;;   pt-list: a list of points of length n. Any dimensionality.
;;                    (n is defined as the number of points)
;;   weights: a list of point-weights in the range 0<=w<=1 of length n
;;   knots: a list of non-decreasing numbers in the range 0<=k<=k-max,
;;           where k-max is any old number.
;;   t: a floating-point number such that 0<= t <=k-max.

;; If you get any of this wrong, YOU WILL PAY!!!!! :P*

(define (mt-nurbs pt-list weights knots t)
  (let* ( ;; result dimensionality must match input points' dim.
	 (resp (v-sub (car pt-list) (car pt-list))) 
	 (n (length pt-list))
	 (m (length knots))
	 (nwts (length weights))
	 (p (- m n 1))
	 )

    (tg (list "order" (+ p 1)))

    (if (not (eq? n nwts))
	(tg "error:: mt-nurbs: must have one weight per point")
	(if (< p 1) 
	    (tg "error:: mt-nurbs: need more knot values")
	    (if (< n (+ p 1)) 
		(tg "error:: mt-nurbs: not enough points for given-order curve")
		(begin
		  (for 0 (- n 1) 1 
		       (lambda (i)
			 (set! resp (v-add resp
					   (sc-mult (list-ref pt-list i)
						    (mt-rat-b-s i 
								p 
								t 
								n
								weights
								knots))))
			 ))
		  resp
		  )
		)))
    ))
	 

;; That one's so hard to use. Try these if you're getting frustrated.

;; Uniform cubic b-splines-- automatically generates weights and knots.
;; DOES NOT interpolate endpoints.

(define (mt-ucbs pt-list t)
  (mt-nurbs pt-list 
	    (mt-dupe-ptl pt-list 1.0) 
	    (mt-ucbswei-knot (length pt-list) 4)
	    t))
	     

;; endpoint-interpolating uniform cubic b-splines

(define (mt-interpolating-ucbs pt-list t)
  (mt-nurbs pt-list 
	    (mt-dupe-ptl pt-list 1.0)
	    (mt-iucbs-knot (length pt-list) 4)
	    t))


;; Doesn't interpolate endpoints; instead it uses the 
;; point-list to define a loop.

(define (mt-loop-ucbs pt-list t)
  (let ( (len (length pt-list))
	 (len2 (length pt-list))
	 )
    (mt-nurbs (append (cdr (mt-get-4 pt-list (- len 4))) pt-list)
	      (mt-make-ptl (+ len 3) 1.0)
	      (mt-ucbswei-knot (+ len 3) 4)
	      t)))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Parametric Surfaces

;; Now that we have 2-d splines, going for the 3d stuff is easy.
;; Mainly a matter of juggling point lists.

;; This function, given a list of point-lists, interpolates them
;; Catmull-Rom style. 

;; A certain amount of inefficiency is involved with doing this
;; from scratch each time, but so what?

(define (mt-c-r-interim-pt-list-builder pt-l-l u so-far-rev)
  (if (eq? pt-l-l '())
      (reverse so-far-rev)
      (mt-c-r-interim-pt-list-builder (cdr pt-l-l) 
				     u
				     (cons (mt-catmull-rom (car pt-l-l) u) 
					   so-far-rev))
      ))



(define (mt-cat-rom-surf pt-l-l u v)
  (mt-catmull-rom (mt-c-r-interim-pt-list-builder pt-l-l u '()) v))

;; That's it??



;; This is not a function, but an object, and it's a lot more efficient.
;; For best results, keep u uniform over many calls.

(define (mt-smart-crsurf pt-l-l)
  (let ( (points pt-l-l)
	 (interim-list (mt-c-r-interim-pt-list-builder pt-l-l 0.0 '()))
	 (old-u-chunk 0)
	 (this-u-chunk 0)
	 )

    (define (doit u v)
      (begin
	(set! this-u-chunk (mt-which-chunk u (+ (length (car pt-l-l)) 2)))
	(if (not (eq? this-u-chunk old-u-chunk))
	    (set! interim-list (mt-c-r-interim-pt-list-builder pt-l-l u '()))
	    )
	(mt-catmull-rom interim-list v)
	))
    
    (lambda (msg) (cond 
		   ( (eq? msg 'point) doit )
		   ))
	  
    ))










;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Parametric Volumes

;; Well, that other one was so easy, I just want to keep going!

;; Given a list of point-list-lists, interpolates them catmull-romishly.

;; This is a r3->r3 mapping -- deformations! So weird! So easy! I like scheme!


(define (mt-c-r-v-interim-pl-builder ptlll u v so-far)
  (if (eq? ptlll '())
      (reverse so-far)
      (mt-c-r-v-interim-pl-builder (cdr ptlll) u v
				   (cons (mt-cat-rom-surf (car ptlll) u v) so-far))
      ))


(define (mt-cat-rom-vol ptlll u v w)
  (mt-catmull-rom (mt-c-r-v-interim-pl-builder ptll u v '()) w))




;; This is the efficient ffd object version.
;; For best results, vary u and v least and w most. 


(define (mt-smart-crvol ptlll)
  (let ( (points ptlll)
	 (interim-list (mt-c-r-v-interim-pl-builder ptlll 0.0 0.0 '()))
	 (old-u-chunk 0)
	 (old-v-chunk 0)
	 (this-u-chunk 0)
	 (this-v-chunk 0)
	 )

    (define (doit u v w)
      (begin
	(set! this-u-chunk (mt-which-chunk u (+ (length (car (car ptlll))) 2)))
	(set! this-v-chunk (mt-which-chunk v (+ (length      (car ptlll))  2)))
	(if (not (and (eq? this-u-chunk old-u-chunk)
		      (eq? this-v-chunk old-v-chunk)))
	    (set! interim-list (mt-c-r-v-interim-pl-builder points u v '()))
	    )
	(mt-catmull-rom interim-list w)
	))
    
    (lambda (msg) (cond 
		   ( (eq? msg 'point) doit )
		   ))
	  
    ))












;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Re-sampling

;; These routines, given a point-list and an intrpolation method,
;; return a point-list generated from the two.


;; This routine takes a point-list with any number of points 
;; and returns a point-list with n points.

(define (mt-set-pl-length pl n)
  (let ( (result (make-vector n '()))
	 (dt (/ 1.0 n))
	 (t 0.0)
	 )
    (for 0 (- n 1) 1 
	 (lambda (i) 
	   (vector-set! result i (mt-catmull-rom pl t))
	   (set! t (+ t dt))
	   ))
    (vector->list result)
    ))




;; This routine keeps only every nth point in a given point-list

(define (mt-cull-pl pl n)
  (mt-cull-helper pl n 0 '()))



(define (mt-cull-helper pl n count so-far)
  (if (eq? pl '())
      (reverse so-far)
      (if (eq? (modulo count n) 0)
	  (mt-cull-helper (cdr pl) n (+ 1 count) (cons (car pl) so-far))
	  (mt-cull-helper (cdr pl) n (+ 1 count) so-far)
	  )
      ))


;; This routine does the same for each point list in a p-l-l

(define (mt-cull-pl-in-pll pll n)
     (mt-ptl-map pll (lambda (x) (mt-cull-pl x n))))

(define (mt-cull-pl-in-plll plll n)
     (mt-ptl-map plll (lambda (x) (mt-cull-pl-in-pll x n))))



;; This routine takes a point-list and 
;; adds copies of the first three points onto the end.

(define (mt-loop-pl pl)
  (append pl (list (car pl) (cadr pl))))





;; This routine takes a point-list-list and returns
;; the maximum number of points in any of the point-lists in it.

(define (mt-max-pl-length pll)
  (mt-max-pl-length-helper pll 0))

(define (mt-max-pl-length-helper pll so-far)
  (if (eq? pll '())
      so-far
      (mt-max-pl-length-helper (cdr pll) (max so-far (length (car pll))))
      ))
      







;; These functions are for use in making uncolored objects.
;; Given a point-list or point-list-list, they return a list of colors
;; of the same length.

(define (oi-make-col-pl pl col)
  (vector->list (make-vector (length pl) col)))

(define (oi-make-col-pll pll col)
  (oi-make-col-pll-helper pll col '()))

(define (oi-make-col-helper pll col so-far)
  (if (eq? pll '())
      (reverse so-far)
      (oi-make-col-helper (cdr pll) 
			  col
			  (cons (oi-make-col-pl (car pll) col) so-far))
      ))




