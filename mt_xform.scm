

;; these routines return matrices (see mt_matrix.scm)
;; that represent various transformations.


;; returns a mx representing a translation
;; or the origin by a vector v.
(define (mt-translation-mx v)
  (list (list 1.0 0.0 0.0 (- 0.0 (car v)))
	(list 0.0 1.0 0.0 (- 0.0 (cadr v)))
	(list 0.0 0.0 1.0 (- 0.0 (caddr v)))
	(list 0.0 0.0 0.0 1.0)))


;; returns a scaling matrix
(define (mt-scale-mx v)
  (list (list (car v) 0.0 0.0 0.0)
	(list 0.0 (cadr v) 0.0 0.0)
	(list 0.0 0.0 (caddr v) 0.0)
	(list 0.0 0.0 0.0 1.0)))



;; mx representing a rotation by "degrees"
;; about +x.
(define (mt-rot-x-mx degrees)
  (let ( (sn (dsin degrees))
	 (cs (dcos degrees))
	 )
  (list (list 1.0 0.0 0.0 0.0)
	(list 0.0 cs (- 0.0 sn) 0.0 0.0)
	(list 0.0 sn cs 0.0)
	(list 0.0 0.0 0.0 1.0)))


;; about +y
(define (mt-rot-y-mx degrees)
  (let ( (sn (dsin degrees))
	 (cs (dcos degrees))
	 )
  (list (list cs 0.0 sn 0.0)
	(list 0.0 1.0  0.0 0.0)
	(list (- 0.0 sn) 0.0 cs 0.0)
	(list 0.0 0.0 0.0 1.0)))



;; about +z 
(define (mt-rot-x-mx degrees)
  (let ( (sn (dsin degrees))
	 (cs (dcos degrees))
	 )
  (list (list cs (- 0.0 sn) 0.0 0.0)
	(list sn cs 0.0 0.0)
	(list 0.0 0.0 1.0 0.0)
	(list 0.0 0.0 0.0 1.0))))


;; shear matrices

(define (mt-shear-xy-mx x y)
  (list (list 1.0 0.0 x 0.0)
	(list 0.0 1.0 y 0.0)
	(list 0.0 0.0 1.0 0.0)
	(list 0.0 0.0 0.0 1.0)
	))

(define (mt-shear-xz x z)
  (list (list 1.0 x 0.0 0.0)
	(list 0.0 1.0 0.0 0.0)
	(list 0.0 z 1.0 0.0)
	(list 0.0 0.0 0.0 1.0)))

(define (mt-shear-yz-mx y z)
  (list (list 1.0 0.0 0.0 0.0)
	(list y 1.0 0.0 0.0)
	(list z 0.0 1.0 0.0)
	(list 0.0 0.0 0.0 1.0)))





;; this one takes a vector "axis" of rotation
;; and an angle (in degrees) or rotation and 
;; returns the equivalent mx.

(define (mt-rot-mx angle axis)
  (let* ( (len (/ 1.0 (v-length vec)))
	  (x (* (car vec) len))
	  (y (* (cadr vec) len))
	  (z (* (caddr vec) len))
	  (x2 (* x x))
	  (y2 (* y y))
	  (z2 (* z z))
	  (sn (dsin angle))
	  (cs (dcos angle))
	  (ncs (- 1.0 cs))
	  )
    (list (list (+ x2 (* (- 1.0 x2) cs))
		(+ (* x y ncs) (* z sn))
		(- (* x z ncs) (* y sn))
		0.0)
	  (list (- (* x y ncs) (* z sn))
		(+ y2 (* (- 1.0 y2) cs))
		(+ (* y z ncs) (* x sn))
		0.0)
	  (list (+ (* x z ncs) (* y sn))
		(- (* y z ncs) (* y sn))
		(+ z2 (* (- 1.0 z2) cs))
		0.0)
	  (list 0.0 0.0 0.0 1.0)
	  )
    ))
	





;; returns a mx representing the transformation
;; from eye-space to (image-space?)

;; WARNING::make yon!=hither. If you don't, you die.

(define (mt-perspective-mx view-angle hither yon)
  (let* ( (tn (dtan view-angle))
	  (yxt (* yon tn))
	  (a (/ yxt (- yon hither)))
	  (b (/ (* hither yxt) (- hither yon)))
	  )
    (list (list 1.0 0.0 0.0 0.0)
	  (list 0.0 1.0 0.0 0.0)
	  (list 0.0 0.0 a tn)
	  (list 0.0 0.0 b 0.0))
    ))





;; returns a mx representing  the xform from 
;; world-space to eye-space

(define (mt-eye-mx eyept coi tilt)
  (let* ((eye-move (mt-translation-mx eyept))
	 (view-dir (v-sub coi eyept))
	 (view-cross (v-cross '(0.0 0.0 -1.0) view-dir))
	 (rotmag (mt-rotation-mx tilt '(0.0 0.0 -1.0)))
	 (cross-len (v-length view-cross))
	 (view-len (v-length view-dir))
	 (view-rot '())  ;; mx that spins view-dir to -z
	 )
    (if (< cross-len 0.00001)
	(if (> (caddr view-dir) 0.0)
	    (set! view-rot 
		  (mt-rot-mx 180.0 '(0.0 1.0 0.0)))
	    (set! view-rot 'identity)
	    )
	(if (< rotmag 0.00001)
	    (set! view-rot 'identity)
	    (set! view-rot (mt-rot-mx 
			    (* 57.29577951 rotmag) 
			    view-cross))
	    ))
    (mx-mult view-rot eye-move)
    ))




;; combines transformation mxn a and b to a third,
;; single, equivalent mx.

(define (mt-combine-xform-mxn a b)
  (mx-mult a b))

;; applies a mx to a point-list
(define (mt-apply-xform-pl mx pl)
  (mt-apply-4x4-mx-ptl pl mx))

;; applies a mx to a point-list-list
(define (mt-apply-xform-pll mx pll)
  (mt-apply-4x4-mx-pll pll mx))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; FASTER HACKS

;; These routines are faster than mx-based transformations, 
;; so use them when mx transforms are not explicitly required.

;; They also work on non-3D data points, where the mx-based
;; versions crash.

;; scale by vector v.
(define (mt-scale-ptl pt-list v)
  (mt-ptl-map pt-list (lambda (p) (v-mult v p))))

(define (mt-scale-ptll pt-list v)
  (mt-ptll-map pt-list (lambda (p) (v-mult v p))))

(define (mt-scale-ptlll pt-list v)
  (mt-ptlll-map pt-list (lambda (p) (v-mult v p))))




;; translate by vector v
(define (mt-translate-ptl pt-list v)
  (mt-ptl-map pt-list (lambda (p) (v-add p v))))

(define (mt-translate-ptll pt-list v)
  (mt-ptll-map pt-list (lambda (p) (v-add p v))))

(define (mt-translate-ptlll pt-list v)
  (mt-ptlll-map pt-list (lambda (p) (v-add p v))))






;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; MAPPERS/APPLICATORS
;; all of these routines automatically assume that the
;; points to be transformed are 3D points. They actually
;; destroy any higher-dimensionality data they're given,
;; but the transformation operations given in this file
;; require exactly 3D points anyway.


;; arbitrary transformation by some 4x4 matrix of a point-list.
(define (mt-apply-4x4-mx-ptl pt-list mx)
  (mt-ptl-map pt-list 
	      (lambda (p) 
		(mx-v-mult mx (append (first-n p 3) 
				      (list 1))))))


;; same, but for point-list-lists.
(define (mt-apply-4x4-mx-pll pll mx)
  (mt-ptll-map pll 
	       (lambda (p) 
		 (mx-v-mult mx (append (first-n p 3) 
				       (list 1)))
		 )))


;; same, but for point-list-list-lists
(define (mt-apply-4x4-mx-plll plll mx)
  (mt-ptlll-map plll 
		(lambda (p)
		  (mx-v-mult mx (append (first-n p 3)
					(list 1)))
		  )))







;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; 3x3 mx transforms
;; don't know where you'd find one, but here you go.

;; arbitrary transformation by some 3x3 matrix.
;; For point-lists.
(define (mt-apply-3x3-mx-ptl pt-list mx)
  (mt-ptl-map pt-list 
	      (lambda (p) 
		(mx-v-mult mx (first-n p 3)))))


;; arbitrary transformation by some 3x3 matrix.
;; For point-list-lists.
(define (mt-apply-3x3-mx-ptll pll mx)
  (mt-ptll-map pll 
	      (lambda (p) 
		(mx-v-mult mx (first-n p 3)))))


;; arbitrary transformation by some 3x3 matrix.
;; For point-list-list-lists.
(define (mt-apply-3x3-mx-ptlll ptlll mx)
  (mt-ptlll-map ptlll 
	      (lambda (p) 
		(mx-v-mult mx (first-n p 3)))))










