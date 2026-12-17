
;; To make polygons, you need to organize a lot of data very tightly.
;; These routine allow you to use the point-list objects as input
;; to very simple functions that return objects that organize the data
;; for you.




;; These routines convert a point-list into a list of vectors,
;; suitable input for a "set-mfield-values!" routine. Hate Ivy. 

(define (iv-vectorize-pl pl)
  (iv-vectorize-pl-helper pl '()))

(define (iv-vectorize-pl-helper pl so-far)
  (if (eq? pl '())
      (reverse so-far)
      (iv-vectorize-pl-helper (cdr pl) (cons (list->vector (car pl)) so-far))
      ))







;; This object is just like an "oi-traj-obj", but it
;; creates nodes out of ivy calls instead of using text files.


(define (iv-traj-obj n-tracks max-pts)
  (let ( (n-t n-tracks)
	 (m-p max-pts)
	 (track-pts (make-vector (* n-tracks max-pts) '()))
	 (track-cols (make-vector n-tracks '(1.0 1.0 1.0)))   ;; color of nth track
	 (n-t-p (make-vector n-tracks 0))     ;; num pts in track n
	 (spare '())

	 ;; default color components	   
	 ;; The values set here are the VRML defaults.
	 (ambc '(0.2 0.2 0.2))
	 (spc '(0.0 0.0 0.0))
	 (emc '(0.0 0.0 0.0))
	 (shin 0.2)
	 (trns 0)
	 )

    ;; add a point to trajectory number "which-tr"
    (define (addpt which-tr x y z)
      (let ( (this-tr-ct (vector-ref n-t-p which-tr))
	     )
	(if (< (- this-tr-ct 1) m-p)
	    (begin
	      (vector-set! track-pts 
			   (+ (* which-tr m-p) this-tr-ct)
			   (list x y z))
	      (vector-set! n-t-p which-tr (+ 1 this-tr-ct))
	    )
	  (display (string-append "oi-traj-obj:: too many points in track "
				  (n-s which-tr)))
	  )))


    ;; set a track's color
    (define (setcol which-tr r g b)
      (vector-set! track-cols which-tr (list r g b)))


    ;; Convert the vector full of positions into one long point-list.
    ;; what a waste! but it's the only way to avoid having to rewrite
    ;; all the other stuff. Plus you want to be able to put in points 
    ;; any old way... i guess...
    (define (points-convert)
      (begin
	(define result '())
	(for 0 n-t 1 
	     (lambda (tr)
	       (begin
		 (define n-pts (- (vector-ref n-t-p tr) 1))
		 (for 0 n-pts 1
		      (lambda (i)
			(set! result
			      (cons (vector-ref track-pts (+ (* tr m-p) i))
				    result))
			))
		 )))
	(reverse result)
	))


    (define (make-pt-indices)
      (begin
	(define result '())
	(define count 0)
	(for 0 n-t 1
	     (lambda (tr)
	       (begin
		 (define limit (- (vector-ref n-t-p tr) 1))
		 (for 0 limit 1
		      (lambda (i)
			(set! result (cons count result))
			(set! count (+ 1 count))
			))
		 (set! result (cons SO_END_FACE_INDEX result))
		 )))
	(reverse result)
	))


    (define (make-col-indices)
      (begin
	(define result '())
	(define count 0)
	(for 0 n-t 1
	     (lambda (tr)
	       (begin
		 (set! result (cons count result))
		 (set! count (+ 1 count))
		 )))
	(reverse result)
	))


    (define (reciter)
      (begin
	(set! n-t (- n-t 1))

	(define root (new-SoSeparator))
	(-> root 'ref)

	(define col (new-SoMaterial))
	(-> (-> col 'ambientColor) 'setValue  (car ambc) (cadr ambc) (caddr ambc))
	(set-mfield-values! (-> col 'diffuseColor) 0 
			    (iv-vectorize-pl (vector->list track-cols)))
	(-> (-> col 'specularColor) 'setValue  (car spc) (cadr spc) (caddr spc))
	(-> (-> col 'emissiveColor) 'setValue  (car emc) (cadr emc) (caddr emc))
	(-> (-> col 'shininess) 'setValue  shin)
	(-> (-> col 'transparency) 'setValue trns)
	(-> root 'addChild col)

	(define mb (new-SoMaterialBinding))
	(->  (-> mb 'value) 'setValue SoMaterialBinding::PER_FACE_INDEXED)
	(-> root 'addChild mb)
	
	(define cord (new-SoCoordinate3))
	(set-mfield-values! (-> cord 'point) 0
			    (iv-vectorize-pl (points-convert)))
	(-> root 'addChild cord)

	(define trajs (new-SoIndexedLineSet))
	(set-mfield-values! (-> trajs 'coordIndex) 0 
			    (make-pt-indices))
	(set-mfield-values! (-> trajs 'materialIndex) 0
			    (make-col-indices))
	(-> root 'addChild trajs)

	root
	))

    (lambda (msg)
      (cond ( (eq? msg 'addpt) addpt )
	    ( (eq? msg 'setcol) setcol )
	    ( (eq? msg 'recite) (reciter) )
	    ))

    ))





;; This routine takes a list of point-lists and throws them into a 
;; trajectory object (see above).
;; "colors" is a list of colors, one for each track.

;; This version DOES NOT write anything to any file; it instead returns
;; the trajectory object, which can then be displayed or recited.


(define (iv-pll->tracks points colors)
  (let ( (traj (iv-traj-obj (length points) (mt-max-pl-length points)))
	 (data points)
	 (cols colors)
	 )

    (define (pt-loader pt which)
      ((traj 'addpt) which (car pt) (cadr pt) (caddr pt)))


    (define (pt-l-loader pt-l which)
      (if (not (eq? pt-l '()))
	  (begin
	    (pt-loader (car pt-l) which)
	    (pt-l-loader (cdr pt-l) which)
	    )))

    ;; call with count=0. Loads all the points.
    (define (pt-l-l-loader pt-l-l count)
      (if (not (eq? pt-l-l '()))
	  (begin
	    (pt-l-loader (car pt-l-l) count)
	    (pt-l-l-loader (cdr pt-l-l) (+ count 1))
	    )))


    ;; again, call with count=0. Loads all the colors.
    (define (col-loader col-l count)
      (if (not (eq? col-l '()))
	  (begin
	    ((traj 'setcol) count 
			    (car (car col-l)) 
			    (cadr (car col-l))
			    (caddr (car col-l)))
	    (col-loader (cdr col-l) (+ count 1))
	    )))

    (begin
      (pt-l-l-loader points 0)
      (col-loader cols 0)
      traj
      )))



;; Same thing, but all tracks are drawn white.
;; No list of colors=> black and white output.

(define (iv-pll->b-w-tracks lists)
  (iv-pll->tracks lists (mt-dupe-ptl lists (list 1.0 1.0 1.0))))



;; Same thing, but all tracks have color "col".

(define (iv-pll->mono-tracks lists col)
  (iv-pll->tracks lists (mt-dupe-ptl lists col)))











;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; TRIANGLE STRIPS

;; This is the base object for the iv_* viz objects "ribbons" and "sheets".
;; Unlike its oi_* counterpart, it does actually use the triangle strip
;; node type, since "iv_*" doesn't need to support VRML 1.0.

;; Well, that didn't work, so I'm going back to the indexed face set.
;; Talk about crappy documentation- I can't even find example code that
;; uses by-vertex colored triangle strips. Secretive b*stards.

;; The interface is exactly the same, though; the single argument is the
;; number of triangle strips 

(define (iv-ctstrip-obj ntris)
  (let ((ptdata (make-vector (* 2 ntris) '()))
	(cldata (make-vector (* 2 ntris) '()))
	(nsdata (make-vector (* 2 ntris) 0))
	(nextpt 0)
	(maxpts (* 3 ntris))
	(nt ntris)
	(strip-count 0)

	;; default color components	   
	;; The values set here are the VRML defaults.
	(ambc '(0.2 0.2 0.2))
	(spc '(0.0 0.0 0.0))
	(emc '(0.0 0.0 0.0))
	(shin 0.2)
	(trns 0)
	)

    ;; mark the next vertex as one beginning a new triangle strip.
    (define (newstrip)
      (if (not (eq? nextpt 0))
	  (begin
	    (vector-set! nsdata nextpt 1)
	    (set! strip-count (+ 1 strip-count))
	    ))
      )

    ;; routines to set the default color components.
    (define (set-amb a)
      (set! ambc a))
    (define (set-spc a)
      (set! spc a))
    (define (set-emc a)
      (set! emc a))
    (define (set-shin a)
      (set! shin a))
    (define (set-trns a)
      (set! trns a))

    ;; Add a point to the current triangle strip
    (define (addpt pt col)
      (if (< nextpt maxpts)
	  (begin
	    (vector-set! ptdata nextpt pt)
	    (vector-set! cldata nextpt col)
	    (set! nextpt (+ 1 nextpt))
	    )
	  (display "error: iv-triangle-strip: too many points.")
	  ))


    ;; convert all the coordinate data to one long point-list
    ;; use this routine for converting both coordinate and color data
    (define (data-convert data-vec)
      (begin
	(define result '())
	(define n-t (- nextpt 1))
	(for 0 n-t 1
	     (lambda (i)
	       (begin
		 (tg i)
		 (set! result (cons (list->vector (vector-ref data-vec i))
				    result))
		 (if (eq? 1 (vector-ref nsdata i))
		     (set! result (cons (list->vector (vector-ref data-vec i))
					result))
		     )
		 )))
	(tg (reverse result))
	(reverse result)
	))


    (define (make-pt-indices)
      (let ( (result '())
	     (n-pts (- nextpt 1))
	     )

	(for 2 n-pts 1
	     (lambda (n)
	       (if (not (or (eq? (vector-ref nsdata (+ n 0)) 1)
			    (eq? (vector-ref nsdata (+ n -1)) 1)
			    (eq? (vector-ref nsdata (+ n -2)) 1)))
		   (if (odd? n)
		       (set! result (append (list -1 (- n 0) (- n 2) (- n 1))
					    result))
		       (set! result (append (list -1 (- n 0) (- n 1) (- n 2))
					    result))
		       )
		   )
	     ))
	(tg (reverse result))
	(reverse result)
	))


    ;; Why these particular indices? They work?
    (define (make-col-indices)
      (begin 
	(define result '())
	(define n-pts (- nextpt 1))
	(for 0 n-pts 1
	     (lambda (i)
	       (begin
		 (if (eq? (vector-ref nsdata i) 1)
		     (set! result (cons -1 (cons i result)))
		     (set! result (cons i result))
		     )
		 )))
	(reverse result)
	))



    ;; Here's where we make the actual open-inventor nodes.
    ;; The root (called "root") is a separator. All the other nodes are its
    ;; immediate children (depth of tree=2). List of children in order:
    ;;   SoMaterial, SoShapeHints, SoMaterialBinding, SoCoordinate3, SoIndexedLineSet.
    ;; Bug Dr. Yagel if you can't find their man pages.
    ;; As to documantation for thier IvyScm syntax equivalents, 
    ;; forget it, I just used trial and error.		  

    (define (reciter)
      (begin
	(define root (new-SoSeparator))
	(-> root 'ref)

	(define col (new-SoMaterial))
	(-> (-> col 'ambientColor) 'setValue  (car ambc) (cadr ambc) (caddr ambc))
        (set-mfield-values! (-> col 'diffuseColor) 0 
                            (data-convert cldata))
        (-> (-> col 'specularColor) 'setValue  (car spc) (cadr spc) (caddr spc))
        (-> (-> col 'emissiveColor) 'setValue  (car emc) (cadr emc) (caddr emc))
        (-> (-> col 'shininess) 'setValue  shin)
        (-> (-> col 'transparency) 'setValue trns)
        (-> root 'addChild col)

        (define cord (new-SoCoordinate3))
        (set-mfield-values! (-> cord 'point) 0
			    (data-convert ptdata))
        (-> root 'addChild cord)


        (define sh (new-SoShapeHints))
	(-> (-> sh 'vertexOrdering) 'setValue SoShapeHints::COUNTERCLOCKWISE)
        (-> root 'addChild sh)

        (define mb (new-SoMaterialBinding))
	(-> (-> mb 'value) 'setValue SoMaterialBinding::PER_VERTEX_INDEXED)
        (-> root 'addChild mb)

        (define trajs (new-SoIndexedFaceSet))
	(set-mfield-values! (-> trajs 'coordIndex) 0 (make-pt-indices))
;;        (set-mfield-values! (-> trajs 'materialIndex) 0
;;                            (make-col-indices))
        (-> root 'addChild trajs)

        root
        ))




    (lambda (msg)
      (cond ( (eq? msg 'addpt) addpt )
	    ( (eq? msg 'newstrip) newstrip )
	    ( (eq? msg 'recite) (reciter) )
	    ( (eq? msg 'set-ambient) set-amb )
	    ( (eq? msg 'set-specular) set-spc )
	    ( (eq? msg 'set-emissive) set-emc )
	    ( (eq? msg 'set-shininess) set-shin )
	    ( (eq? msg 'set-transparency) set-trns )
	    ))

    ))



;; This routine takes a p-l-l and a list of colors
;; and makes ribbons of triangles that follow the point-list
;; paths. "colors" should be a list containing one color
;; for each ribbon-- one color per point-list in the point-list-list.

;; WARNING! Each pair of point-lists must contain the same 
;; number of points!

;; Returns an object that can be "display"'ed.

(define (iv-pll->ribbon p-l-l colors)
  (let ( (ribbons (iv-ctstrip-obj (* (length p-l-l) (length (car p-l-l)))))
	 (cols colors)
	 (data p-l-l)
	 )

    (define (pt-loader pta ptb col)
      (begin 
	((ribbons 'addpt) pta col)
	((ribbons 'addpt) ptb col)
	))

    (define (pt-l-loader pt-la pt-lb col)
      (if (and (not (eq? pt-la '()))
	       (not (eq? pt-lb '())))
	  (begin
	    (pt-loader (car pt-la) (car pt-lb) col)
	    (pt-l-loader (cdr pt-la) (cdr pt-lb) col)
	    )))

    ;; call with count=0
    (define (pt-l-l-loader pt-l-l cs count)
      (if (> (length pt-l-l) 1)
	  (begin
	    ((ribbons 'newstrip))
	    (pt-l-loader (car pt-l-l) (cadr pt-l-l) (car cs))
	    (pt-l-l-loader (cdr (cdr pt-l-l)) (cdr cs) (+ count 1))
	    )))

    (pt-l-l-loader data cols 0)
    ribbons
    ))


;; Same, but in black and white.

(define (iv-pll->b-w-ribbon p-l-l)
  (iv-pll->ribbon p-l-l (mt-dupe-ptl p-l-l (list 1.0 1.0 1.0))))


;; Same thing, but in one color.

(define (iv-pll->mono-ribbon p-l-l col)
  (iv-pll->ribbon p-l-l (mt-dupe-ptl p-l-l col)))









;; This routine takes a p-l-l and returns a sheet of triangles.
;; WARNING! All of the point-lists in the given p-l-l must contain 
;; the same number of points!

;; The colors argument is a point-list that specifies a
;; color for each track. This is unsatisfactory, but I'll fix it soon.


(define (iv-pll->sheet p-l-l color-p-l-l)
  (let ( (ribbons (iv-ctstrip-obj (* (length p-l-l) (length (car p-l-l)))))
	 (cols color-p-l-l)
	 (data p-l-l)
	 )

    (define (pt-loader pta ptb cola colb)
      (begin 
	((ribbons 'addpt) pta cola)
	((ribbons 'addpt) ptb colb)
	))

    (define (pt-l-loader pt-la pt-lb cola colb)
      (if (and (not (eq? pt-la '()))
	       (not (eq? pt-lb '())))
	  (begin
	    (pt-loader (car pt-la) (car pt-lb) (car cola) (car colb))
	    (pt-l-loader (cdr pt-la) (cdr pt-lb) (cdr cola) (cdr colb))
	    )))

    ;; call with count=0
    (define (pt-l-l-loader pt-l-l cs)
      (if (> (length pt-l-l) 1)
	  (begin
	    ((ribbons 'newstrip))
	    (pt-l-loader (car pt-l-l) (cadr pt-l-l) (car cs) (cadr cs))
	    (pt-l-l-loader (cdr pt-l-l) (cdr cs))
	    )))

    (pt-l-l-loader data cols)
    ribbons
    ))


;; Same thing, but in black and white.

(define (iv-pll->b-w-sheet pll)
  (iv-pll->sheet pll (mt-dupe-ptll pll '(1.0 1.0 1.0))))


;; Same thing, but in a single color.

(define (iv-pll->mono-sheet pll col)
  (iv-pll->sheet pll (mt-dupe-ptll pll col)))






