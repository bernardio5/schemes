









;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; This object supports trajectories.
;; Trajectories are lines. 

(define (oi-traj-obj n-tracks max-pts)
  (let ( (n-t n-tracks)
	 (m-p max-pts)
	 (track-pts (make-vector (* n-tracks max-pts) '()))
	 (track-cols (make-vector n-tracks '(1.0 1.0 1.0)))   ;; color of nth track
	 (n-t-p (make-vector n-tracks 0))     ;; num pts in track n
	 (spare '())
	 (colorOn 1)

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


    ;; output the list of points-- don't output parts of the list
    ;; that are not user's data.
    (define (pt-print n)             ;; for initial call, use n=0
      (if (< n (* m-p n-t))
	  (begin
	    (set! spare (vector-ref track-pts n))
	    (if (not (eq? spare '()))      ;; don't output unset points.
		(oi-puts (string-append (v3-s spare) ","))
		)
	    (pt-print (+ 1 n))      ;; do next even if you didn't print this one.
	    )))



    ;; output ALL of the list of colors
    (define (col-print n)     ;; for initial call , use n=0.
      (if (< n n-t)
	  (begin
	    (oi-puts (string-append (v3-s (vector-ref track-cols n)) ","))
	    (col-print (+ 1 n))
	    )))



    ;; output line indices 
    ;; Since we have skipped around in the "track-pts" array, 
    ;; the job here will be relatively easy: output the natural numbers
    ;; in order, interspersed with "-1"'s to mark trajectory endings

    ;; for initial call, set n=0, t=0, sum=0.
    (define (in-print n t sum)
      (if (< t n-t)                      ;; if t=n-t, we're done
	  (if (< n (vector-ref n-t-p t)) ;; if n<num pts in this track, output index
	      (begin
		(oi-puts (string-append (n-s sum) ", "))
		(in-print (+ n 1) t (+ sum 1))
		)
	      (begin                     ;; otherwise end this track & start next
		(oi-puts "-1,")
		(in-print 0 (+ t 1) sum)
		)
	      )
	  ))
	    
    (define (col-in-print n)
      (if (< n n-t)
	  (begin
	    (oi-puts (string-append (number->string n) ","))
	    (col-in-print (+ 1 n))
	    )))


    (define (color-switch x) (set! colorOn x))

    (define (reciter)
      (begin
	(oi-puts "Separator {     # oi-tri-obj output begin")
	(oi-indent++)
	
	  (if (eq? colorOn 1)
	      (begin
		(oi-puts "Material {")
		(oi-indent++)
		(oi-puts (string-append "ambientColor " (v3-s ambc)))
		(oi-puts (string-append "diffuseColor ["))
		(col-print 0)
		(oi-puts "]")
		(oi-puts (string-append "specularColor " (v3-s spc)))
		(oi-puts (string-append "emissiveColor " (v3-s emc)))
		(oi-puts (string-append "shininess " (n-s shin)))
		(oi-puts (string-append "transparency " (n-s trns)))
		(oi-indent--)
		(oi-puts "}")
		(oi-puts "MaterialBinding { value PER_FACE_INDEXED }")
		))

	  (oi-puts "Coordinate3 {")
	  (oi-indent++)
	  (oi-puts "point [")
	  (pt-print 0)
	  (oi-puts "]")
	  (oi-indent--)
	  (oi-puts "}")


	  (oi-puts "IndexedLineSet {")
	  (oi-indent++)
	  (oi-puts "coordIndex [")
	  (in-print 0 0 0)
	  (oi-puts "]")
	  (if (eq? colorOn 1)
	      (begin
		(oi-puts "materialIndex [")
		(col-in-print 0)
		(oi-puts "]")
		))
	  (oi-indent--)
	  (oi-puts "}")

	(oi-indent--)
	(oi-puts "}               # oi-tri-obj output end")
	))



    (lambda (msg)
      (cond ( (eq? msg 'addpt) addpt )
	    ( (eq? msg 'setcol) setcol )
	    ( (eq? msg 'colorSwitch) color-switch )
	    ( (eq? msg 'recite) (reciter) )
	    ))

    ))












;; This routine takes a list of point-lists and throws them into a 
;; trajectory object (see above).
;; "colors" is a list of colors, one for each track.

;; This version DOES NOT write anything to any file; it instead returns
;; the trajectory object, which can then be displayed or recited.


(define (oi-pll->tracks points colors)
  (let ( (traj (oi-traj-obj (length points) (mt-max-pl-length points)))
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
      (if (eq? cols '())
	  ((traj 'colorSwitch) 0)
	  (col-loader cols 0)
	  )
      traj
      )))




;; Same thing, but all tracks are drawn white.
;; No list of colors=> black and white output.

(define (oi-pll->uncolored-tracks lists)
  (oi-pll->tracks lists '())
  )



;; Same thing, but all tracks have color "col".

(define (oi-pll->mono-tracks lists col)
  (lambda (msg)
    ((oi-pll->tracks lists (mt-make-ptl (length lists) col)) 'recite)
    ))







;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; TRIANGLE STRIPS


;; This object is patterned after the "tstrip" object in OpenGL and
;; OpenInventor (but not VRML): The first three vertices define a triangle,
;; and each vertex after that, plus the last two from the last polygon, 
;; define each succeeding triangle.
;; To begin a new triangle strip, send the 'newstrip before adding the 
;; first vertex in the new strip.

;; Each vertex has a color associated with it-- this color goes into the
;; "diffuse" component of the material specification. You can specify 
;; a single value for the other color components.

;; The tstrip method of specifying polygons generates only 33% of the
;; of the information generated by "oi-tri-obj"'s. However, the color info
;; takes up this saved space, so objects end up being about the same size,
;; and the output text is larger.

(define (oi-ctstrip-obj ntris)
  (let ((ptdata (make-vector (* 2 ntris) '()))
	(cldata (make-vector (* 2 ntris) '()))
	(nsdata (make-vector (* 2 ntris) 0))
	(nextpt 0)
	(maxpts (* 3 ntris))
	(nt ntris)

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
	  (vector-set! nsdata nextpt 1)
	  ))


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

    (define (addpt pt col)
      (if (< nextpt maxpts)
	  (begin
	    (vector-set! ptdata nextpt pt)
	    (vector-set! cldata nextpt col)
	    (set! nextpt (+ 1 nextpt))
	    )
	  (display "error: oi-triangles: too many points.")
	  ))


    (define (pt-print n)
      (if (< n (- nextpt 1))
	  (begin
	    (oi-puts (string-append (v3-s (vector-ref ptdata n)) ","))
	    (pt-print (+ 1 n))
	    )
	  (oi-puts (v3-s (vector-ref ptdata (- nextpt 1))))
	  ))

    (define (col-print n)
      (if (< n (- nextpt 1))
	  (begin
	    (oi-puts (string-append (v3-s (vector-ref cldata n)) ","))
	    (col-print (+ 1 n))
	    )
	  (oi-puts (v3-s (vector-ref cldata (- nextpt 1))))
	  ))



    (define (in-print n)
      (if (< n nextpt)
	  (if (eq? (vector-ref nsdata n) 1)
	      (in-print (+ n 2)) ;; this vertex is the first of a new tstrip 
	      (begin
		(if (odd? n)
		    (oi-puts (string-append (n-s (- n 1)) ", "
					    (n-s (- n 2)) ", "
					    (n-s (- n 0)) ", -1,"))
		    (oi-puts (string-append (n-s (- n 2)) ", "
					    (n-s (- n 1)) ", "
					    (n-s (- n 0)) ", -1,"))
		    )
		(in-print (+ n 1))
		))
	  
	  ))
   

    (define (reciter)
      (begin
	(oi-puts "Separator {     # oi-tri-obj output begin")
	(oi-indent++)
	
	  (oi-puts "Material {")
	  (oi-indent++)
	  (oi-puts (string-append "ambientColor " (v3-s ambc)))
	  (oi-puts (string-append "diffuseColor ["))
	  (col-print 2)
	  (oi-puts "]")
	  (oi-puts (string-append "specularColor " (v3-s spc)))
	  (oi-puts (string-append "emissiveColor " (v3-s emc)))
	  (oi-puts (string-append "shininess " (n-s shin)))
	  (oi-puts (string-append "transparency " (n-s trns)))
	  (oi-indent--)
	  (oi-puts "}")

	  (oi-puts "Coordinate3 {")
	  (oi-indent++)
	  (oi-puts "point [")
	  (pt-print 0)
	  (oi-puts "]")
	  (oi-indent--)
	  (oi-puts "}")

	(oi-puts "ShapeHints { vertexOrdering COUNTERCLOCKWISE }")
	(oi-puts "MaterialBinding { value PER_VERTEX_INDEXED }")

	  (oi-puts "IndexedFaceSet {")
	  (oi-indent++)
	  (oi-puts "coordIndex [")
	  (in-print 2)
	  (oi-puts "]")
	  (oi-puts "materialIndex [")
	  (in-print 2)
	  (oi-puts "]")
	  (oi-indent--)
	  (oi-puts "}")

	(oi-indent--)
	(oi-puts "}               # oi-tri-obj output end")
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

(define (oi-pll->ribbon p-l-l colors)
  (let ( (ribbons (oi-ctstrip-obj (* (length p-l-l) (length (car p-l-l)))))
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

(define (oi-pll->b-w-ribbon p-l-l)
  (oi-pll->ribbon p-l-l (oi-make-col-pl p-l-l (list 1.0 1.0 1.0))))


;; Same thing, but in one color.

(define (oi-pll->mono-ribbon p-l-l col)
  (lambda (msg)
    ((oi-pll->ribbon p-l-l (oi-make-col-pl p-l-l col)) 'recite)
  ))







;; This routine takes a p-l-l and returns a sheet of triangles.
;; WARNING! All of the point-lists in the given p-l-l must contain 
;; the same number of points!

;; The color-p-l-l argument is a point-list-list that specifies a
;; color for each point in "p-l-l".


(define (oi-pll->sheet p-l-l color-p-l-l)
  (let ( (strips (oi-ctstrip-obj (* (length p-l-l) (mt-max-pl-length p-l-l))))
	 (points p-l-l)
	 (colors color-p-l-l)
	 )


    (define (pt-loader pta ptb cola colb)
      (begin 
	((strips 'addpt) pta cola)
	((strips 'addpt) ptb colb)
	))

    (define (pt-l-loader pt-la pt-lb cola colb)
      (if (not (eq? pt-la '()))
	  (begin
	    (pt-loader (car pt-la) (car pt-lb) (car cola) (car colb))
	    (pt-l-loader (cdr pt-la) (cdr pt-lb) (cdr cola) (cdr colb))
	    )))

    ;; call with count=0
    (define (pt-l-l-loader pt-l-l cs count)
      (if (and (> (length pt-l-l) 1) (> (length cs) 1))
	  (begin
	    ((strips 'newstrip))
	    (pt-l-loader (car pt-l-l) (cadr pt-l-l) (car cs) (cadr cs))
	    (pt-l-l-loader (cdr pt-l-l) (cdr cs) (+ count 1))
	  
	    )))

    (pt-l-l-loader points colors 0)

    strips
    ))


;; Same thing, but in black and white.

(define (oi-pll->b-w-sheet pll)
  (oi-pll->sheet pll (oi-make-col-pll pll '(1.0 1.0 1.0))))


;; Same thing, but in a single color.

(define (oi-pll->mono-sheet pll col)
  (oi-pll->sheet pll (mt-dupe-ptll pll col)))


























