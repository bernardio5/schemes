

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Polygon objects

;; The "indexed face set" node type uses up to, 
;; count 'em, FOUR list nodes/objects: position, normal, 
;; color and texture. The lists can be "matched up" in
;; three different ways: 1) by-vertex 2) by-face/object
;; 3) automatically 4) using extra nodes.

;; How to support this kind of complexity?
;; Well, partially. These objects in this file will generate
;; sets of nodes instead of the usual single node/call.

;; The node sets will be encapsulated in separators to help
;; manage the complexity.



;; This first one is bare bones-- only triangles are allowed, no other info.
;; And you have to tell it how many triangles you want.

;; This is a highly inefficient object; no checking for duplication.
;; It runs fast and it was easy to write, though. Find yourself an
;; optimizer!

(define (oi-tri-obj ntris)
  (let ((ptdata (make-vector (* 3 ntris) '()))
	(nextpt 0)
	(maxpts (* 3 ntris))
	(nt ntris)
	)

    (define (addtri pt1 pt2 pt3)
      (if (< nextpt maxpts)
	  (begin
	    (vector-set! ptdata (+ nextpt 0) pt1)
	    (vector-set! ptdata (+ nextpt 1) pt2)
	    (vector-set! ptdata (+ nextpt 2) pt3)
	    (set! nextpt (+ 3 nextpt))
	    )
	  (display "error: oi-triangles: too many points.")
	  ))

    (define (pt-print n)
      (if (< n nextpt)
	  (begin
	    (oi-puts (string-append (v3-s (vector-ref ptdata n)) ","))
	    (pt-print (+ 1 n))
	    )
	  ))

    (define (in-print n)
      (if (< n nextpt)
	  (begin
	    (oi-puts (string-append (n-s n) ", "
				    (n-s (+ n 1)) ", "
				    (n-s (+ n 2)) ", -1,"))
	    (in-print (+ n 3))
	    )))
	  
	       

    (define (reciter)
      (begin
	(oi-puts "Separator {     # oi-tri-obj output begin")
	(oi-indent++)
	(oi-puts "ShapeHints { vertexOrdering COUNTERCLOCKWISE }")
	(oi-puts "Coordinate3 {")
	(oi-indent++)
	(oi-puts "point [")
	(pt-print 0)
	(oi-puts "]")
	(oi-indent--)
	(oi-puts "}")
	(oi-puts "IndexedFaceSet {")
	(oi-indent++)
	(oi-puts "coordIndex [")
	(in-print 0)
	(oi-puts "]")
	(oi-indent--)
	(oi-puts "}")
	(oi-indent--)
	(oi-puts "}               # oi-tri-obj output end")
	))

    (define (pd x) (display (vector-ref ptdata x)))

    (lambda (msg)
      (cond ( (eq? msg 'addtri) addtri )
	    ( (eq? msg 'recite) reciter )
	    ( (eq? msg 'data) pd)
	    ))
    ))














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
	    


    (define (reciter)
      (begin
	(oi-puts "Separator {     # oi-tri-obj output begin")
	(oi-indent++)
	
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

	  (oi-puts "Coordinate3 {")
	  (oi-indent++)
	  (oi-puts "point [")
	  (pt-print 0)
	  (oi-puts "]")
	  (oi-indent--)
	  (oi-puts "}")

	(oi-puts "MaterialBinding { value PER_PART }")

	  (oi-puts "IndexedLineSet {")
	  (oi-indent++)
	  (oi-puts "coordIndex [")
	  (in-print 0 0 0)
	  (oi-puts "]")
	  (oi-indent--)
	  (oi-puts "}")

	(oi-indent--)
	(oi-puts "}               # oi-tri-obj output end")
	))



    (lambda (msg)
      (cond ( (eq? msg 'addpt) addpt )
	    ( (eq? msg 'setcol) setcol )
	    ( (eq? msg 'recite) reciter )
	    ))

    ))












;; This object is a colored version of the first triangle object.
;; Turns out that having single triangles is pretty effective.

;; Again, no checking for duplication.

(define (oi-ctri-obj ntris)
  (let ((ptdata (make-vector (* 3 ntris) '()))
	(coldata (make-vector (* 3 ntris) '()))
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

    (define (addtri pt1 c1 pt2 c2 pt3 c3)
      (if (< nextpt maxpts)
	  (begin
	    (vector-set! ptdata (+ nextpt 0) pt1)
	    (vector-set! ptdata (+ nextpt 1) pt2)
	    (vector-set! ptdata (+ nextpt 2) pt3)
	    (vector-set! coldata (+ nextpt 0) c1)
	    (vector-set! coldata (+ nextpt 1) c2)
	    (vector-set! coldata (+ nextpt 2) c3)
	    (set! nextpt (+ 3 nextpt))
	    )
	  (display "error: oi-triangles: too many points.")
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


    (define (col-print n)
      (if (< n nextpt)
	  (begin
	    (oi-puts (string-append (v3-s (vector-ref coldata n)) ","))
	    (col-print (+ 1 n))
	    )
	  ))

    (define (pt-print n)
      (if (< n nextpt)
	  (begin
	    (oi-puts (string-append (v3-s (vector-ref ptdata n)) ","))
	    (pt-print (+ 1 n))
	    )
	  ))

    (define (in-print n)
      (if (< n nextpt)
	  (begin
	    (oi-puts (string-append (n-s n) ", "
				    (n-s (+ n 1)) ", "
				    (n-s (+ n 2)) ", -1,"))
	    (in-print (+ n 3))
	    )))
	       

    (define (col-in-print n)
      (if (< n nextpt)
	  (begin
	    (oi-puts (string-append (n-s n) ", "
				    (n-s (+ n 1)) ", "
				    (n-s (+ n 2)) ","))
	    (col-in-print (+ n 3))
	    )))
	
    (define (reciter)
      (begin
	(oi-puts "Separator {     # oi-ctri-obj output begin")
	(oi-indent++)
	
	  (oi-puts "Material {")
	  (oi-indent++)
	  (oi-puts (string-append "ambientColor ["))
	  (col-print 0)
	  (oi-puts "]")
	  (oi-puts (string-append "diffuseColor " (v3-s ambc)))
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
	  (in-print 0)
	  (oi-puts "]")
	  (oi-puts "materialIndex [")
	  (col-in-print 0)
	  (oi-puts "]")
	  (oi-indent--)
	  (oi-puts "}")

	(oi-indent--)
	(oi-puts "}               # oi-ctri-obj output end")
	))

    (define (pd x) (display (vector-ref ptdata x)))

    (lambda (msg)
      (cond ( (eq? msg 'addtri) addtri )
	    ( (eq? msg 'recite) reciter )
	    ( (eq? msg 'data) pd)
	    
	    ( (eq? msg 'set-ambient) set-amb )
	    ( (eq? msg 'set-specular) set-spc )
	    ( (eq? msg 'set-emissive) set-emc )
	    ( (eq? msg 'set-shininess) set-shin )
	    ( (eq? msg 'set-transparency) set-trns )
	    ))
    ))







;; This object uses the "point-list" and "point-list-list" formats that are
;; defined in "mt_pts.scm". It uses the point-list-list to generate a set 
;; of triangle strips representing the surface the p-l-l represents.

;; It's not really an object in and of itself; it returns a oi-ctstrip-obj.
;; The "tess" argument is the desired tesellation; the number of triangles
;; generated is 2*tess*tess.

;; I apologize for not supporting color right now.

(define (oi-pll-obj pt-list-list tess)
  (let* ( (points pt-list-list)
	  (result (oi-ctstrip-obj (* 2 tess tess)))
	  (del (/ 1.0 tess))
	  (left-pts '())
	  (rt-pts '())
	  (x '())
	  )

    (set! rt-pts (b-c-r-interim-pt-list-builder points 0.0 '()))
    (for 0.0 (- 1.0 del) del (lambda (u) (begin
	 (set! left-pts rt-pts)
	 (set! rt-pts (b-c-r-interim-pt-list-builder points (+ u del) '()))
	 (for 0.0 (- 1.0 del) del (lambda (v) (begin
	      (set! x (b-catmull-rom left-pts v))
	      ((result 'addpt) x '(1.0 1.0 1.0))
	      (set! x (b-catmull-rom rt-pts v))
	      ((result 'addpt) x '(1.0 1.0 1.0))
	      )))
	 ((result 'newstrip))
	 )))
    

    (lambda (msg)
      (cond ( (eq? msg 'recite) (result 'recite) )
	    ( (eq? msg 'uthere?) del )
	    ))
    ))