

;; The polygon format is a special one that interacts well with both C
;; and Scheme. 
;;(define filename (list number-of-dims
;;		       number-of-points
;;		       (list->vector list-of-points)
;;		       number-of-polygons
;;		       index-list-size   ;; total number of polygons 
;;		       (list->vector list-of-polygons)
;;		       number-of-patches
;;                     max-patch-n-size
;;                     max-patch-m-size
;;		       list-of-patches
;;		       ))
;;
;; "filename" is the name of this file being written to. Include extensions.
;; "number-of-dims" is the number of reals in each vector. This lets you
;;    include color and normal and texture coords with each vertex.
;; "number-of-points" is the number of vertices in the file
;; a "point" is a (list->vector (list c1 c2 c3 c4 c5 ...))
;;      the list has a length of "number-of-dims"
;;
;; "number-of-polygons" duh
;; "index-list-size" = number of polygons + the number of vertices in all
;;                                            of the polygons.
;; a "polygon" is a (list->vector (list number-of-corners i1 i2 ...))
;; 
;; "number-of-patches" duh
;; "max-patch-n-size"/"max-patch-m-size" the maximum m and n of all the patches
;; a "patch" is a (vector->list (list m n (vector->list (list i1 ...))
;;                                        (vector->list (list i1 ...))
;; m vectors with n elements each 

;; call styles: ((it 'add-poly) poly-point-list)
;;              ((it 'add-patch) list-of-rows)
;;              ((it 'add-point) point)
;;              ((it 'vectorize))
;;              ((it 'save) filename)
;;              ((it 'load) filename)
;;              ((it 'nth-poly) n)
;;              ((it 'nth-patch) n)

                                     
(define (mt-pgl-builder)           
  (let ( (points '())
	 (polygons '())
	 (patches '())
	 (num-points 0)

	 (vectorized-points '())
	 (vectorized-polys '())
	 (vectorized-patches '())

	 (current-poly '())
	 (current-patch '())
		  
	 )

    (define (add-polygon point-list whichpt))

    (define (add-patch point-list-list))

    (define (add-point pt))

    (define (vectorize))

    (define (output))

    (lambda (msg) 
      (cond ( (eq? msg 'add-polygon) add-polygon)
	    ( (eq? msg 'add-patch) add-patch)
	    ( (eq? msg 'add-point) add-point)
	    ( (eq? msg 'vectorize) vectorize)
	    ( (eq? msg 'output) output)
	    ( (eq? msg 'load) load)
	    ))
    ))

;; converts the pgl-format data into a point-list-list


(define (mt-pgl->pll pgl)
  (let ( (verts (getnth pgl 3))
	 (point-count (getnth pgl 2))
	 (dim (getnth pgl 1))
	 (poly-count (getnth pgl 4))
	 (poly-vec (getnth pgl 5))
	 (a '())
	 (b '())
	 (ptl-a '())
	 (pgv '())
	 (pt-ct 0)
	 
	 )

    (define (make-a-point which)
      (begin
	(set! a (vector-ref verts which))
	(set! b '())
	(for (- dim 1) 0 -1 (lambda (k)
			      (set! b (cons (vector-ref a k) b))
			      ))
	b
	))


    (define (make-a-ptl which)
      (begin 
	(set! ptl-a '())
	(set! pgv (vector-ref poly-vec which))
	(set! pt-ct (vector-ref pgv 0))
	(for pt-ct 1 -1 (lambda (j)
             (set! ptl-a (cons (make-a-point (vector-ref pgv j))
			       ptl-a))
	     ))
	ptl-a
	))

    (define (make-a-ptll)
      (begin 
	(define ptll-a '())
	(for 1 poly-count 1 (lambda (i)
	     (set! ptll-a (cons (make-a-ptl i) ptll-a))
	     ))
	ptll-a
	))

    (make-a-ptll)
    ))
	
		     






(define (mt-pll->quad-pgl pll n)




;; this one converts a list of contour point-lists into 
;; 4-sided polygons. Each consecutive pair of point-lists
;; will generate n-1 polygons.

(define (mt-pll->quad-poly pll n)
  (let ( (result '())
	 (hoit '())
	 (toit '())
	 )

    (define (len-gt-1 a) (not (eq? (cdr a) '())))

    (define (conv-pair pla plb)
      (if (and (len-gt-1 pla) (lan-gt-1 plb))
	  (begin
	    (set! result (cons (list (cadr pla) 
				     (car pla) 
				     (car plb) 
				     (cadr plb))
			       result))
	    (conv-pair (cdr pla) (cdr plb))
	    )))

    (define (conv-all a)
      (if (len-gt-1 a) 
	  (begin
	    (set! toit hoit)
	    (set! hoit (mt-set-pl-length (cadr a) n))
	    (conv-pair hoit toit)
	    (conv-all (cdr a))
	    )))

    (set! hoit (mt-set-pl-length (car a) n))
    (conv-all pll)
    result
    ))




;; just like the first one, but this one makes triangles
;; instead of quadrillaterals. Just in case you have to
;; ensure planarity.

(define (mt-pll->quad-poly pll)
  (let ( (result '())
	 (hoit '())
	 (toit '())
	 )

    (define (len-gt-1 a) (not (eq? (cdr a) '())))

    (define (conv-pair pla plb)
      (if (and (len-gt-1 pla) (lan-gt-1 plb))
	  (begin
	    (set! result (cons (list (car pla) (car plb) (cadr plb))
			       (cons (list (cadr plb) (cadr pla) (car pla)) 
				     result)))
	    (conv-pair (cdr pla) (cdr plb))
	    )))

    (define (conv-all a)
      (if (len-gt-1 a) 
	  (begin
	    (set! toit hoit)
	    (set! hoit (mt-set-pl-length (cadr a) n))
	    (conv-pair hoit toit)
	    (conv-all (cdr a))
	    )))

    (set! hoit (mt-set-pl-length (car a) n))
    (conv-all pll)
    result
    ))







