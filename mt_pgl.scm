

;; Today, the .pgl format is mostly a transcription of .dxf.
;; However, .pgl will load into scheme easily.

;; This file gives you an object that allows easy access
;; into the contents of a .pgl, whatever they are.

;; The .pgl defines a list of "Entities, just like .dxf.
;; of special interest are "faces" which are squares in 3d, 
;; and "meshes", which are grids of points defining patches.

;; you can load multiple .dxf's into a single pgl-obj. why?

;; each .pgl can contain many of each entity. Each entity is 
;; a list of length 2; item 1 is a token naming the entity, 
;; and item 2 is the data of the entity.

;; THe data varies by entity type.



(define (pgl-obj fn)
  (let ( (filename fn)
	 (alldata '())
	 (patches-plll '())
	 (faces-pll '())
	 (lines-pll '())
	 (verts-pl '())
	 (num-patches 0)
	 )

    ;; all data in the pgl is organized into entities
    ;; this routine returns all the entities of a particular type.
    (define (cull-to-type type data so-far)
      (if (eq? data '())
	  (reverse so-far)
	  (if (eq? (car (car data)) type)
	      (cull-to-type type (cdr data) (cons (car data) so-far))
	      (cull-to-type type (cdr data) so-far)
	      )))

    (define (get-nth-of-type n type)
      (list-ref (cull-to-type type alldata '()) n))


    ;; returns "lst" with how-many entries cut off
    ;; from front
    (define (chop lst how-many)
      (if (eq? how-many 0) lst
	  (chop (cdr lst) (- how-many 1))))


    ;; returns first n components of lst
    (define (first-n-helper lst how-many so-far)
      (if (eq? how-many 0)
	  (reverse so-far)
	  (first-n-helper (cdr lst) (- how-many 1) (cons (car lst) so-far))
	  ))
    (define (first-n lst how-many)
      (first-n-helper lst how-many '()))


    ;; takes a point-list and returns a list of point-lists
    ;; made by chopping up "pl". Use so-far = '() when calling.
    (define (pl->pll row-len pl so-far)
      (if (< (length pl) row-len)
	  (reverse so-far)
	  (pl->pll row-len (chop pl row-len)
		   (cons (first-n pl row-len) so-far))
	  ))



    ;; return a list made of points whose '70 codes 
    ;; are equal to "sc". Cull the '70 codes also.
    (define (cull-points pl sc so-far)
      (if (eq? pl '())
	  (reverse so-far)
	  (if (eq? sc (car (car pl)))
	      (cull-points (cdr pl) sc (cons (cdr (car pl)) so-far))
	      (cull-points (cdr pl) sc so-far)
	      )))



    ;; returns the interpolatable points as a pll
    (define (patch->pll patch)
      (if (eq? patch '())
	  patch
	  (begin
	    (pl->pll (list-ref (cadr patch) 1) 
		     (cull-points (list-ref (cadr patch) 6) 80 '())
		     '())
	    )
	  ))
    
    
    ;; returns a pl containing all of the points in all of the polygons
    (define (set-face-points)
      (let ( (polys (cull-to-type 'face alldata '()))
	     (it '())
	     )
	(define (mine-face face-data so-far)
	  (if (eq? face-data '())
	      (reverse so-far)
	      (begin
		(set! it (cadr (car face-data)))
		(mine-face (cdr face-data)
			   (cons (list (list (list-ref it 1)
					     (list-ref it 2)
					     (list-ref it 3))
				       (list (list-ref it 4)
					     (list-ref it 5)
					     (list-ref it 6))
				       (list (list-ref it 7)
					     (list-ref it 8)
					     (list-ref it 9))
				       (list (list-ref it 10)
					     (list-ref it 11)
					     (list-ref it 12))
				       )
				 so-far))
		)))
	(set! faces-pll (mine-face polys '()))
	))


    ;; returns a pl containing all of the points in all of the polygons
    (define (set-line-points)
      (let ( (lines (cull-to-type 'line alldata '()))
	     (it '())
	     )
	(define (mine-lines line-data so-far)
	  (if (eq? line-data '())
	      (reverse so-far)
	      (begin
		(set! it (cadr (car line-data)))
		(mine-lines (cdr line-data)
			   (cons (list (list (list-ref it 0)
					     (list-ref it 1)
					     (list-ref it 2))
				       (list (list-ref it 3)
					     (list-ref it 4)
					     (list-ref it 5))
				       )
				 so-far))
		)))
	(set! lines-pll (mine-lines lines '()))
	))


    ;; returns a pl containing all of the points in all of the polygons
    (define (set-patch-points)
      (let ( (patches (cull-to-type 'mesh alldata '()))
	     )

	(define (mine-patches patch-data so-far)
	  (if (eq? patch-data '())
	      (reverse so-far)
	      (begin 
		(tg (length so-far))
		(mine-patches (cdr patch-data)
			      (cons (patch->pll (car patch-data)) so-far))
		)))

	(set! patches-plll (mine-patches patches '()))
	(set! num-patches (length patches-plll))
	))


    (define (load-it)
      (begin
       (load filename)
       (set! alldata pgl)
       (tg  (list "data loaded:" (length alldata) "items"))
       (set-line-points)
       (tg  "lines made")
       (set-face-points)
       (tg  "points made")
       (set-patch-points)
       (tg "pll's made")
       ))


    (define (nth-patch n) (list-ref patches-plll n))

    (lambda (msg)
      (cond ( (eq? msg 'load) load-it )
	    ( (eq? msg 'lines) lines-pll )
	    ( (eq? msg 'faces) faces-pll )
	    ( (eq? msg 'patches) nth-patch )
	    ( (eq? msg 'num-patches) num-patches )
	    ))
))