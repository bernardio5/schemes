


;; The map object uses the idea that a "field" is a way of mapping
;; one vector space onto another. 

;; With this in mind, the map object takes a list of field source
;; particles and uses them to compute a field vector for any given input 
;; point.

;; for me, this is just a way to make freaky arbitrary coordinate system
;; transformations. You may find other uses.

(define (make-field-map)
  (let ( (source-positions '())
	 (source-vals '())
	 
	 (dif '())
	 (len 0)
	 (temp-f '())
	 (cum-f '())
	 )
    
    ;; given a position and strength, add them to the list.
    (define (add-pt p s) 
      (begin
	(set! source-positions (cons p source-positions))
	(set! source-vals (cons s source-vals))
	))


    (define (xform-scalars-helper-guy pos vals so-far p)
      (if (eq? pos '())
	  so-far
	  (begin
	    (set! dif (v-sub p (car pos)))
	    (set! len (v-length dif))
	    (if (< (abs len) 0.001)
		(set! len 1000000.0)
		(set! len (/ 1.0 len))
		)
	    (set! temp-f (sc-mult dif (* (car vals) len len)))
	    (xform-scalars-helper-guy (cdr pos)
				      (cdr vals)
				      (v-add so-far temp-f) 
				      p)
	    )))


    ;; given a position, find the field strength
    ;; This routine assumes that the field strengths are scalars.
    (define (xform-scalars p)
      (xform-scalars-helper-guy source-positions 
				source-vals
				'(0.0 0.0 0.0) 
				p))

    (lambda (msg)
      (cond ( (eq? msg 'addpt) add-pt)
	    ( (eq? msg 'xform) xform-scalars)
	    ))

    ))








(define (make-cross-field-map)
  (let ( (source-positions '())
	 (source-vals '())
	 
	 (dif '())
	 (fdir '())
	 (len 0)
	 (temp-f '())
	 (cum-f '())
	 )
    
    ;; given a position and strength, add them to the list.
    ;; positions and strengths are both vec3's 
    (define (add-pt p s) 
      (begin
	(set! source-positions (cons p source-positions))
	(set! source-vals (cons s source-vals))
	(set! num-sources (+ num-sources 1))
	))


    (define (xform-cross-helper-guy pos vals so-far p)
      (if (eq? pos '())
	  so-far
	  (begin
	    (set! dif (v-sub p (car pos)))
	    (set! fdir (v-cross dif (car vals)))
	    (set! len (v-length fdir))
	    (if (< (abs len) 0.00001)
		(set! len 100000.0)
		(set! len (/ 1.0 len))
		)
	    (set! temp-f (sc-mult fdir (* len len)))
	    (xform-cross-helper-guy (cdr pos)
				      (cdr vals)
				      (v-add so-far fdir)
				      p)
	    )))

    ;; given a position, find the field strength
    ;; This routine assumes that the field strengths are scalars.
    (define (xform-scalars p)
      (xform-scalars-helper-guy source-positions source-vals '(0.0 0.0 0.0) p)
      )

    (lambda (msg)
      (cond ( (eq? msg 'addpt) add-pt)
	    ( (eq? msg 'xform) xform-scalars)
	    ))
    ))












;; This version is formulated to do metaballs well.

(define (field-obj)
  (let* ( (sources '())
	  (charges '())
	  
	  (dif 0.0)
	  )

    (define (add-charge p s)
      (begin
	(set! sources (cons p sources))
	(set! charges (cons s charges))
	))

    (define (single-val pt s p0)
      (begin
	(set! dif (v-length (v-sub p0 pt)))
	(if (> (abs dif) 0.0001)
	    (set! dif (/ 1.0 dif))
	    (set! dif 10000.0))
	(* s dif dif)
	))
	

    (define (figure-charge p0 s-list c-list so-far)
      (if (eq? s-list '())
	  so-far
	  (figure-charge p0 
			 (cdr s-list)
			 (cdr c-list)
			 (+ so-far
			    (single-val p0 (car c-list) (car s-list))
			    ))
	  ))


    (define (start-figure p0)
      (figure-charge p0 sources charges 0.0))

    (lambda (msg)
      (cond ( (eq? msg 'add) add-charge)
	    ( (eq? msg 'figure) start-figure)
	    ( (eq? msg 'max-zeros) (length sources))
	    ))

    ))









