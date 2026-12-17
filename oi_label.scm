


;; A label is a type of display object; this means that
;; it must not do its thing until it is sent its "recite" message
;; by the "oi-recite" routine in "oi_display.scm".

;; Using labels, you can clutter up the screen with all sorts of
;; extraneous information-- coordinate axes, text, or whatever.







(define (oi-axis-obj lbx lby lbz lbht lx ly lz)
  (let ( (a (oi-text-label-obj lbx lbht (list lx 0.0 0.0)))
	 (b (oi-text-label-obj lby lbht (list 0.0 ly 0.0)))
	 (c (oi-text-label-obj lbz lbht (list 0.0 0.0 lz)))
	 )
      
    (lambda (msg)
      ((oi-xfsep
	(oi-xfsep
	 (oi-xlate (list 0.0 (* ly 0.5) 0.0))
	 (oi-scale (list 0.05 (* ly 0.5) 0.05))
	 (oi-cone)
	 )
	(oi-xfsep
	 (oi-xlate (list (* lx 0.5) 0.0 0.0))
	 (oi-scale (list (* lx 0.5) 0.05 0.05))
	 (oi-cube)
	 )
	(oi-xfsep
	 (oi-xlate (list 0.0 0.0 (* 0.5 lz)))
	 (oi-scale (list 0.05 0.05 (* 0.5 lz)))
	 (oi-cone)
	 )
	a
	b
	c
	) 'recite) 
      )))



;; Put the string "str" in letters of height "ht" at position "p"

(define (oi-text-label-obj str ht p)
  (lambda (msg)
    ((oi-sep
      (oi-xlate p)
      (oi-uscale (* 0.2 ht))
      (oi-ascii str)
      ) 'recite)
    ))
  



(define (oi-tag-obj str)
  (lambda (msg)
    (begin
      (display str)
      (newline)
      )))




;; a predefined gallery space 
;; walls are 8 "feet" high, room is 60x60 "feet".
;; y is up, x-origin is mid-wall, z-origin is on wall

(define (oi-gallery-obj ht pole door)
  (lambda (msg)
    (begin
      (if (eq? door 1)
	  (begin
	    (oi-puts "PerspectiveCamera { position -25.0 5.5 15.0 ")
	    (oi-puts "                    orientation 0 1 0 -1.0 }")
	    )
	  (begin 
	    (oi-puts "PerspectiveCamera { position 25.0 5.5 15.0 ")
	    (oi-puts "                    orientation 0 1 0 1.0 }")
	    ))

      (oi-puts "Separator {")

      (oi-puts "  Separator {")   ;; walls
      (oi-puts (string-append "  Scale { scaleFactor "
			      (v3-s (list 30.0 (* 0.5 ht) 1.0)) " }"))
      (oi-puts "    Material { emissiveColor 0.5 0.5 0.45 }")
      (oi-puts "    Translation { translation 0.0 1.0 -1.0 }")
      (oi-puts "    Cube { }")
      (oi-puts "    Translation { translation 0.0 0.0 62.0 }")
      (oi-puts "    Cube { } }")

      (oi-puts "  Separator {")   ;; walls
      (oi-puts (string-append "  Scale { scaleFactor "
			      (v3-s (list 1.0 (* 0.5 ht) 30.0)) " }"))
      (oi-puts "    Material { emissiveColor 0.5 0.5 0.45 }")
      (oi-puts "    Translation { translation -31.0 1.0 1.0 }")
      (oi-puts "    Cube { }")
      (oi-puts "    Translation { translation 62.0 0.0 .0 }")
      (oi-puts "    Cube { } }")

      (oi-puts "  Separator {")   ;; floor 
      (oi-puts "    Translation { translation 0.0 -1 30.0 } ")
      (oi-puts (string-append "    Scale { scaleFactor "
			      (v3-s (list 29.0 1.0 29.0)) " }"))
      (oi-puts "    Material { emissiveColor 0.5 0.5 0.45 } ")
      (oi-puts "    Cube { }")
      (oi-puts (string-append "    Translation { translation 0.0 "
			      (n-s (+ 2.0 ht)) "0.0 }"))
      (oi-puts "    Cube { } }")
      
      (if (eq? pole 'y)
	  (begin
	    (oi-puts "  Separator {")   ;; x-z origin pole
	    (oi-puts (string-append "    Scale { scaleFactor "
				    (v3-s (list  0.1 5.0 0.1)) " }"))
	    (oi-puts "    Cube { } }")
	    ))

      (oi-puts "  Separator {")   ;; doorframe 1
      (oi-puts "    Translation { translation  -30.0 3.5 10.0 } ")
      (oi-puts "    Scale { scaleFactor 1.0 3.5 2.0 }")
      (oi-puts "    Material { diffuseColor 0.1 0.1 0.1 } ")
      (oi-puts "    Cube { } }")

      (oi-puts "  Separator {    # doorway 1")  
      (oi-puts "    Translation { translation -30.0 3.3 10.0 } ")
      (oi-puts "    Scale { scaleFactor 1.1 3.2 1.8 }")
      (oi-puts "    Material { diffuseColor 0.9 0.9 0.9 } ")
      (oi-puts "    Cube { } }")

      (oi-puts "  Separator {   # doorknob 1") 
      (oi-puts "    Translation { translation -30.0 3.3 9.2 } ")
      (oi-puts "    Scale { scaleFactor 1.5 0.2 0.2 }")
      (oi-puts "    Material { diffuseColor 0.2 0.2 0.1 } ")
      (oi-puts "    Cube { } }")

      (oi-puts "  Separator {")   ;; doorframe 2
      (oi-puts "    Translation { translation  30.0 3.5 10.0 } ")
      (oi-puts "    Scale { scaleFactor 1.0 3.5 2.0 }")
      (oi-puts "    Material { diffuseColor 0.1 0.1 0.1 } ")
      (oi-puts "    Cube { } }")

      (oi-puts "  Separator {    # doorway 2")  
      (oi-puts "    Translation { translation 30.0 3.3 10.0 } ")
      (oi-puts "    Scale { scaleFactor 1.1 3.2 1.8 }")
      (oi-puts "    Material { diffuseColor 0.9 0.9 0.9 } ")
      (oi-puts "    Cube { } }")

      (oi-puts "  Separator {   # doorknob 2") 
      (oi-puts "    Translation { translation 30.0 3.3 9.2 } ")
      (oi-puts "    Scale { scaleFactor 1.5 0.2 0.2 }")
      (oi-puts "    Material { diffuseColor 0.2 0.2 0.1 } ")
      (oi-puts "    Cube { } }")

      (oi-puts "  }")
      )))



(define (oi-background)
  (lambda (msg)
    (oi-puts "Coordinate3 { point [ -1.0 -1.0 -1.0,") ;; 0
    (oi-puts "                      -1.0 -1.0  1.0,") ;; 1
    (oi-puts "                      -1.0  1.0 -1.0,") ;; 2
    (oi-puts "                      -1.0  1.0  1.0,") ;; 3
    (oi-puts "                       1.0 -1.0 -1.0,") ;; 4
    (oi-puts "                       1.0 -1.0  1.0,") ;; 5
    (oi-puts "                       1.0  1.0 -1.0,") ;; 6
    (oi-puts "                       1.0  1.0  1.0 ] }") ;; 7
    (oi-puts "IndexedFaceSet { coordIndex [ 0, 4, 6, 2, -1,") ;; back
    (oi-puts "                              0, 1, 5, 4, -1,") ;; bottom
    (oi-puts "                              2, 3, 7, 6, -1,") ;; top
    (oi-puts "                              1, 5, 7, 3, -1,") ;; front
    (oi-puts "                              0, 1, 3, 2, -1,") ;; left
    (oi-puts "                              4, 5, 7, 6, -1]}") ;; rt
    ))
