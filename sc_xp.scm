

; this set of routines gives you a user interface 
; for Pete Carswell's "xpost" program. 


; shorthand functions 
(define (n-s x) (number->string x))
(define (getx v) (car v))
(define (gety v) (car (cdr v)))
(define (getz v) (car (cdr (cdr v))))
(define (v-s v) (string-append (n-s (getx v)) " "
			       (n-s (gety v)) " "
			       (n-s (getz v))))






; stuff about file i/o

(define *xp-fn* "temp.scr") 
(define *xp-file* '()) 

(define (xp-open) (set! *xpost-file* (fopen *xp-fn* "w")))

(define (xp-close) (fclose *xpost-file*))

(define (xp-puts str)
  (puts str *xp-file*))
  








;;; LIBRARY ONE:  enabling digital compositing

; these routines generate "xp-puts" statements 
; for the different xpost commands. good for picture 
; zooms, compositing, and image-processing stuff.

; sample calls appear above each "define"
; for full documentation, see pete's excellent man page ("> man xpost")


; (xp-anamorph '() 3.0 1.0 "a" "b")
(define (xp-anamorph reflect ascale rscale src dst)
  (xp-puts (string-append "anamorph " (n-t reflect) 
			  " " (n-t ascale)
			  " " (n-t rscale)
			  " " src " " dst)))



; (xp-and "a" "b" "c")  
(define (xp-and src1 src2 dst)
  (xp-puts (string-append "and " src1 " " src2 " " dst)))




; (xp-avg 0.4 "a" "b" "c")  
(define (xp-avg wt src1 src2 dst)
  (xp-puts (string-append "avg " 
			  (n-s wt) " "
			  src1 " "
			  src2 " "
			  dst)))



; (xp-blur 3 4 "a" "b")
(define (xp-blur width height src dst)
  (xp-puts (string-append "blur " 
			  (n-s width) " "
			  (n-s height) " "
			  src " "
			  dst
			  ))
  )


; (xp-bwarp 0 400 400 400 0 0 400 0 "a" "b")
(define (xp-bwarp ulx uly urx ury lrx lry llx lly src dst ) 
  (xp-puts (string-append "bwarp "
			  (n-s ulx) " "
			  (n-s ury) " "
			  (n-s ulx) " "
			  (n-s ury) " "
			  (n-s llx) " "
			  (n-s lry) " "
			  (n-s llx) " "
			  (n-s lry) " "
			  src " "
			  dst)
	   ))

(define (xp-chswitch mins maxs mind maxd field src dst)
  (xp-puts (string-append "chswitch "
			  (n-s mins) " "
			  (n-s maxs) " "
			  (n-s mind) " "
			  (n-s maxd) " "
			  src " "
			  dst
			  )
	   ))

(define (xp-clamp inout min max src dst)
  (xp-puts (string-append "clamp "
			  inout " "
			  (n-s min) " "
			  (n-s max) " "
			  src " "
			  dst)
	   ))




; this implements only the "clear r|g|b|c fval dst" version 
(define (xp-clear which val dst)
  (xp-puts (string-append "clear " which " " (n-s val) " " dst)))



(define (xp-copy src dst)
  (xp-puts (string-append "copy " src " " dst)))


(define (xp-cstrip src dst)
  (xp-puts (string-append "cstrip " src " " dst)))

(define (xp-eclear uplx uply lorx lory dst)
  (xp-puts (string-append "Eclear "
			(n-s uplx) " "
			(n-s uply) " "
			(n-s lorx) " "
			(n-s lory) " "
			dst)
	 ))
 
(define (xp-ecopy uplx uply lorx lory dst)
  (xp-puts (string-append "Ecopy "
			  (n-s uplx) " "
			  (n-s uply) " "
			  (n-s lorx) " "
			  (n-s lory) " "
			  dst)
	   ))


(define (xp-ecut uplx uply lorx lory dst)
  (xp-puts (string-append "Ecut "
			  (n-s uplx) " "
			  (n-s uply) " "
			  (n-s lorx) " "
			  (n-s lory) " "
			  dst)
	   ))


(define (xp-epaste uplx uply lorx lory dst)
  (xp-puts (string-append "Epaste "
			  (n-s uplx) " "
			  (n-s uply) " "
			  (n-s lorx) " "
			  (n-s lory) " "
			  dst)
	   ))

(define (xp-ematte uplx uply lorx lory dst)
  (xp-puts (string-append "Ematte "
			  (n-s uplx) " "
			  (n-s uply) " "
			  (n-s lorx) " "
			  (n-s lory) " "
			  dst)
	   ))

(define (xp-eshow dst)
  (xp-puts (string-append "Eshow " dst)))

(define (xp-flip how src dst)
  (xp-puts (string-append "Eshow " how " " src " " dst)
	   ))

(define (xp-focus src dst)
  (xp-puts (string-append "focus " src " " dst)
	   ))

(define (xp-rotate degree src dst)
  (xp-puts (string-append "rotate "
			  (n-s degree) " "
			  src " " dst)
	   ))

(define (xp-save format filename)
  (xp-puts (string-append "save " 
			  format " "
			  filename)))

(define (xp-scale xfactor yfactor src dst opt)
  (xp-puts (string-append "scale "
			  opt " "
			  (n-s xfactor) " "
			  (n-s yfactor) " "
			  src " "
			  dst)
	   ))

(define (xp-trans opt x y src dst)
  (xp-puts (string-append "trans "
			  opt " "
			  (n-s x) " "
			  (n-s y) " "
			  src " "
			  dst)
	   ))


(define (xp-view reg)
  (xp-puts (string-append "view " reg)))








