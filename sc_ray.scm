

;; This code allows an R4RS interpreter to output scripts
;; for the "RayTrace" family of programs, which include
;; a full-service ray tracer, an OpenGL previewer, and 
;; a few other renderers. 

;; Yay. I can render again.




; shorthand functions 
(define (n-t x) (number->string x))
(define (getx v) (car v))
(define (gety v) (car (cdr v)))
(define (getz v) (car (cdr (cdr v))))
(define (v-t v) (string-append (n-t (getx v)) " "
			       (n-t (gety v)) " "
			       (n-t (getz v))))





; stuff about file i/o

(define *ray-fn* "/usr/tmp/temp.ray") 
(define *ray-file* '()) 

(define (*ray-open* fn)
  (set! *ray-file* (fopen *ray-file-name* "w")))

(define (close-ray-file)
  (fclose *ray-file*))

(define (ray-puts str)
  (puts str *ray-file*))




; stuff about rayshade dials

(define (ray-rle-name fn)
  (ray-puts (string-append "outfile " fn "\n")))


(define (ray-screen-size x y)
  (ray-puts (string-append "screen " (n-t x) " " (n-t y) "\n")))


; cropping for parallel renders of portions of screen
(define (ray-crop l r b tp)
  (ray-puts (string-append "crop " (n-t l) " "
			(n-t r) " " (n-t b) " " (n-t tp))))


; supersampling control-- maximum allowable contrast between samples.
(define (ray-uni-contrast c)
  (ray-puts (string-append "contrast " (n-t c) "\n")))


(define (ray-3-contrast r g b)
  (ray-puts (string-append "contrast " (n-t r) " " (n-t g) " " (n-t b) "\n")))


(define (ray-manual-sample n nj)
  (if (eq? nj '())
      (ray-puts (string-append "sample " (n-t n) "\n"))
      (ray-puts (string-append "sample " (n-t n) " nojitter\n"))
      ))


(define (ray-filter-type ig w)
  (if (eq? ig 'gauss)
      (ray-puts (string-append "filter gauss " (n-t w) "\n"))
      (ray-puts (string-append "filter box " (n-t w) "\n"))
      ))


(define (ray-max-depth n)
  (ray-puts (string-append "maxdepth " (n-t n) "\n")))


; should vary between 0-1
(define (ray-cutoff u)
  (ray-puts (string-append "cutoff " (n-t u) "\n")))


; prevents transparent objs from casting shadows
(define (ray-shad-trans)
  (ray-puts "shadowtransp\n"))






; camera definitions

(define (ray-set-eye-g p)
  (ray-puts (string-append "eyep " (v-t p) "\n")))

(define (ray-set-coi-g p)
  (ray-puts (string-append "lookp " (v-t p) "\n")))

(define (ray-set-up-g p)
  (ray-puts (string-append "up " (v-t p) "\n")))

(define (ray-set-view-angle h)
  (ray-puts (string-append "fov " (n-t h) "\n")))

(define (ray-set-view-angles h v)
  (ray-puts (string-append "fov " (n-t h) " " (n-t v) "\n")))

(define (ray-set-aperture r)
  (ray-puts (string-append "aperture " (n-t r) "\n")))

(define (ray-set-foc-len r)
  (ray-puts (string-append "focaldist " (n-t r) "\n")))

(define (ray-set-eye-sep r)
  (ray-puts (string-append "eyesep " (n-t r) "\n")))


(define (ray-set-eye p)
  (ray-puts (string-append "eyep " (v-t (l2g p)) "\n")))

(define (ray-set-coi p)
  (ray-puts (string-append "lookp " (v-t (l2g p)) "\n")))

(define (ray-set-up p)
  (ray-puts (string-append "up " (v-t (l2g p)) "\n")))





;; lighting stuff. 

(define (ray-ambient c)
  (ray-puts (string-append "light " (v-t c) " ambient\n")))

(define (ray-directional-g c d)
  (ray-puts (string-append "light " (v-t c) " directional " (v-t d) "\n")))

(define (ray-directional c d)
  (ray-puts (string-append "light " (v-t c) " directional " 
			   (v-t (l2g d)) "\n")))

(define (ray-point-g c p)
  (ray-puts (string-append "light " (v-t c) " point " (v-t p) "\n")))

(define (ray-point c p)
  (ray-puts (string-append "light " (v-t c) " point " 
			   (v-t (l2g p)) "\n")))

; color source-position direction etc
(define (ray-spot-g c p d falloff in out)
  (ray-puts (string-append "light " (v-t c) " spot "
			   (v-t p) " " (v-t d) " " (n-t falloff) " "
			   (n-t in) " " (n-t out) "\n")))

(define (ray-spot c p d falloff in out)
  (ray-puts (string-append "light " (v-t c) " spot "
			   (v-t (l2g p)) " " (v-t (l2g d)) " " 
			   (n-t falloff) " " (n-t in) " " (n-t out) "\n")))

; to do: extended sources and area sources. They're expensive anyway. 





; surfaces must be put here, out of manual order, because objs 
; need to be able to be defined with them.

(define *ray-ambient* (list 0 0 0))    ; ambient color
(define *ray-diffuse* (list 0 0 0))    ; diffuse color
(define *ray-specular* (list 0 0 0))   ; specular color
(define *ray-spec-pow* 1)              ; specular sharpness
(define *ray-reflect* 0)               ; reflection coeff 
(define *ray-transp* 0)                ; transparency coeff
(define *ray-body* (list 0 0 0))       ; internal color
(define *ray-extinct* 0)               ; extinction coeff
(define *ray-iof* 0)                   ; index of refraction
(define *ray-translucency* 0)          ; translucency (?)
(define *ray-translucency-color* (list 0 0 0))  
(define *ray-translucency-exp* 0)

(define (ray-surf-text)
  (string-append "ambient "  (v-t *ray-ambient*) "\n"
		 "diffuse "  (v-t *ray-diffuse*) "\n"
		 "specular " (v-t *ray-specular*) "\n"
		 "specpow "  (n-t *ray-spec-pow*) "\n"
		 "reflect "  (n-t *ray-reflect*) "\n"
		 "transp "   (n-t *ray-transp*) "\n"
		 "body "     (v-t *ray-body*) "\n"
		 "extinct "  (n-t *ray-extinct*) "\n"
		 "index "    (n-t *ray-iof*) "\n"
		 "translucency " (n-t *ray-translucency*) " " 
		                 (v-t *ray-translucency-color*) " " 
				 (n-t *ray-translucency-exp*)
		))







;; objects.

(define (ray-obj type args)
  (ray-puts (string-append type "\n" (ray-surf-text) "\n" args "\n" (xform-text))))

;; triangles specified using global coordinates
(define (ray-tri-g p1 p2 p3)
  (ray-puts (string-append "triangle " (v-t p1) " " (v-t p2) " " (v-t p3))))

;; Local coords. old OX code.
;;(define (ray-tri p1 p2 p3)
;;  (ray-tri-g (l2g p1) (l2g p2) (l2g p3))) 


;; Phong-shaded triangles in global coords
(define (ray-tri-phong-g p1 p2 p3 n1 n2 n3)
  (ray-obj "triangle" 
	   (string-append (v-t p1) " " (v-t p2) " " (v-t p3) " "
			  (v-t n1) " " (v-t n2) " " (v-t n3))))

;; Fucking Steve May
;;(define (ray-tri-phong p1 p2 p3 n1 n2 n3)
;;  (ray-tri-phong-g (l2g p1) (l2g p2) (l2g p3) 
;;	       (l2g n1) (l2g n2) (l2g n3) ))


; if you want non-standard shapes, use a transform
(define (ray-sphere-g p)
  (ray-obj "sphere" (string-append "1 " (v-t p))))

;;(define (rsphere)
;;  (rsphere-g (l2g (list 0 0 0))))


(define (ray-box-g c1 c2)
  (ray-obj "box" (string-append ((v-t c1) " " (v-t c2)))))

;;(define (rbox c1 c2)
;;  (box-g (l2g c1) (l2g c2)))

(define (ray-box-std)
  (ray-obj "box" (string-append (v-t (list -1 -1 -1)) 
				" " 
				(v-t (list 1 1 1)))))



; dangerous, but if there's the wrong number of vectors you'll crash anyway.
; Returns the string version of all the vectors in "pl"
(define (ray-blob-helper-g pl s)
  (if (eq? pl '()) 
      s
      (ray-blob-helper-g (cdr (cdr (cdr pl)))
			 (string-append s (v-t (car pl)) " "
					(v-t (car (cdr pl))) " "
					(v-t (car (cdr (cdr pl)))) "\n")
			 )))

(define (ray-blob-g thr pl)
  (ray-obj "blob" (string-append (n-t thr) " " (blog-helper-g pl))))






;; polygon stuff 



; traverse list, loading list items (of whatever type) into array
(define (ray-pt-array-helper index a-ray ls)
  (if (eq? ls '())
      a-ray
      (begin
	(aset a-ray index (car ls))
	(ray-pt-array-helper (+ 1 index) a-ray (cdr ls))
	)))


; convert list of points into array of points
(define (ray-pt-array npts pt-data)
  (begin 
    (define res (make-vector (+ 1 npts)))
    (ray-pt-array-helper 1 res pt-data)
    ))

 
; outputs the list of points in a polygon
; xforms pgon to world coords.
(define (ray-do-single-poly poly points)
  (if (eq? poly '())
      (ray-puts "\n")
      (begin
	(ray-puts 
	 (string-append " " (v-t (aref points (+ 1 (car poly))))))
	(ray-do-single-poly (cdr poly) points)
	)))


; makes output for a list of polygons, like in an object.
; note that there are no transformations-- the poly corners are
; xformed from object space when the named object list is transformed
(define (ray-poly-draw-helper polys points)
  (if (eq? polys '())
      (ray-puts "\n")
      (begin
	(ray-puts "poly ")      ; that was easy! oh, wait.
	(ray-do-single-poly (car polys) points)
	(ray-puts "\n")
	(ray-poly-draw-helper (cdr polys) points)
	)
      ))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; WARNING: OX CODE

;; this objects contains all the data for an object. 
;; vertex coloration is not allowed in rayshade, so any color info
;; is discarded.

;; instancing is required here; rayshade doesn't have a polyhedron
;; object, so the alternative is a 4-mile-long list of "poly"
;; stmts for each instance of the object. The path name doubles as
;; object name.
;; 3rd try! The object polygon lists are too long and redundant to
;; regenreate for each frame. This version generates an object file
;; to include inthe frame desc file.
;; 4th try! The c preprocessor doesn't seem to be working right now.
;; Therefore, use "cat" to concatenate all the included files together.
;; messy. fast. worthy.

; the list of files to include 
(define *ray-includes* "")

; the object in charge of conversion and loading
(define (load-obj objname infilename outfilename)
  (let ( (infn infilename)
	 (outfn outfilename)
	 (oname objname)
	 (bbox '())
	 )
    
    ; basically converts a .obj to a .rayo
    (define (conv-obj)
      (begin 
	(det-open-object infn "r")
	(define npts (det-get-n-points))
	(define npoly (det-get-n-polys))
	(define pta (pt-array npts (det-get-points)))
	(define pyl (det-get-polys))
	(define bbox (det-get-bound-box))
	(det-close-object)
	(start-ray-file outfn)
	(ray-puts (string-append "\n\nname "
				 oname
				 " list \n"))
	(poly-draw-helper pyl pta)
	(ray-puts "end\n\n")
	(close-ray-file)
	(print "instanced")
	))

    ; puts a pound-include in a .ray so it can use a .rayo
    (define (load-obj)
      (set! *ray-includes* 
	    (string-append *ray-includes* " " outfn)))

    (define (draw-obj)
      (begin
	(ray-puts (string-append "\n object \n"
				 (surf-text) "\n"
				 oname " " 
				 (xform-text)))
	))

    (define (obj-size) bbox)

    (lambda (msg)
      (cond ((eq? msg 'def) conv-obj)
	    ((eq? msg 'load) load-obj)
	    ((eq? msg 'draw) draw-obj)
	    ((eq? msg 'size) obj-size)
	    ))
    ))




;; aggregates?
;; surfaces?
;; defined surfaces?
;; textures?

