
;; This library lets you do some fancy-schmancy graph drawing.
;; It uses the "ps.scm" PostScript library.


;; This is version two, which attempts to hide as much of PostScript 
;; as possible. 


;; In that vein, here's an initialization routine.
;; give it the name of the output file you want to generate.

;; Also give it a bounding box for the stuff you want to draw.

(define (ps-init-all fn xlo xhi ylo yhi)
  (begin
    (set! *ps-fn* fn)
    (ps-open)
    (ps-header 0.5 1.0 8.0 10.0)
    (ps-translate (- 0.0 xlo) (- 0.0 ylo))
    (ps-scale (/ 7.5 (- xhi xlo)) (/ 9.0 (- yhi ylo)))

    (ps-def-linedraw) ;; load up the stupid line-drawing routine.
    ))






;; Call this function to shut everything down.

(define (ps-end-all)
  (begin
    (showpage)
    (ps-close)
    ))










;; graph node object.
;; this will be a list containing 
;;    1) The node itself or an identifying object or a link.
;;    2) A list of length 2 containing the x and y coords.

(define (ps-make-node obj x y)
  (cons obj (cons x y))
  )

(define (ps-get-node-x n)
  (car (cdr n)))

(define (ps-get-node-y n)
  (cdr (cdr n)))








;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Textures and closed paths.

;; Use textures to label regions. To texture a region,
;; you need to enclose it somehow. Use this object to 
;; do that by giving it lines that enclose a region.

;; This object recognizes the following messages:
;;  addline-- takes 6 numbers, x1, y1, x2, y2, which are the ends 
;;    of a line to add to the object, and the line width and color.
;;  color-fill -- takes one argument. Fills the region with the specified
;;    color.
;;  pattern-fill -- takes one argument, a pattern. Fills in the region
;;  draw-outline -- takes no arguments. Draws the outline itself.

(define (ps-path-obj)
  (let ( (nlines 0)
	 (st-x '())       ;; the starting points of the lines
	 (st-y '())
	 (en-x '())       ;; the ending points of the lines
	 (en-y '())
	 (cols '())
	 (wids '())
	 (lx -9999.0)     ;; the current drawing position
	 (ly -9999.0)
	 )

    (define (addline sx sy ex ey w c)
      (begin
	(set! st-x (cons sx st-x))
	(set! st-y (cons sy st-y))
	(set! en-x (cons ex en-x))
	(set! en-y (cons ey en-y))
	(set! cols (cons c cols))
	(set! wids (cons w wids))
	))

    ;; this is a helper routine for "draw-all"
    (define (draw-line a b c d e f)
      (if (not (eq? a '()))
	  (begin
	    (ps-moveto (car a) (car b))
	    (ps-lineto (car c) (car d))
	    (draw-line (cdr a) (cdr b) (cdr c) (cdr d))
	    )))

    ;; this routine draws all the lines and makes a closed path from them.
    (define (draw-all)
      (begin 
	(ps-newpath)
	(draw-line bg-x bg-y en-x en-y wids cols)
	(ps-closepath)
	))



    ;; given a pattern, clip that pattern to our path.
    ;; don't draw our path.
    (define (pat-fill pat)
      (begin
	(draw-all)
	(clip)
	((pat 'draw))
	))


    ;; given a color, fill our path with that color.
    ;; don't draw the path.
    (define (col-fill c)
      (begin 
	(ps-gsave)
	(ps-set-gray c)
	(draw-all)
	(ps-puts "fill")
	(ps-grestore)
	))


    (define (outline-helper x1 y1 x2 y2 w c)
      (if (not (eq? x1 '()))
	  (begin
	    (ps-call-linedraw (car x1) (car y1) 
			      (car x2) (car y2) 
			      (car w)  (car c))
	    (outline-helper (cdr x1) (cdr y1) 
			    (cdr x2) (cdr y2)
			    (cdr w)  (cdr c))
	    )))

    ;; ps-call-linedraw takes care of "stroke"'s.
    (define (outline)
      (outline-helper bg-x bg-y en-x en-y wids cols))


    (lambda (msg)
      (cond ( (eq? msg 'addline) addline )
	    ( (eq? msg 'color-fill) col-fill )
	    ( (eq? msg 'pattern-fill) pat-fill )
	    ( (eq? msg 'outline) outline ) 
	    ))
    ))








;; A data object for patterns.
;; Unlike clipping paths, all these things need to do is appear when you 
;; call them. 

;; The 'addline call takes x and y coords for the end points, and the 
;;             widths and colors of the lines.
;; The 'draw call takes no arguments and produces PS calls that draw the 
;;             pattern.

(define (ps-pattern-obj)
  (let ( (nlines 0)
	 (st-x '())       ;; the starting points of the lines
	 (st-y '())
	 (en-x '())       ;; the ending points of the lines
	 (en-y '())
	 (wids '())       ;; the widths and colors of the lines.
	 (cols '())
	 )
    
    (define (addline sx sy ex ey w c)
      (begin
	(set! st-x (cons sx st-x))
	(set! st-y (cons sy st-y))
	(set! en-x (cons ex en-x))
	(set! en-y (cons ey en-y))
	(set! wids (cons w wids))
	(set! cols (cons c cols))
	))


    (define (draw-helper x1 y1 x2 y2 w c)
      (if (not (eq? x1 '()))
	  (begin
	    (ps-call-linedraw (car x1) (car y1) (car x2) (car y2) (car w) (car c))
	    (draw-line (cdr x1) (cdr y1) (cdr x2) (cdr y2) (cdr w) (cdr c))
	    )))

    (define (draw-all)
      (draw-helper bg-x bg-y en-x en-y wids cols))


    (lambda (msg)
      (cond ( (eq? msg 'addline) addline )
	    ( (eq? msg 'draw) draw-all )
	    ))
    ))













;; This routine takes a point-list and uses it as a list of vertices
;; that outline a region. It throws them all into a path object.
;; You must also supply the color and width of the lines.
;; It returns the path object.

(define (ps-plist->path-helper p-l w c pth)
  (if (not (eq? p-l '()))
      (begin
	(

(define (ps-plist->path p-l w c)
  (



;; This routine takes a point-list and interpolates it.
;; The resulting line segments are used to build a path object.




;; This routine takes a point-list and 









;; This routine takes a node-object and draws a box 
;; of width w.

(define (gr-draw-node n w)
  (let ( (x (gr-get-node-x n)) 
	 (y (gr-get-node-y n))
	 (w2 (* 0.5 w))
	 (nw (- 0 w))
	 )
    (ps-newpath)
    (ps-moveto (- x w2) (- y w2))
    (ps-rlineto w 0)
    (ps-rlineto 0 w)
    (ps-rlineto nw 0)
    (ps-rlineto 0 nw)
    (ps-stroke)
    ))





;; This routine takes a list of node objects 
;; (yes, just a plain old list) and makes them into a 
;; polygon filled with a gray (0=black, 1=white).

;; helper function
(define (gr-node-poly-fill-helper-guy nlist)
  (if (eq? nlist '())
      (ps-closepath)
      (begin
	(ps-lineto (gr-get-node-x (car nlist))
		   (gr-get-node-y (car nlist)))
	(gr-node-poly-helper-guy (cdr nlist))
	)))

;; This would be more efficient if I defined it as a PS routine, 
;; but then I wouldn't be able to make it so recursive and cool!
(define (gr-node-poly-fill gray nlist)
  (begin
    (ps-newpath)
    (ps-gsave)
    (ps-setgray gray)
    (ps-moveto  (gr-get-node-x (car nlist))
		(gr-get-node-y (car nlist)))
    (gr-node-poly-fill-helper-guy (cdr nlist))
    (ps-closepath)
    (ps-fill)
    (ps-grestore)
    ))














;; This routine takes a list of node objects 
;; (yes, just a plain old list) and makes them into a 
;; polygon filled with the given pattern.

;; helper function
(define (gr-node-poly-pat-helper-guy nlist)
  (if (eq? nlist '())
      (ps-closepath)
      (begin
	(ps-lineto (gr-get-node-x (car nlist))
		   (gr-get-node-y (car nlist)))
	(gr-node-poly-pat-helper-guy (cdr nlist))
	)))

;; Main routine.

(define (gr-node-poly-pat nlist pattern)
  (begin
    (ps-gsave)
    (ps-newpath)
    (ps-moveto  (gr-get-node-x (car nlist))
		(gr-get-node-y (car nlist)))
    (gr-node-poly-pat-helper-guy (cdr nlist))
    (ps-closepath)
    (ps-gsave)
    (ps-stroke)
    (ps-grestore)
    (ps-clip)              
    (pattern)         ;; draw the clipped pattern
    (ps-grestore)          ;; restore the old clip path 
    ))











