
;; These two functions are the lynchpins of the
;; whole system. "oi-recite" takes a token, and
;; file name, and some number of objects that 
;; will take the "recite" message, and outputs
;; an ASCII file. Depending on whether the flag is 
;; a 'vrml or a 'iv, it labels the file as a
;; VRML V1.0 "WRL" or an OpenInventor V2.0 ascii
;; file (with an ".iv" suffix).

;; With this setup, you can now generate 
;; a 3D file from many different display objects.
;; The file "oi_labels.scm" contains a number 
;; of labeling objects you might find useful.


(define (oi-recite how fn . objs)
  (begin
    (cond ( (eq? how 'vrml) (oi-open-wrl fn) )
	  ( (eq? how 'iv) (oi-open-iv fn) )
	  )
    (oi-recite-many objs)
    (oi-close)
    ))


(define (oi-recite-many objsl)
  (if (not (eq? objsl '()))
      (begin
	(display "doing")
	(newline)
	( (car objsl) 'recite)
	(display "done")
	(newline)
	(oi-recite-many (cdr objsl))
	)))


