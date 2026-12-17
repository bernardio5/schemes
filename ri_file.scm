

;; This library supports file output for the OpenInventor and VRML
;; libraries. Output is expected to be an ASCII text file.

;; Three globals are defined: a file name, an output port, and a counter
;; that keeps track of indentation. THere's also a variable that is defined
;; 

;; file and port commands

(define *ri-fn* "tmp.ps")
(define *ri-port* '())    ;; output port
(define *ri-tabs* 0)      ;; controls nice indentation
(define *ri-time* 0.0)    ;; used for motion synthesis 


;;  Sets up string for indenting
(define (ri-make-tabs n)
  (if (> 1 n) 
      ""
      (string-append (ri-make-tabs (- n 1)) "   ")
      ))




;; increment and decrement the tab count.
(define (ri-indent++) (set! *ri-tabs* (+ 1 *ri-tabs*)))
(define (ri-indent--) (set! *ri-tabs* (- *ri-tabs* 1)))




;; open the output file. There can be only one.
(define (ri-open)
  (set! *ri-port* (open-output-file *ri-fn*)))




;; Convenience function: open the file and add a hello tag.
(define (ri-open fn)
  (begin
    (set! *ri-fn* (string-append fn ".wrl"))
    (set! *ri-port* (open-output-file *ri-fn*))
    (display "# SCM script presence! " *ri-port*)
    (newline *ri-port*)
    ))



;; Close the output file.
(define (ri-close)
  (close-output-port *ri-port*))





;; output with nice, automatic indentation.
(define (ri-puts str)
  (begin
    (display (string-append "! " (ri-make-tabs *ri-tabs*) str) *ri-port*)
    (newline *ri-port*)))

;; output with no indentation and no newline at the end.
(define (ri-plain-puts str)
  (display str *ri-port*))

;; newline only.
(define (ri-puts-newline str)
  (newline *ri-port*))







;; private formatting stuff. Don't look!

(define (n-s n) (string-append (number->string n) " "))
(define (n-i n) (number->string (inexact->exact (floor n))))
(define (h-s n) (string-append "0x" (number->string n 16)))
                          ;; hexadecimal




;; prints a list of 3 floats as such
(define (v3-s v) (string-append (n-s (car v))
				(n-s (cadr v)) 
				(n-s (caddr v))
				))

;; prints a list of 2 floats as such
(define (v2-s v) (string-append (n-s (car v))
				(n-s (cadr v)) 
				))


;; prints a list of 4 floats.
(define (v4-s v) (string-append (n-s (car v))
				(n-s (cadr v))
				(n-s (caddr v))
				(n-s (cadddr v))
				))



;; These two functions are the lynchpins of the
;; whole system. "ri-recite" takes a token, and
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


(define (ri-recite how fn . objs)
  (begin
    (cond ( (eq? how 'vrml) (ri-open-wrl fn) )
	  ( (eq? how 'iv) (ri-open-iv fn) )
	  )
    (ri-recite-many objs)
    (ri-close)
    ))


(define (ri-recite-many objsl)
  (if (not (eq? objsl '()))
      (begin
	(display "doing")
	(newline)
	( (car objsl) 'recite)
	(display "done")
	(newline)
	(ri-recite-many (cdr objsl))
	)))
