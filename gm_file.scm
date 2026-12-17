
;; file and port commands

(define *gm-fn* "tmp.ps")
(define *gm-port* '())    ;; output port
(define *gm-tabs* 0)      ;; controls nice indentation




;; open the output file. There can be only one.
(define (gm-open)
  (set! *gm-port* (open-output-file *gm-fn*)))




;; Convenience function: open the file and add a VRML tag.
(define (gm-open fn)
  (begin
    (set! *gm-fn* (string-append fn ".gla"))
    (set! *gm-port* (open-output-file *gm-fn*))
    (display "/ gm_* output for GLAM 1.0" *gm-port*)
    (newline *gm-port*)
    ))




;; Close the output file.
(define (gm-close)
  (close-output-port *gm-port*))





;; output with nice, automatic indentation.
(define (gm-puts str)
  (begin
    (display str *gm-port*)
    (newline *gm-port*)
    ))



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
;; whole system. "gm-recite" takes a token, and
;; file name, and some number of objects that 
;; will take the "recite" message, and outputs
;; an ASCII file. All of the objects are recited
;; into the same file.





(define (gm-recite fn . objs)
  (begin
    (gm-open fn)
    (gm-recite-many objs)
    (gm-close)
    ))


(define (gm-recite-many objsl)
  (if (not (eq? objsl '()))
      (begin
	(tg "reciting object")
	( (car objsl) 'recite)
	(tg "done reciting object")
	(gm-recite-many (cdr objsl))
	)))


