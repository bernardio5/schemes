

;; This library supports file output for the OpenInventor and VRML
;; libraries. Output is expected to be an ASCII text file.

;; Three globals are defined: a file name, an output port, and a counter
;; that keeps track of indentation. THere's also a variable that is defined
;; 

;; file and port commands

(define *oi-fn* "tmp.ps")
(define *oi-port* '())    ;; output port
(define *oi-tabs* 0)      ;; controls nice indentation


;;  Sets up string for indenting
(define (oi-make-tabs n)
  (if (> 1 n) 
      ""
      (string-append "   " (oi-make-tabs (- n 1)))
      ))




;; increment and decrement the tab count.
(define (oi-indent++) (set! *oi-tabs* (+ 1 *oi-tabs*)))
(define (oi-indent--) (set! *oi-tabs* (- *oi-tabs* 1)))




;; open the output file. There can be only one.
(define (oi-open)
  (set! *oi-port* (open-output-file *oi-fn*)))




;; Convenience function: open the file and add a VRML tag.
(define (oi-open-wrl fn)
  (begin
    (set! *oi-fn* (string-append fn ".wrl"))
    (set! *oi-port* (open-output-file *oi-fn*))
    (display "#VRML V1.0 ascii" *oi-port*)
    (newline *oi-port*)
    ))

;; Convenience function: open the file and tell the world it's an OI ASCII.
(define (oi-open-iv fn)
  (begin
    (set! *oi-fn* (string-append fn ".iv"))
    (set! *oi-port* (open-output-file *oi-fn*))
    (display "#Inventor V2.0 ascii" *oi-port*)
    (newline *oi-port*)
    ))





;; Close the output file.
(define (oi-close)
  (close-output-port *oi-port*))





;; output with nice, automatic indentation.
(define (oi-puts str)
  (begin
    (display (string-append (oi-make-tabs *oi-tabs*) str) *oi-port*)
    (newline *oi-port*)))

;; output with no indentation and no newline at the end.
(define (oi-plain-puts str)
  (display str *oi-port*))

;; newline only.
(define (oi-puts-newline str)
  (newline *oi-port*))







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

