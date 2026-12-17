
;; this file will allow scheme to read/output dxf files 
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



;; file and port commands

(define *dxf-fn* "tmp.dxf")
(define *dxf-port* '())    ;; output port
(define *dxf-tabs* 0)      ;; controls nice indentation


;; convenience functions for formatting numbers
(define (n-s n) (string-append (number->string n) " "))
(define (n-i n) (number->string (inexact->exact (floor n))))
(define (h-s n) (string-append "0x" (number->string n 16)))
                          ;; hexadecimal

;; prints a list of 3 floats as such
(define (v3-s v) (string-append (n-s (car v))
                                (n-s (cadr v)) 
                                (n-s (caddr v))
                                ))




;; output with nice, automatic indentation.
(define (dxf-puts str)
  (begin
    (display str *dxf-port*)
    (newline *dxf-port*)
    ))



;; Convenience function: open the file and add a comment tag
(define (dxf-open-write fn)
  (begin
    (set! *dxf-fn* (string-append fn ".dxf"))
    (set! *dxf-port* (open-output-file *dxf-fn*))

    (dxf-puts "  0" )
    (dxf-puts "SECTION" )
    (dxf-puts "  2" )
    (dxf-puts "HEADER" )
    (dxf-puts "999" )
    (dxf-puts "dxf.scm output v. 1.0")
    (dxf-puts "999" )
    (dxf-puts "The units used in this file are Inches." )
    (dxf-puts "  9" )
    (dxf-puts "$AUNITS" )
    (dxf-puts " 70" )
    (dxf-puts "0" )
    (dxf-puts "  9" )
    (dxf-puts "$FILLMODE" )
    (dxf-puts " 70" )
    (dxf-puts "1" )
    (dxf-puts "  9" )
    (dxf-puts "$SPLINESEGS" )
    (dxf-puts " 70" )
    (dxf-puts "8" )
    (dxf-puts "  0" )
    (dxf-puts "ENDSEC" )
    (dxf-puts "  0" )
    (dxf-puts "SECTION" )
    (dxf-puts "  2" )
    (dxf-puts "TABLES" )
    (dxf-puts "  0" )
    (dxf-puts "ENDSEC" )
    (dxf-puts "  0" )
    (dxf-puts "SECTION" )
    (dxf-puts "  2" )
    (dxf-puts "BLOCKS" )
    (dxf-puts "  0" )
    (dxf-puts "ENDSEC" )
    (dxf-puts "  0" )
    (dxf-puts "SECTION" )
    (dxf-puts "  2" )
    (dxf-puts "ENTITIES" )
    ))





;; Close the output file.
(define (dxf-close-write)
  (begin
    (dxf-puts "  0")
    (dxf-puts "ENDSEC")
    (dxf-puts "  0")
    (dxf-puts "EOF")
    (close-output-port *dxf-port*)
  ))







(define (dxf-write-vertex p)
  (begin
    (dxf-puts "  0" )
    (dxf-puts "VERTEX" )
    (dxf-puts "  8" )
    (dxf-puts "0" )
    (dxf-puts " 10" )
    (dxf-puts (n-s (car p)))
    (dxf-puts " 20" )
    (dxf-puts (n-s (cadr p)))
    (dxf-puts " 30" )
    (dxf-puts (n-s (caddr p)))
    (dxf-puts " 70" )
    (dxf-puts " 80" )
    ))







(define (dxf-write-triangle p1 p2 p3)
  (begin
    (dxf-puts "  0")
    (dxf-puts "3DFACE")
    (dxf-puts "  8")
    (dxf-puts "0")
    (dxf-puts " 70")
    (dxf-puts "8")

    (dxf-puts " 10" )
    (dxf-puts (n-s (car p1)))
    (dxf-puts " 20" )
    (dxf-puts (n-s (cadr p1)))
    (dxf-puts " 30" )
    (dxf-puts (n-s (caddr p1)))
    
    (dxf-puts " 11" )
    (dxf-puts (n-s (car p2)))
    (dxf-puts " 21" )
    (dxf-puts (n-s (cadr p2)))
    (dxf-puts " 31" )
    (dxf-puts (n-s (caddr p2)))
    
    (dxf-puts " 12" )
    (dxf-puts (n-s (car p3)))
    (dxf-puts " 22" )
    (dxf-puts (n-s (cadr p3)))
    (dxf-puts " 32" )
    (dxf-puts (n-s (caddr p3)))
    
    (dxf-puts " 13" )
    (dxf-puts (n-s (car p3)))
    (dxf-puts " 23" )
    (dxf-puts (n-s (cadr p3)))
    (dxf-puts " 33" )
    (dxf-puts (n-s (caddr p3)))
    ))









(define (dxf-write-quad p1 p2 p3 p4)
  (begin
    (dxf-puts "  0")
    (dxf-puts "3DFACE")
    (dxf-puts "  8")
    (dxf-puts "0")

    (dxf-puts " 10" )
    (dxf-puts (n-s (car p1)))
    (dxf-puts " 20" )
    (dxf-puts (n-s (cadr p1)))
    (dxf-puts " 30" )
    (dxf-puts (n-s (caddr p1)))
    
    (dxf-puts " 11" )
    (dxf-puts (n-s (car p2)))
    (dxf-puts " 21" )
    (dxf-puts (n-s (cadr p2)))
    (dxf-puts " 31" )
    (dxf-puts (n-s (caddr p2)))
    
    (dxf-puts " 12" )
    (dxf-puts (n-s (car p3)))
    (dxf-puts " 22" )
    (dxf-puts (n-s (cadr p3)))
    (dxf-puts " 32" )
    (dxf-puts (n-s (caddr p3)))
    
    (dxf-puts " 13" )
    (dxf-puts (n-s (car p4)))
    (dxf-puts " 23" )
    (dxf-puts (n-s (cadr p4)))
    (dxf-puts " 33" )
    (dxf-puts (n-s (caddr p4)))
    ))








(define (dxf-write-spline-vertex p mode)
  (begin
    (dxf-puts "  0" )
    (dxf-puts "VERTEX" )
    (dxf-puts "  8" )
    (dxf-puts "0" )
    (dxf-puts " 10" )
    (dxf-puts (n-s (car p)))
    (dxf-puts " 20" )
    (dxf-puts (n-s (cadr p)))
    (dxf-puts " 30" )
    (dxf-puts (n-s (caddr p)))
    (dxf-puts " 70" )
    (dxf-puts (n-s mode))
    ))


(define (dxf-write-spline-pl pl)
  (begin
    (dxf-write-spline-vertex (car pl) 80)
    (dxf-write-spline-pl (cdr pl))
    ))


(define (dxf-write-spline-pll pll)
  (begin
    (dxf-write-spline-pl (car pll))
    (dxf-write-spline-pll (cdr pll))
    ))


(define (dxf-write-spline pll)
  (begin
    (dxf-puts "  0")
    (dxf-puts "POLYLINE")
    (dxf-puts " 62")
    (dxf-puts "140")
    (dxf-puts " 66")
    (dxf-puts "1")
    (dxf-puts " 70")
    (dxf-puts "16")

    (dxf-puts " 75")
    (dxf-puts "5")
    (dxf-puts " 71")
    (dxf-puts (n-s (length pll)))
    (dxf-puts " 72")
    (dxf-puts (n-s (length (car pll))))

    (dxf-write-spline-pll pll)

    (dxf-puts "  0" )
    (dxf-puts "SEQEND")
    ))




