

;; This file is a library that allows R4RS scheme
;; programs to generate PostScript files.
;; Let me just say now that Adobe Systems owns
;; PostScript, it's copywritten and I respect that.

;; The file "ps.demo.scm" demonstrates how to use
;; this library.

;; Anyway, this file assumes that you want to generate
;; output on an 8.5x11 inch page, that you want to measure
;; things in inches, and you only want to use black
;; and white.

;; The file generated is ASCII text. It's marginally 
;; human-readable. Take a look! 
;; The file is not EPS, so you might have trouble 
;; with "nup" programs. Ghostview can read them fine, tho'.

;; I've added color and EPS functionality. The color is 
;; the Type 1 default color-spaces-- RGB and HSV, but not
;; the customizable or CMYK spaces. I'm compensating
;; with routines in the file fn_mix.scm.



;; This file is cut into three parts:
;; The first part defines routines that manipulate the
;; output file. 

;; The second part defines a list of routines that
;; are direct translations of PS commands.

;; The third part defines helper routines for generating 
;; marginally EPS-compliant files. I'm aware of some resource-
;; declaration problems, but if you go fontless you should be okay.
;; In any case, my stuff is good enough for "psnup" and "ghostview".


;; The other files in "ps_*" build upon the functionality 
;; provided here; you can just use this stuff if you like.


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Part One:
;; file and port commands and globals


;; *ps-fn* is the name of the output file. Default is "tmp.ps"
;; Use "set!" or "define" to suit your preferences.
(define *ps-fn* "tmp.ps")


;; These numbers are the boundaries of the page.
(define *ps-page-top* 10)
(define *ps-page-bottom* 1)
(define *ps-page-left* 0.5)
(define *ps-page-right* 8.0)
;; no routines in this file uses them.



;; This is the output port to be used by all the other output
;; functions. Don't reset this, or nothing will work.
(define *ps-port* '())

;; Opens the output file. Call it once at the beginning.
(define (ps-open)
  (set! *ps-port* (open-output-file *ps-fn*))
  )


;; Closes the output file. Call it once when you're done.
;; There are no allowances here for multiple simulataneous 
;; output files.
(define (ps-close)
  (close-output-port *ps-port*))


;; The main output function for text, mainly defined here
;; so that I don't have to type "*ps-port*" over&over.
(define (ps-puts str)
  (begin
    (display str *ps-port*)
    (newline *ps-port*)))

;; private formatting stuff


;; comverts a number to a string for putout.
(define (n-s n) (string-append 
		 (number->string 
		  (/ (round (* n 10000)) 10000))
		 " "))

;; vector->string
(define (v-s v) (string-append (n-s (car n)) (n-s cadr n)))


;; coordinate->string
;; PostScript's default unit is 1/72 inch.
;; If you don't want to use that, output your 
;; coordinates using this function, which will multiply
;; its argument by 72 before converting it to a string.
;; "n" should be a real scalar.
(define (c-s n) (n-s (* n 72.0)))







;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Part Two:
;; Scheme versions of predefined PostScript commands.


;; outputs a line of comments.
(define (ps-comment str)
  (ps-puts (string-append "%%" str)))



;;;;;;; having to do with just lines:

;; The "newpath" command prepares the PS interpreter
;; for recieving a list of coordinates.
(define (ps-newpath)
  (ps-puts "newpath"))

;; Moves the pen to (x, y) without drawing.
(define (ps-moveto x y)
  (ps-puts (string-append (c-s x) 
                          (c-s y)
                          "moveto")))

;; Draws a line from the current position to (x, y).
(define (ps-lineto x y)
  (ps-puts (string-append (c-s x) (c-s y)
                                  "lineto")))

;; Moveto, but relative to the current position.
(define (ps-rmoveto x y)
  (ps-puts (string-append (c-s x) 
                          (c-s y)
                          "rmoveto")))

;; Like "lineto", but relative to the current position.
(define (ps-rlineto x y)
  (ps-puts (string-append (c-s x) (c-s y)
                                  "rlineto")))



;; same routines as before, but taking vector arguments.

(define (ps-vmoveto v)
  (ps-puts (string-append (c-s (car v)) 
                          (c-s (cadr v))
                          "moveto")))
(define (ps-vlineto v)
  (ps-puts (string-append (c-s (car v)) (c-s (cadr v))
			  "lineto")))
(define (ps-vrmoveto v)
  (ps-puts (string-append (c-s (car v)) 
                          (c-s (cadr v))
                          "rmoveto")))
(define (ps-vrlineto v)
  (ps-puts (string-append (c-s (car v)) (c-s (cadr v))
			  "rlineto")))
     



;;;;;;;;;; having to do with text:

;; You have to load a font before you can use it.
;; This one loads Times-Roman. "sz" is font size, given in points.
(define (ps-get-times sz)
  (ps-puts (string-append "/Times-Roman findfont " 
			  (n-s sz) 
			  "scalefont setfont")))

(define (ps-get-helv sz)
  (ps-puts (string-append "/Helvetica findfont " 
			  (n-s sz) 
			  "scalefont setfont")))

;; here, pass a string giving the font's name
(define (ps-get-font ft sz)
  (ps-puts (string-append "/" ft 
			  " findfont " 
			  (n-s sz) 
			  "scalefont setfont")))


;; Prints a string in the current font at the given location
(define (ps-print-at x y str)
  (ps-puts (string-append (c-s x) (c-s y) 
			  "moveto (" str ") show")))





;;;;;;;;;; having to do with graphics-state-manipulation.

(define (ps-gsave)
  (ps-puts "gsave"))

(define (ps-grestore)
  (ps-puts "grestore"))



;; Converts a list of line segments (that might or might not
;; make up a closed region) into a closed region that can 
;; be filled with a texture.
(define (ps-closepath)
  (ps-puts "closepath"))

;; Draws the current path.
(define (ps-stroke)
  (ps-puts "stroke"))

;; Fills a region with the current pattern. 
;; Default is solid black.
(define (ps-fill)
  (ps-puts "fill"))

;; switches the color space to RGB
(define (ps-RGB)
  (ps-puts "[ /DeviceRGB ] setcolorspace"))

;; switches the color space to black and white
(define (ps-BW)
  (ps-puts "[ /DeviceGray ] setcolorspace"))

;; CMYK is available, but it's not level one, 
;; so tough it out with what we've got here.

;; sets the global color. "col" should be (0, 1)
;; 0 is black, 1=white
(define (ps-setgray col)
  (ps-puts (string-append (n-s col) "setgray")))

;; Takes a _point_ color (length 3 list)
(define (ps-setrgbcolor col)
  (ps-puts (string-append (n-s (car col))
			  (n-s (cadr col))
			  (n-s (caddr col))
			  "setrgbcolor")))

;; HSB color: h:0=red, 1/3=green 2/3=blue
;;            s:0=grey, 1=pure color
;;            b:0=black, 1=white
(define (ps-sethsbcolor col)
  (ps-puts (string-append (v-s col) "sethsbcolor")))

;; A "form feed" command. Ejects the current page,
;; clears the screen, starts with a new clean sheet.
(define (ps-showpage)
  (ps-puts "showpage"))







;;;;;;;;;;;;;;  Commands that modify the global coordinate system.
;; Work in 2D only.

(define (ps-rotate deg)
  (ps-puts (string-append (n-s deg) "rotate")))

(define (ps-translate x y)
  (ps-puts (string-append (c-s x) (c-s y) "translate")))

(define (ps-scale x y)
  (ps-puts (string-append (n-s x) (n-s y) "scale")))


(define (ps-uscale u)
  (ps-puts (string-append (n-s u) (n-s u) "scale")))






;;;;;;;;;;; having to do with region clipping.

(define (ps-clip)
  (ps-puts "clip"))









;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Part Three:
;; some nice routines for formatting. There routines should allow 
;; you to generate EPS PostScript files.

(define (ps-eps-header file-name minx miny maxx maxy)
  (begin
    (set! *ps-fn* file-name)
    (ps-open)
    (set! *ps-page-top* maxx)
    (set! *ps-page-bottom* minx)
    (set! *ps-page-left* miny)
    (set! *ps-page-right* maxy)
    (ps-puts "%!PS-Adobe-1.0")
    (ps-comment "Creator: scheme code")
    (ps-comment (string-append "Title: ps_* " file-name))
    (ps-comment "CreationDate: Version 1.0")
    (ps-comment "DocumentFonts:")
    (ps-puts (string-append "%%BoundingBox: "
                            (c-s minx) (c-s miny)
                            (c-s maxx) (c-s maxy)))
    (ps-comment "EndComments")
    (ps-comment "BeginDocument")
    (ps-comment "Page: 1.0")
    (ps-comment "BeginPageSetup")
    ;; If you really, really need page setup info, put it here
    (ps-comment "EndPageSetup")
    ))



;; Call this routine to separate the pages. 
;; Ejects the current page and makes a header for the next one.

(define *ps-page-count* 2)
(define (ps-eps-newpage)
  (begin
    (ps-puts "showpage")
    (ps-comment (string-append "Page: " (n-s *ps-page-count*)))
    (set! *ps-page-count* (+ 1 *ps-page-count*))
    (ps-comment "BeginPageSetup")
    (ps-comment "EndPageSetup")
    ))



;; put at end of file 
(define (ps-eps-footer)
  (begin
    (ps-showpage)
    (ps-comment "EOF")
    (ps-close)
    ))






