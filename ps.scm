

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

;; PostScript files come in four parts.
 
;; Part one is the header. It is standardized here
;; to declare a printable area and some other stuff.
;; Most printers require a header.

;; Part two declares routines that will be used 
;; in the body of the file. Unless you want to learn how
;; to program in PostScript, don't worry about it for now.

;; Part three is the main body of the file; contains the
;; actual page description. you can describe any number of pages 
;; in a single file.

;; Part four (optional) is a "footer" that marks the end 
;; of a page. This is optional if there's only one page,
;; but multi-page files need page ends to be signaled by
;; "showpage" commands, which tell the printer to eject 
;; the current page and start a new one.

;; To do more pages, have multiple part 3&4's.


;; This library comes in four parts:
;; The first part defines routines that manipulate the
;; output file. 

;; The second part defines a list of routines that
;; are direct translations of PS commands.

;; The third part defines helper routines for formatting,
;; including a command that writes the standard header.

;; The fourth part defines routines that define routines.
;; PostScript is a programming language; code size is reduced,
;; speed is increased, and redability benefits from the use of 
;; subroutines.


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
(define (n-s n) (string-append (number->string n) " "))

;; vector->string
(define (v-s v) (string-append
                 (number->string (car n)) " "
                 (number->string (cadr n)) " "))

;; coordinate->string
;; PostScript's default unit is 1/72 inch.
;; If you don't want to use that, output your 
;; coordinates using this function, which will multiply
;; its argument by 72 before converting it to a string.
;; "n" should be a real scalar.
(define (c-s n) (n-s (* n 72)))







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




;;;;;;;;;; having to do with text:

;; You have to load a font before you can use it.
;; This one loads Times-Roman. "sz" is font size, given in points.
(define (ps-get-times sz)
  (ps-puts (string-append "/Times-Roman findfont " (n-s sz) "scalefont setfont")))

(define (ps-get-helv sz)
  (ps-puts (string-append "/Helvetica findfont " (n-s sz) "scalefont setfont")))

;; here, pass a string giving the font's name
(define (ps-get-font ft sz)
  (ps-puts (string-append "/" ft " findfont " (n-s sz) "scalefont setfont")))


;; Prints a string in the current font at the given location
(define (ps-print-at x y str)
  (ps-puts (string-append (c-s x) (c-s y) "moveto (" str ") show")))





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

;; sets the global color. "col" should be (0, 1)
;; 0 is black?
(define (ps-setgray col)
  (ps-puts (string-append (n-s col) "setgray")))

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





;;;;;;;;;;; having to do with region clipping.

(define (ps-clip)
  (ps-puts "clip"))



;; Here's a nice kludge: an automatic way of clipping
;; one path with another. "region" should be a routine;
;; it has to make a closed path (by calling "ps-closepath"). 
;; "pattern" can be any routine that uses "ps-" drawing commands, 

(define (ps-clip-with-outline region pattern)
  (begin
    (ps-gsave)             ;; save the old clip path
    (eval region)          ;; enter the outline of the region
    (ps-gsave)             ;; save a duplicate
    (ps-stroke)            ;; draw the outline
    (ps-grestore)          ;; get the duplicate
    (ps-clip)              
    (eval pattern)         ;; draw the clipped pattern
    (ps-grestore)          ;; restore the old clip path 
    ))


(define (ps-clip-no-outline region pattern)
  (begin
    (ps-gsave)             ;; save the old clip path
    (eval region)          ;; enter the outline of the region
    (ps-clip)              
    (eval pattern)         ;; draw the clipped pattern
    (ps-grestore)          ;; restore the old clip path 
    ))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Part Three:
;; some nice routines for formatting 

(define (ps-header minx miny maxx maxy)
  (begin
    (set! *ps-page-top* maxx)
    (set! *ps-page-bottom* minx)
    (set! *ps-page-left* miny)
    (set! *ps-page-right* maxy)
    (ps-puts "%!PS-Adobe-1.0")
    (ps-comment "Creator: Neal's Scheme Library")
    (ps-comment "Title: Scheme-Generated PDF")
    (ps-comment "CreationDate: Version 1.0")
    (ps-comment "DocumentFonts:")
    (ps-puts (string-append "%%BoundingBox: "
                            (c-s minx) (c-s miny)
                            (c-s maxx) (c-s maxy)))
    (ps-comment "EndComments")
    (ps-comment "BeginDocument")
    ))


(define (ps-eps-footer)
  (begin
    (ps-comment "EndDocument")
    ))


(define (ps-eps-newpage)
  (begin
    (ps-comment "NewPage")
    (ps-showpage)
    ))












;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Part Five:
;; Routines that declare routines or call the declared routines.

;; More complicated, but can greatly reduce the size of your
;; output file, which makes generating it much faster.



;; defines the routine that
;; draws a box.

(define (ps-def-box)
  (begin
    (ps-puts "/psbox {  %% ... x y width |")
    (ps-puts "   /w exch 72 mul def")
    (ps-puts "   /hw .5 w mul def")
    (ps-puts "   /y exch 72 mul hw add def")
    (ps-puts "   /x exch 72 mul hw add def")
    (ps-puts "   /nw 0 w sub def")
    (ps-puts "newpath")
    (ps-puts "x y moveto")
    (ps-puts "nw 0 rlineto")
    (ps-puts "0 nw rlineto")
    (ps-puts "w 0 rlineto")
    (ps-puts "0 w rlineto")
    (ps-puts "stroke } def")
    ))

;; calls that box routine.
;; Draws a box, centered at (x, y), of width w

(define (ps-call-box x y w)
  (ps-puts (string-append (n-s x) 
             (n-s y) (n-s w) "psbox")))





;; defines a routine that 
;; draws a filled box.

(define (ps-def-fillbox)
  (begin
    (ps-puts "/psfillbox {  %% ... x y width col|")
    (ps-puts "   gsave setgray")
    (ps-puts "   /w exch 72 mul def")
    (ps-puts "   /hw .5 w mul def")
    (ps-puts "   /y exch 72 mul hw add def")
    (ps-puts "   /x exch 72 mul hw add def")
    (ps-puts "   /nw 0 w sub def")
    (ps-puts "newpath")
    (ps-puts "x y moveto")
    (ps-puts "nw 0 rlineto")
    (ps-puts "0 nw rlineto")
    (ps-puts "w 0 rlineto")
    (ps-puts "0 w rlineto")
    (ps-puts "closepath fill")
    (ps-puts "grestore } def")
    ))

;; Calls that filled box routine.
;; Draws a box centered at (x,y), of width w, and color "col".

(define (ps-call-fillbox x y w col)
  (ps-puts (string-append (n-s x) (n-s y) (n-s w) 
                          (n-s col) "psfillbox"))
  )







;; defines a routine that draws a circle.
;; Printers vary as to how many line segments are used
;; to draw the circle. 

(define (ps-def-circle)
  (begin
    (ps-puts "/pscirc { %%  ... x y w| ")
    (ps-puts "   /w exch 36 mul def")
    (ps-puts "   /y exch 72 mul def")
    (ps-puts "   /x exch 72 mul def")
    (ps-puts "   newpath x y w 0 360 arc stroke } def")
    ))

;; Calls the circle routine.
;; Draws a circle at (x,y) of width "w".

(define (ps-call-circle x y w)
  (ps-puts (string-append (n-s x) (n-s y) 
               (n-s w) "pscirc"))
  )






;; Defines a filled-circle routine.

(define (ps-def-fillcirc)
  (begin
    (ps-puts "/psfillcirc { %%  ... x y w c| ")
    (ps-puts "   gsave setgray")
    (ps-puts "   /w exch 36 mul def")
    (ps-puts "   /y exch 72 mul def")
    (ps-puts "   /x exch 72 mul def")
    (ps-puts "   newpath x y w 0 360 arc")
    (ps-puts "   closepath fill grestore } def")
    ))


;; Calls the filled-circle routine;
;; Draws a circle at (x,y) of width "w" and color "c".

(define (ps-call-fillcirc x y w c)
  (ps-puts (string-append (n-s x) (n-s y) 
               (n-s w) (n-s c) "psfillcirc"))
  )







;; defines a line-drawing routine that takes 6 arguments:
;; starting x,y; endpoint x, y; line width; greyscale color
;; This is a horrible, kludgey, wasteful, slow thing, 
;; but very simple and flexible.

(define (ps-def-linedraw)
  (begin
    (ps-puts "%% A terribly flexible line-drawing routine.")
    (ps-puts "/pslinedraw { %% ..x1 y1 x2 y2 w c | ")
    (ps-puts "    gsave setgray setlinewidth")
    (ps-puts "    moveto lineto")
    (ps-puts "    stroke grestore } def")
    ))


;; all of these arguments should be floats.
(define (ps-call-linedraw x1 y1 x2 y2 w c)
  (ps-puts (string-append (n-s x1) " " 
			  (n-s y1) " "
			  (n-s x2) " "
			  (n-s y2) " "
			  (n-s w) " "
			  (n-s c) " pslinedraw")))


