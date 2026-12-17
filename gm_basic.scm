



;; display lists
(define (gm-newDL which)
  (lambda (msg)
    (gm-puts (string-append "newDL " (n-s which)))
    ))

(define (gm-callDL which)
  (lambda (msg)
    (gm-puts (string-append "callDL " (n-s which)))
    ))

(define (gm-endDL which)
  (lambda (msg)
    (gm-puts (string-append "endDL " (n-s which)))
    ))


(define (gm-iterateDL which how-many)
  (lambda (msg)
    (gm-puts (string-append "iterate " (n-s which) (n-s how-many)))
    ))



;; make, turnOn, and turnOff are in "gm_shaders.scm"


;; vis lists

(define (gm-newList which)
  (lambda (msg)
    (gm-puts (string-append "newList " (n-s which)))
    ))

(define (gm-endList)
  (lambda (msg)
    (gm-puts "endList ")
    ))

(define (gm-useList which)
  (lambda (msg)
    (gm-puts (string-append "useList " (n-s which)))
    ))

(define (gm-iterList which howmany)
  (lambda (msg)
    (gm-puts (string-append "iterList " (n-s which) (n-s howMany)))
    ))



;; matrices and transforms 

(define (gm-ID)
  (lambda (msg)
    (gm-puts "ID ")
    ))



(define (gm-rotation ax deg)
  (lambda (msg)
    (gm-puts (string-append "rotate " (v3-s ax) " " (n-s deg)))
    ))

(define (gm-translation v)
  (lambda (msg)
    (gm-puts (string-append "trans " (v3-s v)))
    ))

(define (gm-xlate v)
  (lambda (msg)
    (gm-puts (string-append "trans " (v3-s v)))
    ))

(define (gm-scale how)
  (lambda (msg)
    (gm-puts (string-append "scale " (v3-s how)))
    ))
 
(define (gm-uscale how)
  (lambda (msg)
    (gm-puts "uscale " (n-s how))
    ))

(define (gm-push-mx)
  (lambda (msg)
    (gm-puts "pushMx ")
    ))

(define (gm-pop-mx)
  (lambda (msg)
    (gm-puts "popMx ")
    ))

(define (gm-load-mx top-row r2 r3 bottom-row)
  (lambda (msg)
    (gm-puts (string-append "loadMx " 
			    (v4-s top-row) 
			    (v4-s r2) 
			    (v4-s r3) 
			    (v4-s bottom-row)))
    ))


(define (gm-mx-mode which)
  (cond ( (eq? which 'v) (lambda (msg) (gm-puts "mxMode v")) )
	( (eq? which 'm) (lambda (msg) (gm-puts "mxMode m")) )
	( (eq? which 't) (lambda (msg) (gm-puts "mxMode t")) )
	))



;; Transform Separator helper & function.
(define (gm-sep-helper-guy kid-list)
  (if (eq? kid-list '())
      't
      (begin
	((car kid-list) 'recite)
	(gm-sep-helper-guy (cdr kid-list))
	)))


(define (gm-sep . children)
   (lambda (msg)
    (gm-puts "pushMx ")
    (gm-sep-helper-guy children)
    (gm-puts "popMx")
    ))

 




;; light and texture usage


(define (gm-use-lights)
  (lambda (msg)
    (gm-puts "useLights ")
    ))

(define (gm-dont-light)
  (lambda (msg)
    (gm-puts "dontLight ")
    ))

(define (gm-use-tex)
  (lambda (msg)
    (gm-puts "useTex ")
    ))

(define (gm-dont-tex)
  (lambda (msg)
    (gm-puts "dontTex ")
    ))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; buffer manipulation



(define (gm-clear-color rgba)
  (lambda (msg)
    (gm-puts (string-append "clear " (v4-s rgba)))
    ))


(define (gm-set-buffer which)
  (lambda (msg)
    (cond 
     ( (eq? which 'a) (gm-puts "setBuffer a") )
     ( (eq? which 'b) (gm-puts "setBuffer b") )
     ( (eq? which 'c) (gm-puts "setBuffer c") )
     ( (eq? which 'd) (gm-puts "setBuffer d") )
     )))

(define (gm-clear-depth u)
  (lambda (msg)
    (gm-puts (string-append "clearDepth " (n-s u)))
    ))


(define (gm-accum u)
  (lambda (msg)
    (gm-puts (string-append "accum " (n-s u)))
    ))

(define (gm-accum-load u)
  (lambda (msg)
    (gm-puts (string-append "aLoad " (n-s u)))
    ))

(define (gm-accum-return u)
  (lambda (msg)
    (gm-puts (string-append "aReturn " (n-s u)))
    ))

(define (gm-accum-add u)
  (lambda (msg)
    (gm-puts (string-append "aAdd " (n-s u)))
    ))

(define (gm-accum-mult u)
  (lambda (msg)
    (gm-puts (string-append "aMult " (n-s u)))
    ))

(define (gm-accum-clear rgba)
  (lambda (msg)
    (gm-puts (string-append "aClear " (v4-s rgba)))
    ))






;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; windowing


(define (gm-lookat eye coi up)
  (lambda (msg)
    (gm-puts (string-append "lookat " 
			    (v3-s eye)
			    (v3-s coi)
			    (v3-s up)))
    ))

(define (gm-frustum a b c d e f)
  (lambda (msg)
    (gm-puts (string-append "frustum " 
			    (n-s a) (n-s b)
			    (n-s c) (n-s d) 
			    (n-s e) (n-s f)))
    ))

(define (gm-ortho a b c d e f)
  (lambda (msg)
    (gm-puts (string-append "ortho " 
			    (n-s a) (n-s b)
			    (n-s c) (n-s d) 
			    (n-s e) (n-s f)))
    ))

(define (gm-perspective a b c d)
  (lambda (msg)
    (gm-puts (string-append "perspective " 
			    (n-s a) (n-s b)
			    (n-s c) (n-s d)))
    ))

(define (gm-viewport a b c d)
  (lambda (msg)
    (gm-puts (string-append "viewport " 
			    (n-s a) (n-s b)
			    (n-s c) (n-s d)))
    ))

(define (gm-win-open s a b c d)
  (lambda (msg)
    (gm-puts (string-append "winopen " s " "
			    (n-s a) (n-s b)
			    (n-s c) (n-s d)))
    ))


(define (gm-swap-buffers)
  (lambda (msg)
    (gm-puts "swapBuffers ")
    ))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; etc! etc! etc! etc!


(define (gm-capture s a b c d)
  (lambda (msg)
    (gm-puts (string-append "capture " s " "
			    (n-s a) (n-s b)
			    (n-s c) (n-s d)))
    ))


(define (gm-sleep a)
  (lambda (msg)
    (gm-puts (string-append "sleep " (n-s a)))
    ))


(define (gm-stop)
  (lambda (msg)
    (gm-puts (string-append "sleep "))
    ))


(define (gm-comment str)
  (lambda (msg)
    (gm-puts (string-append "/ " str))
    ))


(define (gm-open-glin-file str)
  (lambda (msg)
    (gm-puts (string-append "openFile " str))
    ))


(define (gm-close-glin-file)
  (lambda (msg)
    (gm-puts "closeFile ")
    ))


(define (gm-quit)
  (lambda (msg)
    (gm-puts "quit ")
    ))