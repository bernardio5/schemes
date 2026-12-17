
(define oi-inst-ctr 0)

(define (oi-inst-ctr++) (set! oi-inst-ctr (+ 1 oi-inst-ctr)))


;; this is wrong, but it sure looks good!
;; It makes a kind of scrolling dragon-curvish object.
;; Try it!

;; This is the helper routine; don't call it.
(define (oi-ering-helper-guy ax step-sz this-stop rad thing)
  (if (< this-stop 360)
      (begin
	(oi-puts (string-append "Translation { translation " (v3-s rad) " } "))
	(oi-puts (string-append "Rotation { rotation "
				(v3-s ax) " "
				(n-s this-stop)
				" } "))
	(thing 'recite)
	(oi-ering-helper-guy ax step-sz (+ this-stop step-sz) rad thing)
	)))


;; Call this routine. Argument types:
;; "ax", "rad": vectors. "thing": and OI-call generator.
;; "num-things" an integer.

(define (oi-ering ax rad thing num-things)
  (lambda (msg)
    (oi-puts "Separator {")
    (oi-indent++)
    (oi-ering-helper-guy ax (/ 360 num-things) 0 rad thing)
    (oi-indent--)
    (oi-puts "}")
    ))









;; Puts a ring of "num-things" copies of "thing" around a circle
;; with radius "rad" (a vector), and axis "ax".

;; this is the helper function
(define (oi-ring-helper-guy ax step-sz this-stop rad name)
  (if (< this-stop 6.283)
      (begin
	(oi-puts "Separator { ")
	(oi-puts (string-append "Rotation { rotation "
				(v3-s ax) " "
				(n-s this-stop)
				" } "))
	(oi-puts (string-append "USE " name))
	(oi-puts " }")
	(oi-ring-helper-guy ax step-sz (+ this-stop step-sz) rad name)
	)))
  (oi-use "goose")


;; This is the routine to call.
(define (oi-ring ax rad thing num-things)
  (lambda (msg)
    (define name (string-append "ring" (n-s oi-inst-ctr)))
    (oi-inst-ctr++)
    (oi-puts (string-append "DEF " name " Separator { "))
    (oi-puts (string-append "   Translation { translation " (v3-s rad) " } "))
    (thing 'recite)
    (oi-puts "}")
    (oi-ring-helper-guy ax (/ 6.283 num-things) 
			(/ 6.283 num-things) rad name)
			
    ))










;; "oi-ring" rotates its things. This one won't.
;; with radius "rad" (a vector), and axis "ax".

;; this is the helper function
(define (oi-circle-helper-guy cross back step-sz this-stop things)
  (if (< this-stop 6.283)
      (begin
	(oi-puts "Separator { ")
	(oi-indent++)
	(oi-puts (string-append "Translation { translation " 
				(v3-s (v-add (sc-mult cross (sin this-stop))
					     (sc-mult back (cos this-stop))))
				" } "))
	(thing 'recite)
	(oi-indent--)
	(oi-puts " }")
	(oi-circle-helper-guy cross back step-sz (+ this-stop step-sz) things)
	)))
  

;; This is the routine to call.
(define (oi-circle up cross num-things thing)
  (lambda (msg)
    (oi-circle-helper-guy cross
			  (v-cross up cross)
			  (/ 6.283 num-things) 
			  0.0
			  thing)
    ))










;; This one uses "on-a-helix" to make a helical arrangement of things

;; this is the helper function
(define (oi-helix-helper-guy axis rad rate step-sz this-stop thing)
  (if (< this-stop 1.0)
      (begin
	(oi-puts "Separator { ")
	(oi-indent++)
	(oi-puts (string-append "Translation { translation " 
				(v3-s (on-a-helix2 '(0.0 0.0 0.0)
						   axis 
						   rad
						   rate
						   this-stop))
				" } "))
	(thing 'recite)
	(oi-indent--)
	(oi-puts " }")	 
	(oi-helix-helper-guy axis rad rate step-sz (+ this-stop step-sz) thing)
	)))


;; This is the routine to call.
(define (oi-helix axis rad rate num-things thing)
  (lambda (msg)
    (oi-helix-helper-guy axis
			 rad
			 rate 
			 (/ 1.0 num-things) 
			 0.0
			 thing)
    ))













;; This routine makes a row of things from the origin to
;; the given point. 

(define (oi-row-helper-guy step-t this-t vec name)
  (if (< this-t 1.0)
      (begin
	(oi-puts (string-append "Translation { translation " 
				(v3-s vec) " } "))
	(oi-puts (string-append "USE " name))
	(oi-row-helper-guy step-t
			   (+ this-t step-t)
			   vec
			   name)
	)))
			   

;; call this routine only. "pt" is a vector, num-things a scalar,
;; thing an object that does stuff in OI.

(define (oi-row pt num-things thing)
  (lambda (msg)
    (oi-puts "Separator { ")
    (define name (string-append "   row" (n-s oi-inst-ctr)))
    (oi-inst-ctr++)
    (oi-puts (string-append "   DEF " name " Separator { "))
    (thing 'recite)
    (oi-puts " }")
    (oi-indent++)
    (oi-row-helper-guy (/ 1 num-things)
		       (/ 1 num-things)
		       (sc-mult pt (/ 1.0 num-things))
		       name)
    (oi-indent--)
    (oi-puts " } ")
    ))







; this routine winds a row along the y-axis

(define (oi-twisty-helper-guy axis this-step step-sz twist-fac thing)
  (if (< this-step 1.0)
      (begin
	((oi-xfsep
	  (oi-rotation axis (* this-step twist-fac))
	  (oi-translation (sc-mult axis this-step))
	  (thing 'display)
	  ))
	(oi-twisty-helper-guy axis (+ this-step step-sz) step-sz twist-fac thing)
	)))


(define (oi-twisty axis num-twists num-things thing)
  (lambda (msg)
    (oi-puts "Separator {")
    (oi-indent++)
    (oi-twisty-helper-guy axis 
			  0.0
			  (/ 1.0 num-things)
			  (* 2 3.14159 num-twists)
			  thing
			  )
    (oi-indent--)
    (oi-puts "}")
    ))








;; a list of random numbers

(define (rlist n) 
  (begin
    (define result '())
    (for 1 n 1 
	 (lambda (i)
	   (begin
	     (set! result (cons (rand) result))
	     )))
    result))

;; A list of random lists
(define (rptlist n d)
  (begin
    (define result '())
    (for 1 n 1 
	 (lambda (i)
	   (begin
	     (set! result (cons (rlist d) result))
	     )))
    result
    ))





;; stuff translated a random distance from the origin

(define (oi-mist n d obj)
  (let ( (rl (rptlist n 3))
	 (a '())
	 )
    (lambda (msg)
      (for 0 (- n 1) 1 
	   (lambda (i)
	     (begin
	       (set! a (list-ref rl i))
	       (set! a (sc-mult (v-sub a (list 0.5 0.5 0.5)) 2.0))
	       (set! a (v-mult a (v-mult a a)))
	       ((oi-xfsep
		(oi-translation (sc-mult a d))
		obj
		) 'recite)
	       ))))))





;; Material: supported via objects. These do limited versions.

(define (oi-color c)
  (lambda (msg)
    (oi-puts "Material {")
    (oi-indent++)
    (oi-puts (string-append "diffuseColor " (v3-s c)))
    (oi-indent--)
    (oi-puts "}")
    ))


(define (oi-hsb-color c)
  (lambda (msg)
    (oi-puts "Material {")
    (oi-indent++)
    (oi-puts (string-append "diffuseColor " (v3-s (rybwh-2-rgb c))))
    (oi-indent--)
    (oi-puts "}")
    ))






;; randomly positioned on a sphere

(define (oi-shell n d obj)
  (let ( (rl (rlist (* 3 n)))
	 (pts '())
	 (p0 '())
	 )

    (lambda (msg)
      (for 0 n 1
	   (lambda (i)
	     (begin
	       (set! p0 (on-an-ovoid '(0.0 0.0 0.0)
				   '(0.0 1.0 0.0)
				   '(1.0 0.0 0.0)
				   (list-ref rl (* 2 i))
				   (list-ref rl (+ 1 (* 2 i)))
				   ))
	       (set! p0 (sc-mult p0 d))
	       ((oi-xfsep
		(oi-translation p0)
		obj
		) 'recite)
	       ))))
    ))
	      
     
(define (oi-rand-rot)
  (lambda (msg)
    (define a  (list (rand) (rand) (rand)))
    (define b (* 360.0 (rand)))
    ((oi-rotation a b) 'recite)
  ))

  
(define (oi-col-jit col how-far)
  (lambda (msg)
    (define c (rand))
    (define a (* how-far (* 1.0 (- c 0.5))))
    (define b (v-add col (list a 0.0 0.0)))
    ((oi-hsb-color b) 'recite)
  ))




