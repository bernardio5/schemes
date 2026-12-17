
(define ri-inst-ctr 0)

(define (ri-inst-ctr++) (set! ri-inst-ctr (+ 1 ri-inst-ctr)))


;; this is wrong, but it sure looks good!
;; It makes a kind of scrolling dragon-curvish object.
;; Try it!

;; This is the helper routine; don't call it.
(define (ri-ering-helper-guy ax step-sz this-stop rad thing)
  (if (< this-stop 360)
      (begin
	(ri-puts (string-append "Translate " (v3-s rad)))
	(ri-puts (string-append "Rotation " (n-s this-stop) " " (v3-s ax) ))
				
	(thing 'recite)
	(ri-ering-helper-guy ax step-sz (+ this-stop step-sz) rad thing)
	)))


;; Call this routine. Argument types:
;; "ax", "rad": vectors. "thing": and RI-call generator.
;; "num-things" an integer.

(define (ri-ering ax rad thing num-things)
  (lambda (msg)
    (ri-puts "TransformBegin")
    (ri-indent++)
    (ri-ering-helper-guy ax (/ 360 num-things) 0 rad thing)
    (ri-indent--)
    (ri-puts "TransformEnd")
    ))









;; Puts a ring of "num-things" copies of "thing" around a circle
;; with radius "rad" (a vector), and axis "ax".

;; this is the helper function
(define (ri-ring-helper-guy ax step-sz this-stop rad name)
  (if (< this-stop 6.283)
      (begin
	(ri-puts "TransformBegin")
	(ri-puts (string-append "  Rotation " (n-s this-stop) " " (v3-s ax)))
	(ri-puts (string-append "  ObjectInstance " name))
	(ri-puts "TransformEnd")
	(ri-ring-helper-guy ax step-sz (+ this-stop step-sz) rad name)
	)))
  (ri-use "goose")


;; This is the routine to call.
(define (ri-ring ax rad thing num-things)
  (lambda (msg)
    (define name (n-s ri-inst-ctr))
    (ri-inst-ctr++)
    (ri-puts (string-append "ObjectDefine " name ))
    (ri-puts (string-append "   Translate " (v3-s rad)))
    (thing 'recite)
    (ri-puts "ObjectEnd")
    (ri-ring-helper-guy ax (/ 6.283 num-things) 
			(/ 6.283 num-things) rad name)
			
    ))










;; "ri-ring" rotates its things. This one won't.
;; with radius "rad" (a vector), and axis "ax".

;; this is the helper function
(define (ri-circle-helper-guy cross back step-sz this-stop things)
  (if (< this-stop 6.283)
      (begin
	(ri-puts "TransformBegin")
	(ri-indent++)
	(ri-puts (string-append "Translate " 
				(v3-s (v-add (sc-mult cross (sin this-stop))
					     (sc-mult back (cos this-stop))))))
	(thing 'recite)
	(ri-indent--)
	(ri-puts "TransformEnd")
	(ri-circle-helper-guy cross back step-sz (+ this-stop step-sz) things)
	)))
  

;; This is the routine to call.
(define (ri-circle up cross num-things thing)
  (lambda (msg)
    (ri-circle-helper-guy cross
			  (v-cross up cross)
			  (/ 6.283 num-things) 
			  0.0
			  thing)
    ))










;; This one uses "on-a-helix" to make a helical arrangement of things

;; this is the helper function
(define (ri-helix-helper-guy axis rad rate step-sz this-stop thing)
  (if (< this-stop 1.0)
      (begin
	(ri-puts "TransformBegin ")
	(ri-indent++)
	(ri-puts (string-append "Translate "
				(v3-s (on-a-helix2 '(0.0 0.0 0.0)
						   axis 
						   rad
						   rate
						   this-stop))))
	(thing 'recite)
	(ri-indent--)
	(ri-puts "TransformEnd")	 
	(ri-helix-helper-guy axis rad rate step-sz (+ this-stop step-sz) thing)
	)))


;; This is the routine to call.
(define (ri-helix axis rad rate num-things thing)
  (lambda (msg)
    (ri-helix-helper-guy axis
			 rad
			 rate 
			 (/ 1.0 num-things) 
			 0.0
			 thing)
    ))













;; This routine makes a row of things from the origin to
;; the given point. 

(define (ri-row-helper-guy step-t this-t vec name)
  (if (< this-t 1.0)
      (begin
	(ri-puts (string-append "Translate " (v3-s vec)))
	(ri-puts (string-append "ObjectInstance " name))
	(ri-row-helper-guy step-t
			   (+ this-t step-t)
			   vec
			   name)
	)))
			   

;; call this routine only. "pt" is a vector, num-things a scalar,
;; thing an object that does stuff in OI.

(define (ri-row pt num-things thing)
  (lambda (msg)
    (define name (n-s ri-inst-ctr))
    (ri-inst-ctr++)
    (ri-puts (string-append "ObjectDefine " name))
    (ri-indent++)
    (thing 'recite)
    (ri-indent--)
    (ri-puts "ObjectEnd")

    (ri-puts "TransformBegin ")
    (ri-indent++)
    (ri-row-helper-guy (/ 1 num-things)
		       (/ 1 num-things)
		       (sc-mult pt (/ 1.0 num-things))
		       name)
    (ri-indent--)
    (ri-puts "TransformEnd ")
    ))







; this routine winds a row along the y-axis

(define (ri-twisty-helper-guy axis this-step step-sz twist-fac thing)
  (if (< this-step 1.0)
      (begin
	((ri-xfsep
	  (ri-rotation axis (* this-step twist-fac))
	  (ri-translation (sc-mult axis this-step))
	  (thing 'display)
	  ))
	(ri-twisty-helper-guy axis (+ this-step step-sz) step-sz twist-fac thing)
	)))


(define (ri-twisty axis num-twists num-things thing)
  (lambda (msg)
    (ri-puts "TransformBegin")
    (ri-indent++)
    (ri-twisty-helper-guy axis 
			  0.0
			  (/ 1.0 num-things)
			  (* 2 3.14159 num-twists)
			  thing
			  )
    (ri-indent--)
    (ri-puts "TransformEnd")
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

(define (ri-mist n d obj)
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
	       ((ri-xfsep
		(ri-translation (sc-mult a d))
		obj
		) 'recite)
	       ))))))





;; Material: supported via objects. These do limited versions.

(define (ri-color c)
  (lambda (msg)
    (ri-puts "Material {")
    (ri-indent++)
    (ri-puts (string-append "diffuseColor " (v3-s c)))
    (ri-indent--)
    (ri-puts "}")
    ))


(define (ri-hsb-color c)
  (lambda (msg)
    (ri-puts "Material {")
    (ri-indent++)
    (ri-puts (string-append "diffuseColor " (v3-s (rybwh-2-rgb c))))
    (ri-indent--)
    (ri-puts "}")
    ))






;; randomly positioned on a sphere

(define (ri-shell n d obj)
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
	       ((ri-xfsep
		(ri-translation p0)
		obj
		) 'recite)
	       ))))
    ))
	      
     
(define (ri-rand-rot)
  (lambda (msg)
    (define a  (list (rand) (rand) (rand)))
    (define b (* 360.0 (rand)))
    ((ri-rotation a b) 'recite)
  ))

  
(define (ri-col-jit col how-far)
  (lambda (msg)
    (define c (rand))
    (define a (* how-far (* 1.0 (- c 0.5))))
    (define b (v-add col (list a 0.0 0.0)))
    ((ri-hsb-color b) 'recite)
  ))




