


(define (gm-decode-genus type)
  (cond ( (eq? type 'b) "B ")
	( (eq? type 'B) "B ")
	( (eq? type 't) "T ")
	( (eq? type 'T) "T ")
	( (eq? type 'c) "C ")
	( (eq? type 'C) "C ")
	( (eq? type 'l) "L ")
	( (eq? type 'L) "L ")
	( (eq? type 's) "S ")
	( (eq? type 'S) "S ")
	( (eq? type 'g) "G ")
	( (eq? type 'G) "G ")
	))


(define (gm-gen-shader-make type name which args)
  (lambda (msg)
    (gm-puts (string-append "make " 
			    (gm-decode-genus type)
			    name " " 
			    (n-s which) " "
			    args))
    ))




(define (gm-turnon type which)
  (lambda (msg)
    (gm-puts (string-append "turnOn " 
			    (gm-decode-genus type)
			    (n-s which)
			    ))))


(define (gm-turnoff type which)
  (lambda (msg)
    (gm-puts (string-append "turnOff " 
			    (gm-decode-genus type)
			    (n-s which)
			    ))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;  BUMPS

;; Not many bumps available yet.

(define (gm-bump-default)
  (lambda (msg) (gm-puts "turnOn B 0")))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;  COLORS



(define (gm-color-GLMaterial which sides amb diff spec emi shin)
  (lambda (msg)
    (gm-puts (string-append "make C GLMaterial "
			    (n-s which) (n-s sides)
			    (v3-s amb) (v4-s diff)
			    (v3-s spec) (v3-s emi)
			    (n-s shin)
			    ))))


(define (gm-color-GLGlossy which sides diff)  (lambda (msg)
    (gm-puts (string-append "make C GLGlossy "
			    (n-s which) (n-s sides)
			    (v4-s diff)
			    ))))

(define (gm-color-GLPlastic which sides diff)  (lambda (msg)
    (gm-puts (string-append "make C GLPlastic "
			    (n-s which) (n-s sides)
			    (v3-s diff)
			    ))))

(define (gm-color-GLBack which front back)  (lambda (msg)
    (gm-puts (string-append "make C GLBack "
			    (n-s which) (v4-s front) (v3-s back)
			    ))))

(define (gm-color-GLWire which color)  (lambda (msg)
    (gm-puts (string-append "make C GLWire "
			    (n-s which) (v4-s color)
			    ))))

(define (gm-color-c4f which c4)  (lambda (msg)
    (gm-puts (string-append "make C c4f "
			    (n-s which) (v4-s c4)
			    ))))

(define (gm-color-c4finterp which c4a c4b)  (lambda (msg)
    (gm-puts (string-append "make C c4finterp "
			    (n-s which) (v4-s c4a) (v4-s c4b)
			    ))))


(define (gm-color-GLMatte which c4)  (lambda (msg)
    (gm-puts (string-append "make C GLMatte "
			    (n-s which) (v4-s c4)
			    ))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; GPRIMS


(define (gm-gprim-sphere which)  (lambda (msg)
    (gm-puts (string-append "make G sphere "
			    (n-s which)
			    ))))

(define (gm-gprim-cylinder which)  (lambda (msg)
    (gm-puts (string-append "make G cylinder "
			    (n-s which)
			    ))))

(define (gm-gprim-square which)  (lambda (msg)
    (gm-puts (string-append "make G square "
			    (n-s which)
			    ))))

(define (gm-gprim-triangle which)  (lambda (msg)
    (gm-puts (string-append "make G triangle "
			    (n-s which)
			    ))))

(define (gm-gprim-slice which width)  (lambda (msg)
    (gm-puts (string-append "make G slice "
			    (n-s which) (n-s width)
			    ))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; LIGHTS


(define (gm-light-GLLight GLAM-slot OGL-slot amb diff spec emi shin)
  (lambda (msg)
    (gm-puts (string-append "make L GLLight "
			    (n-s GLAM-slot) (n-s OGL-slot)
			    (v3-s amb) (v3-s diff)
			    (v3-s spec) (v4-s pos)
			    (v3-s dir)
			    ))))


(define (gm-light-GLPoint GLAM-slot OGL-slot color dieoff)
  (lambda (msg)
    (gm-puts (string-append "make L GLPoint "
			    (n-s GLAM-slot) (n-s OGL-slot)
			    (v3-s color) (n-s dieoff)
			    ))))


(define (gm-light-GLSpot GLAM-slot OGL-slot color focus dieoff)
  (lambda (msg)
    (gm-puts (string-append "make L GLSpot "
			    (n-s GLAM-slot) (n-s OGL-slot)
			    (v3-s color) 
			    (n-s focus) (n-s dieoff)
			    ))))


(define (gm-light-GLAmbient GLAM-slot OGL-slot color dieoff)
  (lambda (msg)
    (gm-puts (string-append "make L GLAmbient "
			    (n-s GLAM-slot) (n-s OGL-slot)
			    (v3-s color) (n-s dieoff)
			    ))))


(define (gm-light-GLDir GLAM-slot OGL-slot color)
  (lambda (msg)
    (gm-puts (string-append "make L GLDir "
			    (n-s GLAM-slot) (n-s OGL-slot)
			    (v3-s color)
			    ))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; SAMPLERS

(define (gm-sampler-pgl GLAM-slot filename)
  (lambda (msg)
    (gm-puts (string-append "make S pgl "
			    (n-s GLAM-slot) 
			    filename
			    ))))



(define (gm-sampler-stupid GLAM-slot x-steps y-steps close-x close-y)
  (lambda (msg)
    (gm-puts (string-append "make S stupid "
			    (n-s GLAM-slot) 
			    (n-s x-steps)
			    (n-s y-steps)
			    (if (eq? close-x 'y) "1 " "0 ")
			    (if (eq? close-y 'y) "1 " "0 ")
			    ))))



(define (gm-sampler-pgl GLAM-slot filename face-x-steps face-y-steps 
			spl-x-steps spl-y-steps spl-use)
  (lambda (msg)
    (gm-puts (string-append "make S pgl "
			    filename
			    (n-s GLAM-slot) 
			    (n-s face-x-steps) 
			    (n-s face-y-steps) 
			    (n-s spl-x-steps) 
			    (n-s spl-y-steps) 
			    (n-s spl-use) 
			    ))))


