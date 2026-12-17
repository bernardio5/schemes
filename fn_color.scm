
;; ORDERING: (LIST HUE SATURATION INTENSITY)


; a word about what these things are supposed to be doing:
; RGB is adequate for specifying color, but nobody uses RGB space 
; to actually mix colors.
; they use color wheels. These routines let you talk about colors 
; the old-fashioned way: hue, saturation, brightness. 
; hue is the actual color. it's measured as an angle from 0 to 360. Since red is the
;     lowest-wavelength color, red is always 0 degrees. For the same reason, yellow
;     follows, then green, then blue, then purple.
;     Note: do you want a RGB wheel, with green at 120 degrees, or a RYB with 120=yellow?
;          Both are available. On the RGB wheel, yellow is opposite blue. On the RYB
;          wheel, orange is opposite blue. Depends on yer mood, i guess.
;    saturation is a measure of the amount of white in a color. This should be a number
;          between 0, no white, and 1, all white. Computer Geeks can think of this number
;          as the magnitude of the smallest number in the RGB triple.
;      brightness is a measure of the total amount of light given off by a color. 
;          Brightness goes from 1 (brite) to
;         0 (black). Geeks can think of this value as the length of the RGB vector.
;
; Wheel colors should be bandied about as three-number lists, just like RGB colors.
; Colors on the two wheels are interchangable, so be careful. Hue is just recorded as an
; angle until it's time to turn the wheel color into an RGB color so it can be displayed.
; Then use either RGB-wheel-2-RGB to get your RGB-wheel color or RYB-wheel-2-RGB to get
; your normal painter's wheel colors.

; Why do this?
;    1) Complementary colors become very easy. Just add 180!
;    2) Lots of triad theory I've heard about. 
;    3) I'm showing off. You didn't think of it, did you?
;    4) Hopefully, color interpolation and mixing will fall easily out of this.


; HOW TO USE THIS STUFF::
; like this:
;    (color (rybwh-2-rgb '(240 0.5 0.5)))
; This shows the regular "color" function, which expects an RGB triple. 
; The triple is provided by "rybwh-2-rgb", which converts its argument
; from a (hue saturation brightness) triple into an RGB, using a Red Yellow Blue 
; color wheel. You should get a dim pale blue.

; or this
;    (color (wheel-2-rgb (wheel-jit-hue '(180 1.0 0.9) 10)))
; this one uses "hue-jit", which returns a color with brightness 0.9, saturation 1.0,
; and hue within 10 degrees of 180 on a rgb color wheel- 180 => cyan.





; BUG DISCLAIMER: nyah, nyah, nyah.




; HELPER ROUTINES

; this routine returns the nth item in a list. none of that caddadr crap for me.
(define (getnth l n) 
  (if (or (= n 1) (eq? (cdr l) '()))
      (car l)
      (getnth (cdr l) (- n 1))
      ))


; my less-than-or-equals signs
(define (ge a b)
  (if (or (> a b) (= a b)) #t #f))
(define (le a b)
  (if (or (< a b) (= a b)) #t #f))


(define (inrange a x b)
  (if (or (= x a) (and (< a x) (< x b))) #t #f))








; this routine, given a color-wheel color that might contain some out-of-range values,
; makes sure everything's legal.
(define (wheel-norm c)
  (let* ((h (car c))
	 (s (cadr c))
	 (b (caddr c))
	 (newh (- h (* 360 (floor (/ h 360)))))
	 (news (cond ((> s 1) (- s (floor s)))
		     ((< s 0) (* -1 (- s (ceiling s))))
		     (else s)))
	 (newb (cond ((> b 1) (- b (floor b)))
		     ((< b 0) (* -1 (- b (ceiling b))))
		     (else b)))
	 )
    (list newh news newb)))






; this routine, given a (hue saturation intensity) triplet, returns the 
; corresponding RGB triple. "hue" is measured in degrees around a color-wheel
; with red at 0 degrees, green at 120 and blue at 240.
; ------------------------>   THIS IS THE RGB-WHEEL ROUTINE.
(define (wheel-2-rgb c)
  (let* ( (theta (modulo (car c) 360))
	  (sat (cadr c))
	  (inten (caddr c))

	  ; the color wheel has 6 sections, each bounded by colors with 1 or 2 
	  ; full-on colors and 2 or 1 colors set to 0: red, yellow, green, cyan, etc.
	  (section (cond ((inrange   0 theta  60) 1)
			 ((inrange  60 theta 120) 2)
			 ((inrange 120 theta 180) 3)
			 ((inrange 180 theta 240) 4)
			 ((inrange 240 theta 300) 5)
			 ((inrange 300 theta 360) 6)
			 ))
	  
	  (R (cond ((= section 1) inten)
		   ((= section 2) (* inten (min 1.0 (+ sat (/ (- 120 theta) 60)))))
		   ((= section 3) (* inten sat))
		   ((= section 4) (* inten sat))
		   ((= section 5) (* inten (min 1.0 (+ sat (/ (- theta 240) 60)))))
		   ((= section 6) inten)))
	  (G (cond ((= section 1) (* inten (min 1.0 (+ sat (/ theta 60)))))
		   ((= section 2) inten)
		   ((= section 3) inten)
		   ((= section 4) (* inten (min 1.0 (+ sat (/ (- 240 theta) 60)))))
		   ((= section 5) (* inten sat))
		   ((= section 6) (* inten sat))))
	  (B (cond ((= section 1) (* inten sat))
		   ((= section 2) (* inten sat))
		   ((= section 3) (* inten (min 1.0 (+ sat (/ (- theta 120) 60)))))
		   ((= section 4) inten)
		   ((= section 5) inten)
		   ((= section 6) (* inten (min 1.0 (+ sat (/ (- 360 theta) 60)))))))
	  )
    (list R G B)))







; ------------------------>   THIS IS THE RYB-WHEEL ROUTINE.
; it's kinda experimental since all I did was skootch the "yellow' angle over to 120 degrees.
; At the expense of the yellow-to-green-to-cyan-to-blue range. See for yourself.
(define (rybwh-2-rgb c)
  (let* ( (theta (- (car c) (* 360 (floor (/ (car c) 360)))))
	  (sat (getnth c 2))
	  (inten (getnth c 3))
	 
	  ; the color wheel has 6 sections, each bounded by colors with 1 or 2 
	  ; full-on colors and 2 or 1 colors set to 0: red, yellow, green, cyan, etc.
	  (section (cond ((inrange   0 theta 120) 1)
			 ((inrange 120 theta 180) 2)
			 ((inrange 180 theta 210) 3)
			 ((inrange 210 theta 240) 4)
			 ((inrange 240 theta 300) 5)
			 ((inrange 300 theta 360) 6)
			 ))
	  ; actually set the triple
	  (R (cond ((= section 1) inten)
		   ((= section 2) (* inten (min 1.0 (+ sat (/ (- 180 theta) 60)))))
		   ((= section 3) (* inten sat))
		   ((= section 4) (* inten sat))
		   ((= section 5) (* inten (min 1.0 (+ sat (/ (- theta 240) 60)))))
		   ((= section 6) inten)))
	  (G (cond ((= section 1) (* inten (min 1.0 (+ sat (/ theta 120)))))
		   ((= section 2) inten)
		   ((= section 3) inten)
		   ((= section 4) (* inten (min 1.0 (+ sat (/ (- 240 theta) 30)))))
		   ((= section 5) (* inten sat))
		   ((= section 6) (* inten sat))))
	  (B (cond ((= section 1) (* inten sat))
		   ((= section 2) (* inten sat))
		   ((= section 3) (* inten (min 1.0 (+ sat (/ (- theta 180) 30)))))
		   ((= section 4) inten)
		   ((= section 5) inten)
		   ((= section 6) (* inten (min 1.0 (+ sat (/ (- 360 theta) 60)))))))
	  )
    (list R G B)))












; these routines have in common the general goal of making one color more "like" another.
; they are all color-wheel independent

; this returns c1 with c2's hue 
(define (wheel-like-hue c1 c2)
  (wheel-norm (list (car c2) (getnth c1 2) (getnth c1 3))))

; this returns c1 with c2's saturation
(define (wheel-like-sat c1 c2)
  (wheel-norm (list (car c1) (genth c2 2) (getnth c1 3))))

; this returns c1 with c2's brightness
(define (wheel-like-bri c1 c2)
  (wheel-norm (list (car c1) (getnth c1 2) (getnth c2 3))))

; duh.







; these routines are the "set" functions.
; weel-indep.

(define (wheel-set-hue c h)
  (wheel-norm (list h (getnth c 2) (getnth c 3))))

(define (wheel-set-sat c h)
  (wheel-norm (list (car c) h (getnth c 3))))

(define (wheel-set-bri c h)
  (wheel-norm (list (car c) (getnth c 2) h)))

; an oop-driven no-brainer.







; complementary hue! Wheel-dependent results, of course, but hey!
(define (wheel-comp c)
  (wheel-norm (list (+ 180 (car c)) (getnth c 2) (getnth c 3))))


; i don't know how well complementary saturations and brightnesses are defined,
; or what they would be besides this.
(define (wheel-comp-sat c)
  (wheel-norm (list (car c) (- 1 (getnth c 2)) (getnth c 3))))

(define (wheel-comp-bri c)
  (wheel-norm (list (car c) (getnth c 2) (- 1 (getnth c 3)))))





;; Linear interpolation for color shifts. This way, "color.scm"
;; doesn't need "vectors.scm".

(define (v-lerp-helper-guy a d u)
  (if (eq? a '())
    '()
    (cons (+ (car a) (* u (car d)))
          (v-lerp-helper-guy (cdr a) (cdr d) u))
    ))


(define (v-lerp a b u)
  (v-lerp-helper-guy a (v-sub b a) u)) 



; this is a helper function that interps between two real numbers, linearly.
(define (wheel-interp c1 c2 t)
  (wheel-norm (v-lerp c1 c2 t)))
		






; this function gives a high-saturation (if that means "pure")
; color between red and yellow of a specified brightness.

(define (earthy red-yel brite)
  (rybwh-2-rgb (list (* 120 red-yel) 0 brite)))







;; Stochastic functions:
;; These functions use the "(rand)" function, which, 
;; in Ox, returns a random number between 0 and 1.
;; Random numbers are not part of R4Rs, so these functions, 
;; though not error-causing, are not guaranteed to work.





; this routine, given a "color wheel" triplet, jitters the "hue" of the triplet
; This routine is wheel-coloration independent.
; "mag" gives the maximim allowable size of the shift.
; This routine assumes that "c" is a legal wheel-color
(define (wheel-jit-hue c mag)
  (wheel-norm (list (+ (car c) (* 2 (* mag (- (rand) 0.5))))
		    (getnth c 2)
		    (getnth c 3))))

; jitters saturation
(define (wheel-jit-sat c mag)
  (wheel-norm (list (car c)
		    (+ (getnth c 2) (* 2 (* mag (- (rand) 0.5))))
		    (getnth c 3))))

; jitters intensity
(define (wheel-jit-int c mag)
  (wheel-norm (list (car c)
		    (car (cdr c))
		    (+ (getnth c 3) (* 2 (* mag (- (rand) 0.5)))))))





; this routine, "a"% of the time, returns a color pretty near "c"
; But look out! (1-"a")% of the time, it returns the "c"'s complement!
; That's the hue complement. "c" is a wheel-color, 0<a<99.
(define (hue-mix c a)
  (let ((chance (rand)))
    (cond ((< chance a) (wheel-jit-hue c 10))
	  (else (wheel-jit-hue (wheel-comp c) 5)))))






