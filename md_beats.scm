
;; A beat is a list of numbers: (list period offset duration key# vel)
;; All time units should be given in divisions, perhaps via
;; some translating function in md_file.scm

;; There are two uses for beats:
;; 1) to generate a note list for a track.
;; 2) to generate a set of values for a spline and animate.

;; But we're going to focus on note-lists for now.

(define (bts-pd beat) (car beat))
(define (bts-os beat) (cadr beat))
(define (bts-dr beat) (caddr beat))
(define (bts-ky beat) (cadddr beat))
(define (bts-vl beat) (caddddr beat))


;; returns a note-list containing "reps" beats. 
;; call with so-far == '()

;; note = (list abs-t dt duration note# vel)

(define (md-beat->note-list reps beat time-so-far so-far)
  (if (eq? reps 0)
      so-far
      (if (eq? so-far '())   ;; first beat!
	  (md-beat->note-list (- reps 1) beat (+ time-so-far (bts-os beat))
			      (cons (list (bts-os beat) (bts-os beat)
					  (bts-dr beat) (bts-ky beat)
					  (bts-vl beat)) so-far))
	  (md-beat->note-list (- reps 1) beat (+ time-so-far (bts-pd beat))
			      (cons (list (+ time-so-far (bts-pd beat)) 
					  (bts-pd beat)
					  (bts-dr beat) (bts-ky beat)
					  (bts-vl beat)) so-far))
	  )))





;; Converts a list of beats into a single note list. 
;; Note that standard note lists have the notes in reverse order.
;; call with results='()

(define  (md-beat-list->note-list reps beats results)
  (if (eq? beats '())
      results
      (md-beat-list->note-list reps (cdr beats) 
           (md-merge-notelists results 
		(md-beat->note-list reps (car beats) 0.0 '())))
      ))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; These routines build beat lists
;; period is in "seconds"-- units of *fn-time*

(define (fn-reggae-beat period amp)
  (list (list period (* period 0.5) (* period 0.125) amp) 
	(list period (* period 0.75) (* period 0.125) amp) 
	))

(define (fn-waltz-beat period amp)
  (list (list period (* period 0.333) (* period 0.1666) amp) 
	(list period (* period 0.666) (* period 0.1666) amp) 
	))

(define (fn-straight-beat period amp duration)
  (list (list period (* period 0.333) (* period duration) amp)))







;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; These routines take beat lists and perform operations on them


;; returns a list with the nth element removed.

(define (remove-nth-beat beatL which)
  (if (> (length beatL) (- which 1))
      (remove-nth-beat-helper beatL which '())
      beatL
      ))

(define (remove-nth-beat-helper beatl which res)
  (if (eq? which 0) 
      (append (reverse res) (cdr beatl))
      (remove-nth-beat-helper (cdr beatl) (- which 1) 
			      (cons (car beatl) res))))


(define (replace-beat-generic beatL which-beat op)
  (if (< (length beatL) which-beat)
      (replace-beat-generic-helper beatL which-beat op '())
      beatL))
  
(define (replace-beat-generic-helper beatL which-beat op res)
  (if (eq? which-beat 0)
      (append (reverse res) (list (op (car beatL))) (cdr beatL))
      (replace-beat-generic-helper (cdr beatL) (- which-beat 1) op 
				   (cons (car beatL) res))
      ))





(define (replace-all-generic beatL op)
  (replace-beat-generic-helper beatL op '()))
  
(define (replace-all-generic-helper beatL op res)
  (if (eq? beatL '())
      (reverse res)
      (replace-beat-generic-helper (cdr beatL) 
				   op
				   (cons (op (car beatL)) res)
				   )))



(define (normalize-beat beat)
  (let ( (per (car beat))
	 (star (cadr beat))
	 (dur (caddr beat))
	 (rema (cdddr beat))
	 )
  (if (< per star) (set! star (fraction star)))
  (if (< 0.0 (+ star dur)) (set! star (fraction star)))
  (cons per (cons star rema))
  ))






(define (apply-n-times-to-beat n beat op)
  (if (eq? n 0) beat
      (apply-n-times-to-beat (- n 1) (op beat) op)))





;; creates from "beat" a list of "howmany" beats,
;; the i-th of which is the result of i applications of "op" to "beat"

(define (generic-beat-series howlong beat op)
  (generic-beat-series howlong beat op '()))

(define (generic-beat-series-helper howlong beat op res)
  (if (eq? howlong 0) result
      (generic-beat-series-helper (- howlong 1) beat op 
		   (cons (apply-n-times-to-beat howlong	beat op) res)
		   )))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Operations on single beats

;; These functions implement a function that
;; replaces one beat with several that take 
;; the same amount of time as the one and fall in the same
;; place in the measure.

(define (trill-beat beat how-many)
  (trill-beat-helper (car beat) 
		     (cadr beat) 
		     (/ (caddr beat) how-many)
		     (cdddr beat)
		     0
		     how-many
		     '()))


(define (trill-beat-helper per star dur rema which how-many result)
  (if (eq? which how-many)
      result
      (trill-beat-helper per star dur rema (+ which 1) how-many
			 (cons (cons per (cons (+ star (* dur which)) 
					       (cons dur rema)))
			       result))))


(define (trill-nth-beat beatL which-beat how-many)
  (replace-beat-generic-helper beatL 
			       which-beat 
			       (lambda (beat) (trill-beat beat how-many))
			       '()))







;; this takes a beat and moves it back in its measure 
;; by a length of time equal to its duration

(define (stagger-beat beat)
  (cons (car beat) 
	(cons (+ (cadr beat) (caddr beat))
	      (cddr beat))))


(define (stagger-nth-beat beatL which-beat)
  (replace-beat-generic-helper beatL 
			       which-beat 
			       (lambda (beat) (stagger-beat beat))
			       '()))







;; this takes a beat and moves it in its measure 
;; by a length of time u

(define (move-beat beat u)
  (cons (car beat) 
	(cons (+ (cadr beat) u)
	      (cddr beat))))


(define (move-nth-beat beatL which-beat u)
  (replace-beat-generic-helper beatL 
			       which-beat 
			       (lambda (beat) (stagger-beat beat u))
			       '()))






;; This takes a beat and returns its mirror image
;; in its measure

(define (mirror-beat beat)
  (cons (car beat)
	(cons (- (car beat) (cadr beat))
	      (cddr beat))))


(define (mirror-nth-beat beatL which-beat)
  (replace-beat-generic-helper beatL 
			       which-beat 
			       (lambda (beat) (mirror-beat beat))
			       '()))


(define (mirror-all-beats beatL)
  (replace-beat-generic-helper beatL 
			       (lambda (beat) (mirror-beat beat))
			       '()))







;; This one takes a beat and multiplies its peroid by n
;; so this could be slower or faster.

;; this version scales period only, which affects
;; duration and start times also

(define (scale-beat-period beat n)
  (cons (* n (car beat))
	(cdr beat)))



;; this version scales period, and resets start time
;; and duration so that they will seem not to change
;; relative to beat beginning.

(define (scale-beat-period2 beat n)
  (cons (* n (car beat))
	(cons (/ (cadr beat) n)
	      (cons (/ (caddr beat) n)
		    (cdddr beat)))))


;; Same thing, but now beat contents end up next to 
;; the end of the measure.

(define (scale-beat-period-end beat n)
  (cons (* n (car beat))
	(cons (+ (/ (- n 1) n) (/ (cadr beat) n))
	      (cons (/ (caddr beat) n)
		    (cdddr beat)))))








;; This one takes a beat and multiplies its duration by n.

(define (scale-beat-duration beat n)
  (cons (car beat)
	(cons (cadr beat)
	      (cons (* n (caddr beat))
		    (cdddr beat)))))







;; This one scales the amplitude by n

(define (scale-beat-amp beat n)
  (cons (car beat)
	(cons (cadr beat)
	      (cons (caddr beat)
		    (cons (* n (cadddr beat))
			  (cddddr beat))))))






;; This one sets the amplitude

(define (set-beat-amp beat newa)
  (cons (car beat)
	(cons (cadr beat)
	      (cons (caddr beat)
		    (cons newa (cddddr beat))))))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Now we need switching functionality so that beatlists
;; can be manipulated

;; A switched beatlist is a list containing a beatlist
;; and a function of *fn-time* that is 0 for the entire time
;; you don't want the beatlist to be on. Strangely enough, 
;; you can use a beat for this. In fact, you could use a 
;; beat list for this. 


;; This function takes an s-b-l and, if the 
;; switcher beat returns a non-0 function, 
;; evaluates the accompanying beatlist

(define (eval-one-s-b-l s-b-l)
  (begin
    (define sw (fn-multi-beats (car s-b-l)))
    (if (eq? sw 0.0)
	0.0
	(* sw (fn-multi-beats (cdr s-b-l)))
	)))




