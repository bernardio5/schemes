
;; This file plus "forces.al" gives the code for a simple particle-system
;; maniplulator in scheme.



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;  globals declarations 

(define *psys-pix-per-meter* 10)

(define *psys-pos*   0)
(define *psys-vel*   3)
(define *psys-acc*   6)
(define *psys-for*   9)
(define *psys-mass* 12)
(define *psys-id*   13)
(define *psys-opos* 14)
(define *psys-ovel* 17)
(define *psys-oacc* 20)
(define *psys-num-dof* 23)  ; number of numbers needed to describe a particle

(define *psys-type*  0)
(define *psys-mode*  1)
(define *psys-p1*    2)
(define *psys-p2*    3)
(define *psys-p3*    4)
(define *psys-p4*    5)
(define *psys-k*     6)
(define *psys-len*   7)
(define *psys-amp*   8)
(define *psys-mean*  9)
(define *psys-pd*   10)
(define *psys-offst* 11)
(define *psys-charge* 12)
(define *psys-num-f-consts* 13)    ; the number of constants a force needs

(define *psys-type-spring*   0)
(define *psys-type-rivet*    1)
(define *psys-type-piston*   2)
(define *psys-type-grav*     8)
(define *psys-type-drag*     7)
(define *psys-type-charge*   4)
(define *psys-type-vortex*   5)
(define *psys-num-f-types* 7) 

(define *psys-mode-first*    1)
(define *psys-mode-field*    2)
(define *psys-mode-reactor*  3)
(define *psys-num-f-modes* 3)

















;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; mx manipulation

;; To set a piece of the state, use this function
(define (psys-set-mx-fn start-indx vec vec-len state)
  (if (= vec-len 0) 't
      (begin
	(vector-set! state start-indx (car vec))
	(psys-set-mx-fn (+ start-indx 1)
			(cdr vec)
			(- vec-len 1)
			state
			))))




;; to get some state vector, use this!
(define (psys-get-mx-fn start-indx vec-len state)
  (psys-get-mx-fn-helper start-indx vec-len state '()))

(define (psys-get-mx-fn-helper start-indx vec-len state so-far)
  (if (= vec-len 0)
      (reverse so-far)
      (psys-get-mx-fn-helper (+ start-indx 1)
			     (- vec-len 1)
			     state
			     (cons (vector-ref state start-indx) so-far)
			     )
      ))




; to increment some part of state, use this
(define (psys-inc-mx-fn start-indx vec vec-len state)
  (if (= vec-len 0) 't
      (begin
	(vector-set! state start-indx (+ (car vec) (vector-ref state start-indx)))
	(psys-inc-mx-fn (+ start-indx 1)
			(cdr vec)
			(- vec-len 1)
			state
			))))



; to replace some parts of state with non-'() values, use this.
(define (psys-rep-mx-fn start-indx vec vec-len state)
  (if (= vec-len 0) 't
      (begin
	(if (not (eq? (car vec) '()))
	    (begin
	      (vector-set! state start-indx (car vec))
	      (psys-rep-mx-fn (+ start-indx 1)
			    (cdr vec)
			    (- vec-len 1)
			    state
			    )
	    ))
	))
  )






; does individual settings. assumes that settings is what you want.
;; Frankly, I don't remember what this one is supposed to do.
 
;(define (psys-settings-fn which ndof set-list len-vec grid )
;  (if (< (length set-list) 2) 
;      't
;      (begin 
;	(psys-set-mx-fn (+ (* which ndof) (car set-list))
;			(car (cdr set-list))
;			(vector-ref len-vec (car set-list))
;			grid
;			)
;	(psys-settings-fn which ndof (cddr set-list) len-vec grid)
;	)))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; trash

(define *part-state-vec* (make-vector *num-dof*))

(psys-set-mx-fn 0 
		(list 3 0 0 
		      3 0 0 
		      3 0 0
		      3 0 0
		      1 
		      1
		      3 0 0
		      3 0 0
		      3 0 0)
		*num-dof*
		*part-state-vec*)

(define (get-part-vec-len x)
  (vector-ref *part-state-vec* x))

(define *force-state-vec* (make-vector *num-f-consts*))

(psys-set-mx-fn 0 
		(list 1 1 1 1    1 1 1 1   1 1 1 1   1)
		*num-f-consts*
		*force-state-vec*)

(define (get-force-vec-len x)
  (vector-ref *force-state-vec* x))










;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; ART FUNCTIONS

(define (p-art p-vec)
  (separator
    (translate (list (getnth p-vec 1) (getnth p-vec 2) (getnth p-vec 3)))
    (uscale 0.1)
    (sphere)
))


;; draws-all-particles
(define (draw-all-parts state num-p)
  (for i 0 (- num-p 1) 1
       (p-art (psys-get-mx-fn (* i *num-dof*) *num-dof* state))
       ))




; took a lot of stuff out to make the file edit better 
(load "~mcdonald/ox/libs/forces.al")











;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; The main object







; message format: (list 'get 'part 'pos)

; several message formats:
; the bulk format just specifies a vector with one entry per degree of 
; of the object. This is not too legible, but fast and general.
; the specific format gives field *names* (numbers) and arguments.
; harder to do and therefore to be done later.




(define (make-loader-psys mp mf)
  (let (
	(maxparts mp)
	(maxforces mf)
	(num-parts 0)
	(num-forces 0)
	(state (make-vector (* mp *num-dof*)))
	(forces (make-vector (* mf *num-f-consts*)))

	(def-mass 1)     ; default particle values 
	(def-id 0)
	(def-pos '(0 0 0))
	(def-vel '(0 0 0))
	(def-acc '(0 0 0))
	(def-for '(0 0 0))
	(def-time-step 0.05)
	(def-t 0.0)
	(def-k 0.1)           ; default spring values
	(def-len-fact 1) 
	(def-charge 1)      ; default charge values

	(global-grav '(0 -0.1 0))       ; you know what these are
	(global-drag 0.99)
	)


    (define (part-defaults)
      (append def-pos def-vel def-acc def-for 
	      (list def-mass 0 0 def-id 0 0) 
	      (list 0 0 0 0 0 0 0 0 0)))
    
    (define (force-defaults type)
      (cond
       ( (= type *type-spring*)
	 (list *type-spring* *mode-first* 0   0 0 0   def-k def-len-fact 0   0 0 0  0) )
       ( (= type *type-rivet*)
	 (list *type-rivet* *mode-reactor* 0  0 0 0   0 0 0       0 0 0  0) )
       ( (= type *type-piston*)
	 (list *type-piston* *mode-first* 0   0 0 0   def-k def-len-fact 0   0 0 0  0) )
       (else (print (list "unimplemented force type:" type)))
       ))


    (define (set-def-mass m) (set! def-mass m))
    (define (set-def-id a)   (set! def-id a))
    (define (set-def-pos p)  (set! def-pos p))
    (define (set-def-vel v)  (set! def-vel v))
    (define (set-def-acc a)  (set! def-acc a))
    (define (set-def-time-step a) (set! def-time-step a))
    (define (set-def-t t) (set! def-t t))

    (define (set-def-k a)    (set! def-k a))
    (define (set-def-len-fact a) (set! def-len-fact a))
    (define (set-def-charge c) (set! def-charge c))
    (define (set-global-grav a) (set! global-grav a))
    (define (set-global-drag a) (set! global-drag a))


    (define (make-part settings)
      (begin
	(define p-indx (* *num-dof* num-parts))
	(psys-set-mx-fn p-indx (part-defaults) *num-dof* state)
	(psys-settings-fn num-parts *num-dof* settings *part-state-vec* state )
 	(set! num-parts (+ 1 num-parts))
	))

      
    (define (make-force type settings)
      (begin
	(define f-indx (* *num-f-consts* num-forces))
	(psys-set-mx-fn f-indx (force-defaults type) *num-f-consts* forces)
	(psys-settings-fn num-forces *num-f-consts* settings *force-state-vec* forces )
	(init-force num-forces state forces)
	(set! num-forces (+ 1 num-forces))
	))
    
    (define (do-ts ts)
      (begin
	(do-forces def-t ts state num-parts forces num-forces global-drag global-grav)
	(move-part-euler num-parts *num-dof* state ts) 
	(set! def-t (+ def-t ts))
	(print "tick!")
	)
      )

    


    (lambda (msg) 
      (cond
       ((eq? (getnth msg 1) 'inc)
	(cond 
	 ((eq? (getnth msg 2) 'part)
	  (lambda (which vec) (psys-inc-mx-fn (+ (* which *num-dof*) (getnth msg 3))
					      vec
					      (get-part-vec-len (getnth msg 3))
					      state)))
	 ((eq? (getnth msg 2) 'force)
	  (lambda (which vec) (psys-inc-mx-fn (+ (* which *num-f-consts*) (getnth msg 3))
					      vec
					      (get-force-vec-len (getnth msg 3))
					      forces)))
	 (else (error (list "psys: bad message:" msg)))
	 ))
       ((eq? (getnth msg 1) 'get)
	(cond 
	 ((eq? (getnth msg 2) 'part)
	  (lambda (which) (psys-get-mx-fn (+ (* which *num-dof*) (getnth msg 3))
					  (get-part-vec-len (getnth msg 3))
					  state)))

	 ((eq? (getnth msg 2) 'force)
	  (lambda (which) (psys-get-mx-fn (+ (* which *num-f-consts*) (getnth msg 3))
					  (get-force-vec-len (getnth msg 3))
					  forces)))

	 ((eq? (getnth msg 2) 'def-mass) def-mass )
	 ((eq? (getnth msg 2) 'def-id  ) def-id )
	 ((eq? (getnth msg 2) 'def-pos ) def-pos )
	 ((eq? (getnth msg 2) 'def-vel ) def-vel )
	 ((eq? (getnth msg 2) 'def-acc ) def-acc )
	 ((eq? (getnth msg 2) 'def-time-step) def-time-step )
	 ((eq? (getnth msg 2) 'def-k   ) def-k )
	 ((eq? (getnth msg 2) 'def-len-fact) def-len-fact )
	 ((eq? (getnth msg 2) 'def-charge) def-charge )
	 ((eq? (getnth msg 2) 'global-grav) global-grav)
	 ((eq? (getnth msg 2) 'global-drag) global-drag)

	 ((eq? (getnth msg 2) 'num-parts) num-parts)
	 ((eq? (getnth msg 2) 'num-forces) num-forces)

	 ((eq? (getnth msg 2) 'state) state)
	 ((eq? (getnth msg 2) 'forces) forces)

	 (else (error (list "psys: bad message:" msg)))
	 ))
	 

       ((eq? (getnth msg 1) 'set)
	(cond 
	 ((eq? (getnth msg 2) 'part)
	  (if (eq? (getnth msg 3) 'bulk)
	      (lambda (which vec) (psys-rep-mx-fn (* which *num-dof*)
						  vec 
						  *num-dof* 
						  state))
	      (lambda (which vec) (psys-set-mx-fn (+ (* which *num-dof*) (getnth msg 3))
						  vec 
						  (get-part-vec-len (getnth msg 3))
						  state))
	      ))
	 ((eq? (getnth msg 2) 'force)
	  (if (eq? (getnth msg 3) 'bulk)
	      (lambda (which vec) (psys-rep-mx-fn (* which *num-f-consts*)
						  vec
						  *num-f-consts* 
						  forces))
	      (lambda (which vec) (psys-set-mx-fn (+ (* which *num-f-consts*) (getnth msg 3))
						  vec
						  (get-force-vec-len (getnth msg 3))
						  forces))
	      ))
	 ((eq? (getnth msg 2) 'def-mass) set-def-mass )
	 ((eq? (getnth msg 2) 'def-id  ) set-def-id  )
	 ((eq? (getnth msg 2) 'def-pos ) set-def-pos )
	 ((eq? (getnth msg 2) 'def-vel ) set-def-vel )
	 ((eq? (getnth msg 2) 'def-acc ) set-def-acc )
	 ((eq? (getnth msg 2) 'def-time-step) set-def-time-step)
	 ((eq? (getnth msg 2) 'def-k   ) set-def-k)
	 ((eq? (getnth msg 2) 'def-len-fact) set-def-len-fact)
	 ((eq? (getnth msg 2) 'def-charge) set-def-charge)
	 ((eq? (getnth msg 2) 'global-grav) set-global-grav)
	 ((eq? (getnth msg 2) 'global-drag) set-global-drag)
	 (else (error (list "psys: bad message:" msg)))
	 ))

       ((eq? (getnth msg 1) 'make)
	(cond 
	 ((eq? (getnth msg 2) 'part) make-part)
	 ((eq? (getnth msg 2) 'force) make-force)
	 (else (print (list "error: bad message: " msg)))
	 ))
       ((eq? (getnth msg 1) 'tick) do-ts)
       ((eq? (getnth msg 1) 'save) ps-saver)
       ((eq? (getnth msg 1) 'load) ps-loader)
       ((eq? (getnth msg 1) 'draw) 
	(cond 
	 ((eq? (getnth msg 2) 'parts) (draw-all-parts state num-parts))
	 ((eq? (getnth msg 2) 'forces) (draw-all-forces state num-parts forces num-forces))
	 (else (print (list "error: bad message: " msg)))
	 ))
       (else (print (list "error: bad message: " msg)))
       
    ))
))


(print "parts loaded")


