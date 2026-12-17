
;; This file, along with "fn_psys.scm", implements a particle-system
;; object in Scheme.


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;  forces and integration


; for now, takes care of pistons and springs in a most icky fashion.

(define (exert-first t ts state consts)
  (let ( (p1 (getnth (cdr consts) *p1*))
	 (p2 (getnth (cdr consts) *p2*))
	 (k (getnth (cdr consts) *k*))
	 (ln (getnth (cdr consts) *len*))
	 (amplitude (getnth (cdr consts) *amp*))
	 (period (getnth (cdr consts) *pd*))
	 (offset (getnth (cdr consts) *offst*))
	 )
    (define p1-pos (psys-get-mx-fn (+ *pos* (* p1 *num-dof*)) 3 state))
    (define p2-pos (psys-get-mx-fn (+ *pos* (* p2 *num-dof*)) 3 state))
    (define sep (- p2-pos p1-pos))
    (if (= (car consts) *type-spring*)
	(define rest ln)
	(begin
	  (print "piston")
	  (define extra (* (* ln amplitude) (sin (+ (* t period) offset))))
	  (define rest (+ ln extra))
	  )
	)
    (define sep-d (v-len sep))
    (define stretch (- (/ sep-d rest) 1))
    (if (> (abs stretch) 0.01)
	(begin
	  (define sep-axis (sc-mult sep (/ 1 sep-d)))
	  (define f-mag (* k stretch))
	  (psys-inc-mx-fn (+ *for* (* p1 *num-dof*)) 
			  (sc-mult sep-axis f-mag) 
			  3 
			  state)
	  (psys-inc-mx-fn (+ *for* (* p2 *num-dof*)) 
			  (sc-mult sep-axis (- 0 f-mag)) 
			  3 
			  state)
	  ))
    ))








; who the hell cares whether this thing works or not?

(define (exert-field t ts state numPs consts)
  (let ( (f-type (car consts))
	 (p1 (getnth (cdr consts) *p1*))
	 (k  (getnth (cdr consts) *charge*))
	 (p-indx 0)
	 (pos1 '())
	 (pos2 '())
	 (idist 0)
	 (v-to '())
	 (f-mag 0)
	 (f-vec '())
	 )
    (set! pos1 (psys-get-mx-fn (+ *pos* (* p1 *num-dof*))
			       3
			       state))
    (for i 0 numPs 1 
	 (if (not (= i p1))
	     (begin
	       (set! p-indx (* i *num-dof*))
	       (set! pos2 (psys-get-mx-fn (+ *pos* p-indx) 3 state))
	       (set! v-to (- pos2 pos1))
	       (set! idist (/ 1 (v-len v-to)))
	       (set! f-mag (* k idist idist))

	       (cond ( (= f-type *type-charge*)
		       (set! f-vec (v-norm v-to)) )
		     ( (= f-type *type-vortex*)
		       (set! f-vec (v-norm (cross v-to 
						  (psys-get-mx-fn (+ *vel* p-indx) 3 state)
						  ))))
		     (else (print "error: unknown force type"))
		     )

	       (psys-inc-mx-fn (+ *for* p-indx) (sc-mult f-vec f-mag) 3 state)
	       ))
	 )
    ))








; for now, only does rivets. So what?

(define (exert-reactor t ts state consts)
  (let ( (f-type (car consts))
	 (p1 (getnth (cdr consts) *p1*))
	 (zeroes (list 0 0 0))
	 (p-indx 0)
	 )
    (cond ( (= f-type *type-rivet*)
	    (begin
	      (set! p-indx (* p1 *num-dof*))
	      (psys-set-mx-fn (+ p-indx *vel*) zeroes 3 state)
	      (psys-set-mx-fn (+ p-indx *acc*) zeroes 3 state)
	      (psys-set-mx-fn (+ p-indx *for*) zeroes 3 state)
	      (psys-set-mx-fn (+ p-indx *pos*) (list x y z) 3 state)
	      )
	  ))
    ))










(define (init-force which states forces)
  (let ( (fndx (* which *num-f-consts*))
	 (l-tp  (vector-ref forces (+ (* which *num-f-consts*) *type*)))
	 (l-p1  (vector-ref forces (+ (* which *num-f-consts*) *p1*)))
	 (l-p2  (vector-ref forces (+ (* which *num-f-consts*) *p2*)))
	 (l-p3  (vector-ref forces (+ (* which *num-f-consts*) *p3*)))
	 (l-len (vector-ref forces (+ (* which *num-f-consts*) *len*)))
	 (pos1 '())
	 (pos2 '())
	 (ln 0)
	 )
    (cond 
     ( (eq? l-tp *type-spring*)
       (begin
	 (set! pos1 (psys-get-mx-fn (+ *pos* (* *num-dof* l-p1))
				    3
				    states))
	 (set! pos2 (psys-get-mx-fn (+ *pos* (* *num-dof* l-p2))
				    3
				    states))
	 (set! ln (v-len (- pos1 pos2)))
	 (set! ln (* l-len ln))
	 (vector-set! forces (+ fndx *len*) ln)
	 ))
     ( (eq? l-tp *type-rivet*)
       (begin
	 (set! pos1 (psys-get-mx-fn (+ *pos* (* *num-dof* l-p1))
				    3
				    states))
	 (vector-set! forces (+ fndx *k*) (getnth pos1 1))
	 (vector-set! forces (+ fndx *len*) (getnth pos1 2))
	 (vector-set! forces (+ fndx *amp*) (getnth pos1 3))
	 ))
     )
    ))










; exerts forces at time t for a time-step of ts using
; the state vector in state and the force descriptions in forces

(define (do-forces t ts state numPs forces numFs drag grav)
  (begin
    (define f-indx 0)
    (define m 0)
    (define consts '())
    ;; exert first forces
    (for thisF 0 (- numFs 1) 1
	 (begin
	   (set! f-indx (* *num-f-consts* thisF))
	   (if (= (vector-ref forces (+ f-indx *mode*)) *mode-first*)
	       (begin
		 (set! consts (psys-get-mx-fn f-indx *num-f-consts* forces))
		 (exert-first t ts state consts)
		 )
	       ; else do nothing 
	       )
	   ))   ; end for-thisF
    ;; exert grav
    (for thisp 0 (- numPs 1) 1
	 (begin
	   (set! f-indx (* thisp *num-dof*))
	   (set! m (vector-ref state (+ f-indx *mass*)))
	   (psys-inc-mx-fn (+ f-indx *for*) (sc-mult grav m) 3 state)
	   (set! v (psys-get-mx-fn (+ f-indx *vel*) 3 state))
	   (set! v (sc-mult v drag))
	   (psys-set-mx-fn (+ f-indx *vel*) v 3 state)
	   ))
    ;; exert fields
    (for thisF 0 (- numFs 1) 1
	 (begin
	   (set! f-indx (* *num-f-consts* thisF))
	   (if (= (vector-ref forces (+ f-indx *mode*)) *mode-field*)
	       (begin
		 (set! consts (psys-get-mx-fn f-indx *num-f-consts* forces))
		 (exert-field t ts state numPs consts)
		 )
	       ; else do nothing 
	       )
	   ))   ; end for-thisF
    ;; exert reactors
    (for thisF 0 (- numFs 1) 1
	 (begin
	   (set! f-indx (* *num-f-consts* thisF))
	   (if (= (vector-ref forces (+ f-indx *mode*)) *mode-reactor*)
	       (begin
		 (set! consts (psys-get-mx-fn f-indx *num-f-consts* forces))
		 (exert-reactor t ts state consts)
		 )
	       ; else do nothing 
	       )
	   ))   ; end for-thisF

    ))






(define (vector-copy from-start len to-start from to)
  (for i 0 (- len 1) 1
       (vector-set! to (+ to-start i) (vector-ref from (+ from-start i)))
       ))

; euler with a minimal amount of activity, but I can't detect any speed gain.
(define (move-part-2 num-parts n-dof state ts)
  (let (
	(index 0)
	(stop (- num-parts 1))
	(mf 0)
	(f 0)
	(v 0)
	(p 0)
	(index2 0)
	)

     (for thispart 0 stop 1
	  (begin
	    (set! index (* n-dof thispart))

	    ; copy old state info to old-state locations
	    (vector-copy (+ index *pos*) 9 (+ index *opos*) state state)

	    (set! mf (/ ts (vector-ref state (+ index *mass*))))   ; mass-factor = ts/mass
	    (for dim 0 2 1
		 (begin
		   (set! index2 (+ index dim))
		   (set! f (vector-ref state (+ index2 *for*)))   ; get force 
		   (set! v (vector-ref state (+ index2 *vel*)))   ; get velocity
		   (set! p (vector-ref state (+ index2 *pos*)))   ; get position
		   (vector-set! state (+ index2 *acc*) (* f mf))
		   (set! v (+ v (* ts f mf)))
		   (vector-set! state (+ index2 *vel*) v)
		   (vector-set! state (+ index2 *pos*) (+ p (* ts v)))
		   ))
	    ))
     ))
	   


; euler integrator; time step size is ts
(define (move-part-euler num-parts n-dof state ts) 
  (let (
	(index 0)
	(posit (vec3 0 0 0))
	(veloc (vec3 0 0 0))
	(accel (vec3 0 0 0))
	(force (vec3 0 0 0))
	(mass 0)
	)

    (for thispart 0 (- num-parts 1) 1
	 (begin
	   (set! index (* thispart n-dof))
	   (set! posit (psys-get-mx-fn (+ index *pos*) 3 state))
	   (set! veloc (psys-get-mx-fn (+ index *vel*) 3 state))
	   (set! accel (psys-get-mx-fn (+ index *acc*) 3 state))
	   (set! force (psys-get-mx-fn (+ index *for*) 3 state))
	   (set! mass  (vector-ref state (+ index *mass*)))

	   (psys-set-mx-fn (+ index *opos*) posit 3 state)     ; set-old-pos
	   (psys-set-mx-fn (+ index *ovel*) veloc 3 state)     ; set-old-vel
	   (psys-set-mx-fn (+ index *oacc*) accel 3 state)     ; set-old-acc
   
	   (set! accel (sc-mult force (/ ts mass)))
	   (set! veloc (+ veloc (sc-mult accel ts)))
	   (set! posit (+ posit (sc-mult veloc ts)))
	   
	   (psys-set-mx-fn (+ index *pos*) posit 3 state)     ; new-pos
	   (psys-set-mx-fn (+ index *vel*) veloc 3 state)     ; new-vel
	   (psys-set-mx-fn (+ index *acc*) accel 3 state)     ; new-acc
	   (psys-set-mx-fn (+ index *for*) (list 0 0 0) 3 state)
	   ))
))













(define (draw-all-forces state num-ps forces num-fs)
  (let ( (f-v '())
	 (f-type 0)
	 (lim (- num-fs 1))
	 )
    (for i 0 lim 1
       (begin
	 (set! f-v (psys-get-mx-fn (* i *num-f-consts*) 
				   *num-f-consts* 
				   forces))
	 (set! f-type (getnth f-v 1))
	 (cond 
	  ((= f-type *type-spring*) (spring-art f-v state))
	  ((= f-type *type-charge*) (charge-art f-v state))
	  ((= f-type *type-rivet*)  (rivet-art  f-v state))
	  ((= f-type *type-piston*) (piston-art f-v state))
	  ((= 1 1) (print "error- no match for a drawing function"))
	  )
	 ))
    ))













