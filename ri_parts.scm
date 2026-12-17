

;; Same as "ri-puts", but without indentation 
;; or the leading "! ". Allows us to output the 
;; particle-making commands.

(define (rip-puts str)
  (begin
    (display str *ri-port*)
    (newline *ri-port*)))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; particle maker


(define (ri-makepart m pos)
  (lambda (msg)  
    (rip-puts (string-append "part " (v-t pos) " " (vf-t m)))
    ))



(define (ri-fullpart m pos vel acc)
  (lambda (msg)  
    (rip-puts (string-append "fullpart " 
			    (v-t pos) " " 
			    (vf-t m) " "
			    (v-t vel) " "
			    (v-t acc)
			    ))
  ))






;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; force-exerting widget


(define (ri-spring p1 p2 k len) 
  (lambda (msg)	 
    (rip-puts (string-append "spring "
			    (ni-t p1) " "
			    (ni-t p2) " "
			    (nf-t k) " "
			    (nf-t len)))
    ))
  
(define (ri-rivet p1) 
  (lambda (msg)	 
    (rip-puts (string-append "rivet " 
			    (ni-t p1)))
    ))
				    

(define (ri-piston p1 p2 k len rate amp med) 
  (lambda (msg)	 
    (rip-puts (string-append "piston "
			    (ni-t p1) " "
			    (ni-t p2) " "
			    (nf-t k) " "
			    (nf-t len) " "
			    (nf-t rate) " "
			    (nf-t amp) " "
			    (nf-t med) " "))
    ))

(define (ri-vortex p1 axis) 
  (lambda (msg)	 
    (rip-puts (string-append "vortex "
			    (ni-t p1) " "
			    (v-t axis)))
  ))


(define (ri-charge p1 strength) 
  (lambda (msg)	 
    (rip-puts (string-append "charge "
			    (ni-t p1)
			    (nf-t strength)))
    ))

(define (ri-drag fract) 
  (lambda (msg)	 
    (rip-puts (string-append "drag " (nf-t fract)))
    ))

(define (ri-gravity dir) 
  (lambda (msg)	
    (rip-puts (string-append "gravity " (v-t dir)))
    ))










;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; source forces widgets



(define (ri-svortex p1 axis) 
  (lambda (msg)	 
    (rip-puts (string-append "svortex "
			    (ni-t p1) " "
			    (v-t axis)))
  ))

(define (ri-smag p1 strength) 
  (lambda (msg)	 
    (rip-puts (string-append "smag "
			    (ni-t p1)
			    (nf-t strength)))
    ))

(define (ri-sdiffcr p1 p2 strength) 
  (lambda (msg)	 
    (rip-puts (string-append "sdiffcr "
			    (ni-t p1)
			    (ni-t p2)
			    (nf-t strength)))
    ))

(define (ri-scharge p1 strength) 
  (lambda (msg)	 
    (rip-puts (string-append "scharge "
			    (ni-t p1)
			    (nf-t strength)))
    ))

(define (ri-smanhat p1 strength) 
  (lambda (msg)	 
    (rip-puts (string-append "smanhat "
			    (ni-t p1)
			    (nf-t strength)))
    ))











;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; OGL source widgets


(define (ri-deform p1 radius u-steps v-steps) 
  (lambda (msg)	 
    (rip-puts (string-append "deform "
			    (ni-t p1)
			    (n-t radius) 
			    (n-t u-steps)
			    (n-t v-steps)))
    ))


(define (ri-blob p1 radius u-steps v-steps) 
  (lambda (msg)	 
    (rip-puts (string-append "blob "
			    (ni-t p1)
			    (n-t radius) 
			    (n-t u-steps)
			    (n-t v-steps)))
    ))









;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; RIB source widgets


(define (ri-light p1 type which inten) 
  (lambda (msg)	 
    (rip-puts (string-append "light "
			     (cond ((eq? type 'amb)  "0 ")
				   ((eq? type 'pt)   "1 ")
				   ((eq? type 'spot) "2 ")
				   ((eq? type 'dir)  "3 "))
			     (ni-t which) 
			     (n-t inten)))
    ))



(define (ri-inst p1 type which-obj) 
  (lambda (msg)	 
    (rip-puts (string-append "inst "
			     (cond ((eq? type 'move)       "1 ")
				   ((eq? type 'sph-move)   "2 ")
				   ((eq? type 'origin)     "3 ")
				   ((eq? type 'sph-origin) "4 "))
			     (ni-t which-obj)
			     ))
    ))



(define (ri-patch p1 radius u-steps v-steps) 
  (lambda (msg)	 
    (rip-puts (string-append "patch "
			    (ni-t p1)
			    (n-t radius) 
			    (n-t u-steps)
			    (n-t v-steps)))
    ))











;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; etc etc etc etc 

(define (openRib filename)
  (lambda (msg)	 
    (rip-puts (string-append "openRib " filename))
    ))


(define (closeRib)
  (lambda (msg)
    (rip-puts "closeRib")
    ))



(define (ri-nuke) 
  (lambda (msg)	 
    (rip-puts "nuke ")
    ))



(define (ri-end ) 
  (lambda (msg)	 
    (parts-puts (string-append "end "))
    ))







(define (ri-run start-time step-size num-frames ticks-per-frame 
		static-objects camera lights talent) 
  (lambda (msg)	 
    (rip-puts (string-append "run "
			     (n-t start-time) " "
			     (n-t step-size) " "
			     (n-t num-frames) " "
			     (n-t ticks-per-frame)))
    (static-objects 'recite)
    (ri-do-frame start-time 
		 (* step-size ticks-per-frame) 
		 num-frames
		 camera 
		 lights 
		 talent)
    ))






(define (ri-do-frame time dt to-do camera lights talent)
  (if (< to-do 0)
      (begin
	(set! *ri-time* time)
	(rip-puts "$ ")
	(camera 'recite)
	(rip-puts "$ ")
	(lights 'recite)
	(rip-puts "$ ")
	(talent 'recite)
	(ri-do-frame (+ time dt) dt (- to-do 1) camera lights talent)
	)))











