

;; Once again, make a ring of n things.
;; I hope I'm getting good at this.

(define (gm-ring axis n thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (for 0 n 1 
	   (lambda (i)
	     (thing 'recite)
	     (gm-puts (string-append "rotate " 
				     (v3-s axis) 
				     (n-s (/ 360 n))))
	     ))
      (gm-puts "mxPop ")
      )))





(define (gm-row n dp axis bend thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (for 0 n 1 
	   (lambda (i)
	     (thing 'recite)
	     (gm-puts (string-append "trans " 
				     (v3-s dp)))
	     (gm-puts (string-append "rotate " 
				     (v3-s axis) 
				     (n-s (/ 360 n))))
	     ))
      (gm-puts "mxPop ")
      )))






(define (gm-move p thing)
  (lambda (msg)
    (gm-puts (string-append "trans " (v3-s p)))
    (thing 'recite)
    (gm-puts (string-append "trans " (v3-s (v-sub '(0.0 0.0 0.0) p))))
    ))






(define (gm-rotary n th1 ax1 th2 ax2 rad thing)
  (lambda (msg)
    (gm-puts "pushMx ")
    (for 0 n 1 (lambda (i)
		 (gm-puts "pushMx ")
		 (gm-puts (string-append "trans " (v3-s rad)))
		 (thing 'recite)
		 (gm-puts "popMx ")
		 (gm-puts (string-append "rotate " 
					 (n-s th1) " "
					 (v3-s ax1)))
		 (gm-puts (string-append "rotate "
					 (n-s th2) " " 
					 (v3-s ax2)))
		 ))
    (gm-puts "popMx ")
    ))






(define (gm-init glin-fn xsz ysz lights tex)
  (lambda (msg)
    (gm-puts "/ standard scheme-generated init begin")
    (gm-puts (string-append "openFile " glin-fn))
    (gm-puts (string-append "winOpen " 
			    glin-fn " 100 "
			    (n-s xsz) " 100 "
			    (n-s ysz)))
    (if (eq? lights 'l) 
	(gm-puts "useLights ") 
	(gm-puts "dontLight ")
	)
    (if (eq? tex 't)
	(gm-puts "useTex ")
	(gm-puts "dontTex ")
	)
    (gm-puts "frustum -1.0 1.0 -1.0 1.0 1.0 20.0")
    (gm-puts "lookat 0.0 0.0 -2.0 0.0 0.0 0.0 0.0 1.0 0.0")
    (gm-puts "turnOn B 0 ")
    (gm-puts "/ standard scheme-generated init end")
    ))