

;; Set & re-set to make things move.
(define *gm-time* 0.0)

(define (inc-time howmuch)
  (lambda (msg) 
    (set! *gm-time* (+ *gm-time* howmuch))
    ))






(define (gm-spin axis rate thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (gm-puts (string-append "rotate " 
			      (v3-s axis) 
			      (n-s (* *gm-time* rate))))
      (thing 'recite)
      (gm-puts "mxPop ")
      )))






(define (gm-bob base-p dp rate thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (gm-puts (string-append "translate " 
	   (v3-s (v-add base-p (sc-mult dp (sin (* rate *gm-time*)))))))
      (thing 'recite)
      (gm-puts "mxPop ")
      )))







(define (gm-tap base-pos mag-pos rate thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (define n (trunc (* rate *gm-time*)))
      (define fract (- (* rate *gm-time*) n))
      (define v (sc-mult mag-pos (* 2.0 fract)))
      (define p (if (< fract 0.5) 
		    (v-add base-pos v) 
		    (v-add base-pos (v-add mag-pos (v-sub mag-pos v)))))
      (gm-puts (string-append "translate " (v3-s v)))
      (thing 'recite)
      (gm-puts "mxPop ")
      )))





(define (gm-pulse base-scale mag-scale rate thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (define v (sc-mult mag-scale (sin (* rate *gm_time*))))
      (gm-puts (string-append "translate " 
			      (v3-s (v-add base-scale v))))
      (thing 'recite)
      (gm-puts "mxPop ")
      )))






(define (gm-shoot base-pos dir rate thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (define n (trunc (* rate *gm-time*)))
      (define fract (- (* rate *gm-time*) n))
      (gm-puts (string-append "translate " (v3-s (v-add base-pos (sc-mult dir fract)))))
      (for 0 n 1 (lambda (i)
		   (thing 'recite)
		   (gm-puts (string-append "translate " (v3-s (v-add base-pos (sc-mult dir i)))))
		   ))
      (gm-puts "mxPop ")
      )))






(define (gm-schmoot base-pos dir rate bend axis thing)
  (lambda (msg) 
    (begin
      (gm-puts "mxPush ")
      (define n (trunc (* rate *gm-time*)))
      (define fract (- (* rate *gm-time*) n))
      (gm-puts (string-append "translate " (v3-s (v-add base-pos (sc-mult dir fract)))))
      (for 0 n 1 (lambda (i)
		   (thing 'recite)
		   (gm-puts (string-append "translate " (v3-s (v-add base-pos (sc-mult dir i)))))
		   (gm-puts (string-append "rotate " (v3-s axis) bend))
		   ))
      (gm-puts "mxPop ")
      )))






(define (gm-flex n dp axis bend-base bend-mag rate thing)
  (lambda (msg) 
    (begin
      ( (gm-row n dp axis 
		(+ bend-base (* bend-mag (sin (* *gm-time* rate))))
		thing)
	'recite
	))))


