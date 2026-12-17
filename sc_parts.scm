

; force Ox to output a floating-pt number at all times
(define (nf-t x) 
  (if (eq? (floor (abs x)) (abs x))
      (string-append (number->string x) ".0")
      (number->string x)))

(define (ni-t x)
  (number->string (floor x)))


(define (n-t x) (number->string x))
(define (getx v) (car v))
(define (gety v) (car (cdr v)))
(define (getz v) (car (cdr (cdr v))))
(define (v-t v) (string-append (nf-t (getx v)) " "
			       (nf-t (gety v)) " "
			       (nf-t (getz v))))





; local coords to global coords xform 
(define (l2g v)
  (let ((a (getx v))
	(b (gety v))
	(c (getz v))
	(m (ctm))
	)

    (list (+ (* a (getnth m 1)) (* b (getnth m 5))
	     (* c (getnth m 9)) (getnth m 13))
	  (+ (* a (getnth m 2)) (* b (getnth m 6))
	     (* c (getnth m 10)) (getnth m 14))
	  (+ (* a (getnth m 3)) (* b (getnth m 7))
	     (* c (getnth m 11)) (getnth m 15))
	  )))




; stuff about file i/o

(define *parts-file-name* "/usr/tmp/temp.parts") 
(define *parts-file* '()) 

(define (start-parts-file fn)
  (begin
    (if (not (eq? fn '()))
	(set! *parts-file-name* fn))
    (set! *parts-file* (fopen *parts-file-name* "w"))
    ))

(define (close-parts-file)
  (fclose *parts-file*))

(define (parts-puts str)
  (puts str *parts-file*))
  
(define (parts-run)
  (system (string-append
	   "~mcdonald/ox/parts/ick "
	   *parts-file-name*)))





(define (parts-makepart m pos)
  (parts-puts (string-append "part " (v-t pos) " " (vf-t m))))

(define (parts-fullpart m pos vel acc)
  (parts-puts (string-append "fullpart " 
			     (v-t pos) " " 
			     (vf-t m) " "
			     (v-t vel) " "
			     (v-t acc)
			     )))





(define (parts-spring p1 p2 k len) 
	 (parts-puts (string-append "spring "
				    (ni-t p1) " "
				    (ni-t p2) " "
				    (nf-t k) " "
				    (nf-t len))))

(define (parts-rivet p1) 
	 (parts-puts (string-append "rivet " 
				    (ni-t p1))))
				    

(define (parts-piston p1 p2 k len rate amp med) 
	 (parts-puts (string-append "piston "
				    (ni-t p1) " "
				    (ni-t p2) " "
				    (nf-t k) " "
				    (nf-t len) " "
				    (nf-t rate) " "
				    (nf-t amp) " "
				    (nf-t med) " ")))

(define (parts-vortex p1 axis) 
	 (parts-puts (string-append "vortex "
				    (ni-t p1) " "
				    (v-t axis))))

(define (parts-charge p1 strength) 
	 (parts-puts (string-append "charge "
				    (ni-t p1)
				    (nf-t strength))))

(define (parts-drag fract) 
	 (parts-puts (string-append "drag " (nf-t fract))))

(define (parts-gravity dir) 
	 (parts-puts (string-append "gravity " (v-t dir))))



;; ???

(define (parts-track p1 dof fname label ) 
	 (parts-puts (string-append "plain "
				    (ni-t p1) " "
				    (ni-t dof) " "
				    fname label)))




(define (parts-nuke) 
	 (parts-puts "nuke "))

(define (parts-run start stop step) 
	 (parts-puts (string-append "run "
				    (nf-t start) " "
				    (nf-t stop) " "
				    (nf-t step))))

(define (parts-end ) 
	 (parts-puts (string-append "end ")
