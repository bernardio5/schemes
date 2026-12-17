

;;; ------------------------------------------------------------------------
;;; library vects.scm

(define-integrable generate-vector make-initialized-vector)

(define ((vector-elementwise f) . vectors)
  (generate-vector
    (vector-length (car vectors))
    (lambda (i)
      (apply f (map (lambda (v) (vector-ref  v i))
                    vectors)))))

(define (add-vectors . vs)
  (let ((n (length vs)))
    (cond ((= n 2)
	   (let ((v1 (car vs))
		 (v2 (cadr vs)))
	     (generate-vector (vector-length v1)
			      (lambda (i)
				(+ (vector-ref v1 i)
				   (vector-ref v2 i))))))
	  (else
	   (generate-vector (vector-length (car vs))
			    (lambda (i)
			      (apply +
				     (map (lambda (v) (vector-ref v i))
					  vs))))))))

(define (sub-vectors . vs)
  (let ((n (length vs)))
    (cond ((= n 2)
	   (let ((v1 (car vs))
		 (v2 (cadr vs)))
	     (generate-vector (vector-length v1)
			      (lambda (i)
				(- (vector-ref v1 i)
				   (vector-ref v2 i))))))
	  (else
	   (generate-vector (vector-length (car vs))
			    (lambda (i)
			      (apply -
				     (map (lambda (v) (vector-ref v i))
					  vs))))))))

(define dot-product
  (lambda (v1 v2)
    (let ((n (vector-length v1)))
      (if (not (= n (vector-length v2)))
	  (error "Unequal dimensions -- INNER-PRODUCT" v1 v2))
      (if (= n 0)
	  0
	  (let loop ((i 1)
		     (ans (* (vector-ref v1 0)
			     (vector-ref v2 0))))
	    (if (= i n)
		ans
		(loop (+ i 1)
		      (+ (* (vector-ref v1 i)
			    (vector-ref v2 i))
			 ans))))))))

(define (euclidean-norm v)
  (sqrt (dot-product v v)))

(define (scale-vector s)
  (lambda (v)
    (generate-vector (vector-length v)
		     (lambda (i)
		       (* s (vector-ref v i))))))

(define (scalar*vector s v)
  (generate-vector (vector-length v)
		   (lambda (i)
		     (* s (vector-ref v i)))))

(define (vector-with-substituted-coord V i x)
  (generate-vector (vector-length v)
		   (lambda (j)
		     (if (= j i)
			 x
			 (vector-ref v j)))))

(define (rel/abs-test x x-ref e-rel e-abs)
  (let ((dx-norm (euclidean-norm (sub-vectors x x-ref)))
	(x-ref-norm (euclidean-norm x-ref)))
    (< dx-norm 
       (+ (* e-rel x-ref-norm) e-abs))))

(define (maxnorm v)
      (apply max
	     (map abs
		  (vector->list v))))

(define vector-error
  (vector-elementwise
   (lambda (yh yf)
     (if (and (zero? yh) (zero? yf))
	 0.
	 (/ (- yh yf)
	    (+ (abs yh) (abs yf) 2.0)
	    .5)))))

; -------------------------------------------------------------------------;
;                     Numerical Integrators                                ;
;--------------------------------------------------------------------------;

; ******** fixed stepsize integrator *********
(define integrate-wallp? false)
(define qc-wallp? false)
(define qc-damping .9)
(define qc-zero-protect 1.0e-10)

(define print-state-p? #f)
(define include-interm-states-p? #t)

(define (integrate-fixed-h system-derivative init-state h)
  (let ((stepper 
	 (lambda (s) (rkstep system-derivative (system-derivative s) s h))))
    (define (next state)
      (if print-state-p? (write-line `(step ,h ,state)))
      (let ((new-state (stepper state)))
	(cons-stream new-state (next new-state))))
    (cons-stream init-state (next init-state))))

; ******** variable step size integrator ********
(define (integrate-system system-derivative initial-state init-h max-h tol)
  (let ((qcstepper (system-integrator system-derivative tol))
	(max-h (first-with-sign-of-second max-h init-h)))
    (define (next state h)
      (if integrate-wallp? (write-line `(step ,h ,state)))
      (qcstepper state
	         h
	         (lambda (next-state next-h step-reduced?)
		   (cons-stream next-state
			        (next next-state
				      (if (< (abs next-h) (abs max-h))
					  next-h
  					  max-h))))))
    (cons-stream initial-state (next initial-state init-h))))

(define (quality-control stepper order)
  (let ((2^order (expt 2 order)) (error-scale (/ -1 (+ order 1))))
    (let ((halfweight (scale-vector (/ 2^order (- 2^order 1))))
	  (fullweight (scale-vector (/ 1 (- 2^order 1))))
	  (h-adjust
	    (lambda (h err)
	      (* qc-damping h (expt (max err qc-zero-protect) error-scale)))))
      (lambda (der tolerance)
	(lambda (state h-init continue)
	  (let ((dydx (der state)))
	    (let loop ((h h-init) (h-reduced? false))
	      (let* ((h/2 (/ h 2))
		     (fullstep (stepper der dydx state h))
		     (halfstep (stepper der dydx state h/2))
		     (2halfsteps (stepper der (der halfstep) halfstep h/2))
		     (verr (vector-error 2halfsteps fullstep))
		     (err (/ (maxnorm verr) tolerance)))
		(if qc-wallp?
		    (write-line `(qc h: ,h err: ,err state: ,state)))
		(if (> err 2.0)	   ; 2.0 to make dead zone around 1.0 
		    (loop (h-adjust h err) true)
		    (continue (sub-vectors (halfweight 2halfsteps)
					   (fullweight fullstep))
			      (h-adjust h err)
			      h-reduced?))))))))))

(define 2* (scale-vector 2))
(define 1/2* (scale-vector (/ 1 2)))
(define 1/6* (scale-vector (/ 1 6)))

(define (rkstep der dydx state h)
  (let* ((h* (scale-vector h))
         (k0 (h* dydx))
         (k1 (h* (der (add-vectors state (1/2* k0)))))
         (k2 (h* (der (add-vectors state (1/2* k1)))))
         (k3 (h* (der (add-vectors state k2)))))
    (add-vectors state
                 (1/6* (add-vectors (add-vectors k0 (2* k1))
                                    (add-vectors (2* k2) k3))))))

(define system-integrator (quality-control rkstep 4))

(define (first-with-sign-of-second x y)
  (if (positive? y)
      (abs x)
      (- (abs x))))  

(define (integrate-until system-derivative init-state final-value init-h tol)
  (let ((qcstepper (system-integrator system-derivative tol)))
    (let loop ((h (first-with-sign-of-second init-h 
		    (- final-value (vector-ref init-state 0))))
	       (state init-state))
      (if integrate-wallp? (write-line `(step ,h ,state)))
      (let ((to-go (- final-value (vector-ref state 0))))
	(if (< (abs to-go) (abs h))	  
	    (qcstepper state
		       to-go
		       (lambda (next-state next-h h-reduced?)
		         (if h-reduced?
			     (loop next-h next-state)
			     next-state)))
	    (qcstepper state
		       h
		       (lambda (next-state next-h h-reduced?)
		         (loop next-h next-state))))))))

(define (evolve-system from-state h f)
  (integrate-until f from-state (+ h (time-t from-state)) 0.001 1e-7))

