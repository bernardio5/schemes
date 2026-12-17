
;; Lissajous Knots are knots that admit a parameterization of the form:
;;  x(t) = cos(n-sub-x t + phi-sub-x)
;;  y(t) = cos(n-sub-y t + phi-sub-y)
;;  z(t) = cos(n-sub-z t + phi-sub-z)





;; ----------------------------------------
;; helper functions


(define (lj-sin fac t)
  (sin (* fac t)))

(define (lj-cos fac t)
  (cos (* fac t)))


; (cos (* fac (radians t))))

;;-------------------------------------------
;; 3D lisajous -- needs additional parameters
;; (the Ferdi version)

;(define (lisajous r theta phi)
;  (let ((t 0))
;    (separator
;     (while (< t 360)
;            (let ((x (* r (lj-sin theta t) (lj-cos phi t)))
;                  (y (* r (lj-sin theta t) (lj-sin phi t)))
;                  (z (* r (lj-cos theta t))))
;              (translate x y z)
;              (color (hsv->rgb (vec3 (/ t 360) 1 1)))
;              (sphere 'radius r))
;            (set! t (+ 5 t))))))
;


;; The neal version returns a single point.
(define (mt-lisajous r theta phi t)
  (let ((x (* r (lj-sin theta (* 6.2831853 t)) (lj-cos phi (* 6.2831853 t))))
	(y (* r (lj-sin theta (* 6.2831853 t)) (lj-sin phi (* 6.2831853 t))))
	(z (* r (lj-cos theta (* 6.2831853 t))))
	)
    (list x y z)))



;; Following more closely the given form:
(define (mt-lisajous2 r theta1 theta2 theta3  phi1 phi2 phi3 t)
  (let ((x (* r (lj-cos theta1 (+ (* 6.2831853 t) phi1))))
	(y (* r (lj-cos theta2 (+ (* 6.2831853 t) phi2))))
	(z (* r (lj-cos theta3 (+ (* 6.2831853 t) phi3))))
	)
    (list x y z)))



;; But you don't want just a single point! you want a point list!

(define (mt-lisa-list t mt dt r theta phi so-far)
  (if (<= t mt)
      (mt-lisa-list (+ t dt) mt dt r theta phi 
		    (cons (mt-lisajous r theta phi t) so-far))
      so-far
      ))


(define (mt-lisa2-list t mt dt r th1 th2 th3 ph1 ph2 ph3 so-far)
  (if (<= t mt)
      (mt-lisa2-list (+ t dt) mt dt r th1 th2 th3 ph1 ph2 ph3 
		    (cons (mt-lisajous2 r th1 th2 th3 ph1 ph2 ph3 t) so-far))
      so-far
      ))



;; Found this on the knet somewhere.
;; x := sin(t)*cos(t) + sin(2*t)*cos(2*t) + sin(3*t)*cos(3*t) 
;;             + sin(4*t)*cos(4*t);
;; y := sin(t)*cos(2*t) + sin(3*t)*cos(4*t) + sin(5*t)*cos(6*t) 
;;             + sin(7*t)*cos(8*t);



