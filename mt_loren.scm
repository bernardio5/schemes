
;; this thing generates point-lists that are trajectories,
;; paths that follow the Lorenz equations (E.N. Lorenz, ~1963)

;; Here are the equations:
;;  Xdot = -s(X-Y)
;;  Ydot = RX-Y-XZ
;;  Zdot = XY-bZ
;;     ,where s, R, and b are constants.


;; Tonight, I really don't care whether I get them right
;; or not. I only care about making pretty pictures.


;; A list of point-lists are generated.
;; Each list in the list represents a single trajectory.



;; This function does the cheesiest sort of Eulerism imaginable.
;; Given a point, return the next point.

(define (mt-lorentz-next s R b pt h) 
  (let* ( (x (car pt))
	  (y (cadr pt))
	  (z (caddr pt))
	  (xdot (- 0.0 (* s (- x y))))
	  (ydot (- (* R x) y (* x z)))
	  (zdot (- (* x y) (* b z)))
	  (x-prime (+ x (* xdot h)))
	  (y-prime (+ y (* ydot h)))
	  (z-prime (+ z (* zdot h)))
	  )
    (list x-prime y-prime z-prime)
    ))



(define (mt-lorentz-trail s R b pt0 num-steps h)
  (mt-lorentz-trail-helper-guy s R b num-steps h (list pt0)))
 
(define (mt-lorentz-trail-helper-guy s R b steps-to-go h so-far)
  (if (> steps-to-go 0)
      (mt-lorentz-trail-helper-guy s R b 
				   (- steps-to-go 1)
				   h
				   (cons 
				    (mt-lorentz-next s R b (car so-far) h)
				    so-far))
      so-far
      ))


