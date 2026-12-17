

;; This file uses the routines in "ps.scm" to define
;; routines that allow 3d objects to be displayed 
;; by PostScript devices or interpreters.

;; The routines in "mt_vectors.scm" are also used.
;; The routines in "mt_matrix.scm" are also used.

;; Three coordinate spaces are used: world, eye, and image.
;; Others may be implemented by you!
;; World space is the 3D space you draw in.
;; Eye space is 3D, but with three differences:
;;    1) the eye point has been transformed to the origin,
;;    2) the eye direction has been turned to point down -Z.
;;    3) perspective mapping is done
;;  The global variable *ps-wor2eye* is a mx that xforms world-space
;;  coords to eye-space.
;; Image space is 2D. Its coordinates are those of the standard
;;    PostScript page-- 



;; This is the world-space to eye-space
;; transformation matrix:

(define *ps-eye-mx*







(define (ps-moveto-3d x y z)
  (ps-puts (string-append 






;; Transformation mx makers

(define (make-xlation-mx x y z)
  (list (list 1 0 0 x) (list 0 1 0 y) (list 0 0 1 z) (list 0 0 0 1))
  )

(define (make-scale-mx x y z)
  (list (list x 0 0 0) (list 0 y 0 0) (list 0 0 z 0) (list 0 0 0 1))
  )

(define (make-z-rot-mx theta)
  (list (list x 0 0 0) (list 0 y 0 0) (list 0 0 z 0) (list 0 0 0 1))
  )

(define (make-shear-xy-mx x y)
  (list (list 1 0 x 0) (list 0 1 y 0) (list 0 0 1 0) (list 0 0 0 1))
  )

