




;; comments.
(define (ri-comment str)
  (lambda (msg) (ri-puts (string-append "! " str))))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; conics





;; Spheres
(define (ri-sphere-comp p rad zmin zmax thetamx)
  (lambda (msg)
    (ri-puts (string-append "Translate " (v-s p)))
    (ri-puts (string-append "Sphere " (n-s rad) 
			    (n-s zmin) (n-s zmax) (n-s thetamx)))
    (ri-puts (string-append "Translate " (v-s (negate p))))
    ))


;; Only a weenie would try to get out of using a scale node.
(define (ri-sphere)
  (lambda (msg) (ri-puts "Sphere 1 -1 1 360"))
  )


;; if you wanna make shreds
(define (ri-sphere-wedge theta)
  (lambda (msg) (ri-puts (string-append "Sphere 1 -1 1 " (n-s theta))))
  )





;; Cones
(define (ri-cone-comp p rad ht thetamx)
  (lambda (msg)
    (ri-puts (string-append "Translate " (v-s p)))
    (ri-puts (string-append "Cone " (n-s ht) (n-s rad) (n-s thetamx)))
    (ri-puts (string-append "Translate " (v-s (negate p))))
    ))


(define (ri-cone)
  (lambda (msg) (ri-puts "Cone 1 1 360"))
  )


(define (ri-cone-wedge theta)
  (lambda (msg) (ri-puts (string-append "Cone 1 1 " (n-s theta))))
  )





;; Disks
(define (ri-disk-comp rad thetamx)
  (lambda (msg)
    (ri-puts (string-append "Disk 0 " (n-s rad) (n-s thetamx)))
    ))


(define (ri-disk)
  (lambda (msg) (ri-puts "Disk 0 1 360"))
  )


(define (ri-disk-wedge theta)
  (lambda (msg) (ri-puts (string-append "Disk 0 1 " (n-s theta))))
  )




;; Cylinders
(define (ri-cylinder-comp rad ht thetamx)
  (lambda (msg)
    (ri-puts (string-append "Cylinder " (n-s rad) 
			    " 0 " (n-s ht) (n-s thetamx)))
    ))


(define (ri-cylinder)
  (lambda (msg) (ri-puts "Cylinder 1 0 1 360"))
  )


(define (ri-cylinder-wedge theta)
  (lambda (msg) (ri-puts (string-append "Cylinder  " (n-s theta))))
  )




;; Hyperboloids






;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Default Shaders


(define (ri-color c)
  (lambda (msg)
    (ri-puts "Color " (v3-s c))
    ))
    



(define (ri-shader str)
  (lambda (msg) 
    (ri-puts (string-append "Shader " str))
    ))


























;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; Default lights



;; Distant Light
(define (ri-directional-light-comp which inten color from to )
  (lambda (msg)
    (ri-puts (string-append "LightSource \"distantlight\" " (n-s which)
			    " \"intensity\" " (n-s inten)
			    " \"from\" [ " (v3-s from) 
			    " ] \"to\" [ " (v3-s to)
			    " ] \"color\" [ " (v3-s color) " ]" 
			    ))
    ))


;; amb Light
(define (ri-ambient-light-comp which inten color)
  (lambda (msg)
    (ri-puts (string-append "LightSource \"ambientlight\" " (n-s which)
			    " \"intensity\" " (n-s inten)
			    " ] \"color\" [ " (v3-s color) " ]" 
			    ))
    ))


;; point Light
(define (ri-point-light-comp which inten color pos )
  (lambda (msg)
    (ri-puts (string-append "LightSource \"pointlight\" " (n-s which)
			    " \"intensity\" " (n-s inten)
			    " \"from\" [ " (v3-s pos) 
			    " ] \"color\" [ " (v3-s color) " ]" 
			    ))
    ))


;; spot Light
(define (ri-spot-light-comp which inten color from to coneangle)
  (lambda (msg)
    (ri-puts (string-append "LightSource \"pointlight\" " (n-s which)
			    " \"intensity\" " (n-s inten)
			    " \"from\" [ " (v3-s from) 
			    " ] \"to\" [ " (v3-s to)
			    " ] \"coneangle\" " (n-s coneangle)
			    " \"color\" [ " (v3-s color) " ]" 
			    ))
    ))






;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; transforms




;; MatrixTransform
;; I don't know how you're going to generate one, but here you go.
;; takes 4 vec4's that are the rows of the matrix.
(define (ri-matrix-transform-comp top-row r2 r3 bottom-row)
  (lambda (msg)
    (ri-puts "MatrixTransform {")
    (ri-puts (string-append "     matrix " (v4-s top-row)) )
    (ri-puts "            " (v4-s r2) )
    (ri-puts "            " (v4-s r3) )
    (ri-puts "            " (v4-s bottom-row) )
    (ri-puts "}")
    ))





;; Rotation
(define (ri-rotation ax deg)
  (lambda (msg)
    (ri-puts (string-append "Rotate " (n-s deg) (v3-s ax)))
    ))





;; Translation
(define (ri-translate ax deg)
  (lambda (msg)
    (ri-puts (string-append "Translate " (v3-s ax)))
    ))





;; Scale 
;; "ri-scale" takes a vector. "ri-Uscale" takes a scalar.

(define (ri-scale how)
  (lambda (msg)
    (ri-puts (string-append "Scale " (v3-s how)))
    ))
 
(define (ri-uscale how)
  (lambda (msg)
    (ri-puts (string-append "Scale " (n-s how) " " (n-s how) " " (n-s how)))
    ))







;; Separator generators-- there are a lot of them!

;; this helper routine is also used by the 
;; TransformSeparators.
(define (ri-sep-helper-guy kid-list)
  (if (eq? kid-list '())
    't
    (begin
      ((car kid-list) 'recite)
      (ri-sep-helper-guy (cdr kid-list))
      )))

(define (ri-separator-comp cf . children)
  (lambda (msg)
    (ri-indent++)
    (ri-sep-helper-guy children)
    (ri-indent--)
    ))

(define (ri-sep . children)
   (lambda (msg)
    (ri-puts "TransformBegin")
    (ri-indent++)
    (ri-sep-helper-guy children)
    (ri-indent--)
    (ri-puts "TransformEnd")
    ))
 

 





