

::::::::::::::::::::::::::::::::::::::::::::::: COLORIZERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; The "GL" colorizers use OpenGL's color model 
;; to make effects.


(define (gm-turn-on-color which)
  (lambda (msg)
    (gm-puts (string-append "turnOn C "
			    (n-s which)))
    ))




;; Sets all the color components

(define (gm-color-GL-all which mode amb dif spec shin)
  (lambda (msg)
    (gm-puts (string-append "make C GLMaterial "
			    (n-s which) (n-s mode)
			    (v3-s amb) (v4-s dif) (v3-s spec)
			    (n-s shin)
			    ))
    ))



;; A unshiny surface

(define (gm-color-GL-matte which dif)
  (lambda (msg)
    (gm-puts (string-append "make C GLMatte "
			    (n-s which) (v4-s dif)
			    ))
    ))



;; Variable shininess, 2-component color

(define (gm-color-GL-glossy which dif spec shininess)
  (lambda (msg)
    (gm-puts (string-append "make C GLGlossy "
			    (n-s which) (v4-s dif) 
			    (v3-s spec) (n-s shininess)
			    ))
    ))



;; Variable shininess with white specular highlights 

(define (gm-color-GL-plastic which dif shininess)
  (lambda (msg)
    (gm-puts (string-append "make C GLPlastic "
			    (n-s which) (v4-s dif)
			    (n-s shininess)
			    ))
    ))



;; Matte, but with two colors: front and back

(define (gm-color-GL-back which front back)
  (lambda (msg)
    (gm-puts (string-append "make C GLBack "
			    (n-s which) (v4-s front) (v4-s back)
			    ))
    ))



;; Special effect! Wire-frame

(define (gm-color-GL-wire which rgba)
  (lambda (msg)
    (gm-puts (string-append "make C GLWire "
			    (n-s which) (v4-s rgba)
			    ))
    ))







;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Colorizers that don't use lights


(define (gm-color-c4f which rgba)
  (lambda (msg)
    (gm-puts (string-append "make C c4f "
			    (n-s which) 
			    (v4-s rgba)
			    ))
    ))


(define (gm-color-c4finterp which c1 c2)
  (lambda (msg)
    (gm-puts (string-append "make C c4finterp "
			    (n-s which) 
			    (v4-s c1)
			    (v4-s c2)
			    ))
    ))










;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Texture map coordinate generators


(define (gm-texture-spherical which filename texID texFormat)
  (lambda (msg)
    (gm-puts (string-append "make C sphericalT "
			    (n-s which) filename " "
			    (n-s texID)
			    (n-s texFormat)
			    ))
    ))

(define (gm-texture-spherical which filename texID texFormat mode)
  (lambda (msg)
    (gm-puts (string-append "make C planarT "
			    (n-s which) filename " "
			    (n-s texID)
			    (n-s texFormat)
			    (n-s mode)
			    ))
    ))










::::::::::::::::::::::::::::::::::::::::::::::: COLORIZERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (gm-turn-on-bump which)
  (lambda (msg)
    (gm-puts (string-append "turnOn B " (n-s which)))
    ))














::::::::::::::::::::::::::::::::::::::::::::::: GPRIMS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (gm-gprim-sphere which)
  (lambda (msg)
    (gm-puts (string-append "make G sphere " (n-s which)))
    ))

(define (gm-gprim-cylinder which)
  (lambda (msg)
    (gm-puts (string-append "make G cylinder " (n-s which)))
    ))

(define (gm-gprim-square which)
  (lambda (msg)
    (gm-puts (string-append "make G square " (n-s which)))
    ))

(define (gm-gprim-triangle which)
  (lambda (msg)
    (gm-puts (string-append "make G triangle " (n-s which)))
    ))

(define (gm-gprim-slice which angle)
  (lambda (msg)
    (gm-puts (string-append "make G slice " (n-s which) (n-s angle)))
    ))











::::::::::::::::::::::::::::::::::::::::::::::: SAMPLERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (gm-make-stupid which x-steps y-steps x-loop y-loop)
  (lambda (msg)
    (gm-puts (string-append "make S stupid " 
			    (n-s which)
			    (n-s x-steps)
			    (n-s y-steps)
			    (n-s x-loop)
			    (n-s y-loop)
			    ))
    ))


(define (gm-make-pgl which filename)
  (lambda (msg)
    (gm-puts (string-append "make S pgl " 
			    (n-s which)
			    filename
			    ))
    ))



