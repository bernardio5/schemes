


(define (oi2-anchor url kids)
  (lambda (msg)
    (oi-puts "Anchor {")
    (oi-puts (string-append "  url /"" url "/""))
    (oi-puts "  children")
    (oi-indent++)
    (kids 'recite)
    (oi-indent--)
    (oi-puts "  }")
    ))


(define (oi2-appearance mat tex txXform)
  (lambda (msg)
    (oi-puts "Appearance { ")
    (oi-indent++)
    (oi-puts "  material ") 
    (if (not (eq? mat 'n)) (mat 'recite)) 
    (oi-puts "  texture ") 
    (if (not (eq? tex 'n)) (tex 'recite)) 
    (oi-puts "  textureTransform ") 
    (if (not (eq? txXform 'n)) (txXform 'recite)) 
    (oi-indent--)
    (oi-puts "}")
    ))


(define (oi2-audio-clip url)
  (lambda (msg)
    (oi-puts "AudioClip {")
    (oi-puts (string-append "   url /"" url "/" }"))
    ))


(define (oi2-box sz)
  (lambda (msg)
    (oi-puts (string-append "Box { size " (v3-s sz) " }"))))


(define (oi2-collision on kids)
  (lambda (msg)
    (oi-puts (string-append "Collision { collide "
			    (if (eq? on 't) "TRUE" "FALSE")))
    (oi-puts "children ")
    (oi-indent++)
    (kids 'recite)
    (oi-indent--)
    (oi-puts " }")
    ))


(define (oi2-pll-helper pll)
  (if (not (eq? pll '()))
      (begin
	(oi-puts (string-append (v3-s (car pll)) ", "))
	(oi2-pll-helper (cdr pll))
	)))

(define (oi2-color color-pll)
  (lambda (msg)
    (oi-puts "Color { color [")
    (oi-indent++)
    (oi2-pll-helper color-pll)
    (oi-indent--)
    (oi-puts "] }")
    ))


(define (oi2-cone sz)
  (lambda (msg)
    (oi-puts (string-append "Cone { bottomRadius " 
			    (n-s (car sz))
			    " height "
			    (n-s (cadr sz))
			    " }"))
    ))


(define (oi2-coordinate coord-pll)
  (lambda (msg)
    (oi-puts "Coordinate { point [")
    (oi-indent++)
    (oi2-pll-helper coord-pll)
    (oi-indent--)
    (oi-puts "] }")
    ))


(define (oi2-cylinder sz)
  (lambda (msg)
    (oi-puts (string-append "Cylinder { height "
			    (n-s (cadr sz))
			    " radius "
			    (n-s (car sz))
			    " }"))
    ))
 

(define (oi2-directional-light inten amb-inten color)
  (lambda (msg)
    (oi-puts (string-append "DirectionalLight { color " (v3-s color)))
    (oi-puts (string-append "  ambientIntensity " (n-s amb-inten)
			    "  intensity " (n-s inten) " } "))
    ))


(define (oi2-image-texture url rep-s rep-t)
  (lambda (msg)
    (oi-puts (string-append "ImageTexture { url " url))
    (oi-puts (string-append "  repeatS "
			    (if (eq? rep-s 't) "TRUE" "FALSE")
			    "  repeatT "
			    (if (eq? rep-t 't) "TRUE" "FALSE")
			    " } "))
    ))


(define (oi2-indexed-face-set color-pll coords-pll norms-pll tex-coords-pll)
  (lambda (msg)
    (oi-puts "IndexedFaceSet { ")
    (oi-indent++)
    (if (not (eq? color-pll '())) 
	(begin 
	  (oi-puts "color Color { color [")
	  (oi2-pll-helper color-pll)
	  (oi-puts "] }" )
	  ))
    (if (not (eq? coords-pll '())) 
	(begin 
	  (oi-puts "coord Coordinate { point [")
	  (oi2-pll-helper coords-pll)
	  (oi-puts "] }" )
	  ))
    (if (not (eq? norms-pll '())) 
	(begin 
	  (oi-puts "normal Normal { point [")
	  (oi2-pll-helper norms-pll)
	  (oi-puts "] }" )
	  ))
    (if (not (eq? tex-coords-pll '())) 
	(begin 
	  (oi-puts "texCoord Coordinate { point [")
	  (oi2-pll-helper tex-coords-pll)
	  (oi-puts "] }" )
	  ))
    (oi-puts "}")
    (oi-indent--)
    ))


(define (oi2-indexed-line-set color-pll coords-pll)
  (lambda (msg)
    (oi-puts "IndexedFaceSet { ")
    (oi-indent++)
    (if (not (eq? color-pll '())) 
	(begin 
	  (oi-puts "color Color { color [")
	  (oi2-pll-helper color-pll)
	  (oi-puts "] }" )
	  ))
    (if (not (eq? coords-pll '())) 
	(begin 
	  (oi-puts "coord Coordinate { point [")
	  (oi2-pll-helper coords-pll)
	  (oi-puts "] }" )
	  ))
    (oi-puts "}")
    (oi-indent--)
    ))


(define (oi2-inline url)
  (lambda (msg)
    (oi-puts "Inline { url \"" url "\" } ")
    ))


(define (oi2-material amb-inten diffc emic shin specc transp)
  (lambda (msg)
    (oi-puts (string-append "Material { ambientIntensity " (n-s amb-inten)
			    "    diffuseColor " (v3-s diffc)))
    (oi-puts (string-append "    emissiveColor " (v3-s emic)
			    "    shininess " (n-s shin)
			    "    specularColor " (v3-s specc)))
    (oi-puts (string-append "    specularColor " (v3-s emic)
			    "    transparency " (n-s transp)
			    "}"))
    ))


(define (oi2-movie url rep-s rep-t speed)
  (lambda (msg)
    (oi-puts (string-append "MovieTexture { url \"" url "\""))
    (oi-puts (string-append "   speed " (n-s speed)
			    " repeatS " 
			    (if (eq? rep-s 't) "TRUE" "FALSE")
			    " repeatT "
			    (if (eq? rep-t 't) "TRUE" "FALSE")
			    " } "))
    ))


(define (oi2-navigate which)
  (lambda (msg)
    (oi-puts (string-append "NavigationInfo { type "
			    (cond ( (eq? which 'w) "WALK")
				  ( (eq? which 'f) "FLY")
				  ( (eq? which 'e) "EXAMINE"))
			    " }"))))


(define (oi2-pixel-texture url rep-s rep-t)
  (lambda (msg)
    (oi-puts (string-append "PixelTexture { url \"" url "\""))
    (oi-puts (string-append "  repeatS "
			    (if (eq? rep-s 't) "TRUE" "FALSE")
			    "  repeatT "
			    (if (eq? rep-t 't) "TRUE" "FALSE")
			    " } "))
    ))


(define (oi2-rotate axis angle kids)
  (lambda (msg)
    (oi-puts (string-append "Transform { rotation " 
			    (v3-s axis) " " (n-s angle) 
			    " children "))
    (oi-indent++)
    (kids 'recite)
    (oi-indent--)
    (oi-puts "  }")
    ))
    
	
(define (oi2-translate axis kids)
  (lambda (msg)
    (oi-puts (string-append "Transform { translation " 
			    (v3-s axis) " children "))
    (oi-indent++)
    (kids 'recite)
    (oi-indent--)
    (oi-puts "  }")
    ))
    	    

(define (oi2-scale axis kids)
  (lambda (msg)
    (oi-puts (string-append "Transform { scale "
			    (v3-s axis) " children "))
    (oi-indent++)
    (kids 'recite)
    (oi-indent--)
    (oi-puts "  }")
    ))


(define (oi2-uscale how-much kids)
  (lambda (msg)
    (oi-puts (string-append "Transform { scale "
			    (n-s how-much) " "
			    (n-s how-much) " "
			    (n-s how-much) " children "))
    (oi-indent++)
    (kids 'recite)
    (oi-indent--)
    (oi-puts "  }")
    ))
    

(define (oi2-point-light amb-inten atten col inten)
  (lambda (msg)
    (oi-puts (string-append "PointLight { ambientIntensity "
			    (n-s amb-inten) 
			    " attenuation " (n-s atten)
			    " color " (v3-s col)
			    " intensity " (n-s inten) " }"))
    ))
			    

(define (oi2-viewpoint pos axis rot)
  (lambda (msg)
    (oi-puts (string-append "Viewpoint { orientation " 
			    (v3-s axis) " " (n-s rot) 
			    " position " (v3-s pos) " } "))
    ))


(define (oi2-list-helper kid-list)
  (if (eq? kid-list '())
      (begin
	((car kid-list) 'recite)
	(oi2-list-helper (cdr kid-list))
	)))
(define (oi2-list . kids)
  (lambda (msg)
    (oi2-list-helper kids)
    ))


