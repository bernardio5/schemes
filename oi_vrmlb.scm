




;; AsciiText that specifies only the string.
(define (oi-ascii str)
  (lambda (msg)
    (oi-puts (string-append "Text3 {  string \"" 
			    str 
			    "\"  }"
			    ))))
  



;; Only a weenie would try to get out of using a scale node.
(define (oi-cone)
  (lambda (msg) (oi-puts "Cone { }"))
  )

(define (oi-cube)
  (lambda (msg)
    (oi-puts "Cube { }")
  ))

(define (oi-cylinder)
  (lambda (msg)
    (oi-puts "Cylinder { }")
    ))

(define (oi-sphere)
  (lambda (msg)  (oi-puts "Sphere { radius 1.0 }")))




;; DirectionalLight
(define (oi-dlight inten col)
  (lambda (msg)
    (oi-puts "DirectionalLight {")
    (oi-indent++)
    (oi-puts (string-append "intensity " (n-s inten)))
    (oi-puts (string-append "color " (v3-s col)))
    (oi-indent--)
    (oi-puts "}")
    )))


;; SpotLight
(define (oi-spot inten col)
  (lambda (msg) 
    (oi-puts "SpotLight {")
    (oi-indent++)
    (oi-puts (string-append "intensity " (n-s inten)))
    (oi-puts (string-append "color " (v3-s col)))
    (oi-indent--)
    (oi-puts "}")
    ))


;; PointLight
(define (oi-point-light inten col)
  (lambda (msg)
    (oi-puts "PointLight {")
    (oi-puts (string-append "   intensity " (n-s inten)))
    (oi-puts (string-append "   color " (v3-s col)))
    (oi-puts "}")
    ))




 
;; MaterialBinding
;; only one field and not optional; no "comp"
(define (oi-material-binding flag)
  (lambda (msg)
    (oi-puts "MaterialBinding {")
    (cond 
     ( (eq? flag 'DEFAULT)             (oi-puts "     value DEFAULT") )
     ( (eq? flag 'OVERALL)             (oi-puts "     value OVERALL") )
     ( (eq? flag 'PER_PART)            (oi-puts "     value PER_PART") )
     ( (eq? flag 'PER_PART_INDEXED)    (oi-puts "     value PER_PART_INDEXED") )
     ( (eq? flag 'PER_FACE)            (oi-puts "     value PER_FACE") )
     ( (eq? flag 'PER_FACE_INDEXED)    (oi-puts "     value PER_FACE_INDEXED") )
     ( (eq? flag 'PER_VERTEX)          (oi-puts "     value PER_VERTEX") )
     ( (eq? flag 'PER_VERTEX_INDEXED) (oi-puts "     value PER_VERTEX_INDEXED"))
     )
    (oi-puts "}")
    ))


;; NormalBinding
;; only one field and not optional; no "comp"
(define (oi-normal-binding flag)
  (lambda (msg)
    (oi-puts "NormalBinding {")
    (cond 
     ( (eq? flag 'DEFAULT)             (oi-puts "     value DEFAULT") )
     ( (eq? flag 'OVERALL)             (oi-puts "     value OVERALL") )
     ( (eq? flag 'PER_PART)            (oi-puts "     value PER_PART") )
     ( (eq? flag 'PER_PART_INDEXED)    (oi-puts "     value PER_PART_INDEXED") )
     ( (eq? flag 'PER_FACE)            (oi-puts "     value PER_FACE") )
     ( (eq? flag 'PER_FACE_INDEXED)    (oi-puts "     value PER_FACE_INDEXED") )
     ( (eq? flag 'PER_VERTEX)          (oi-puts "     value PER_VERTEX") )
     ( (eq? flag 'PER_VERTEX_INDEXED) (oi-puts "     value PER_VERTEX_INDEXED"))
     )
    (oi-puts "}")
    ))






(define (oi-rotation ax deg)
  (lambda (msg)
    (oi-puts "Rotation {")
    (oi-puts (string-append "   rotation " (v3-s ax) " " (n-s deg)))
    (oi-puts "}")
    ))

(define (oi-scale how)
  (lambda (msg)
    (oi-puts "Scale {")
    (oi-puts (string-append "   scaleFactor " (v3-s how)))
    (oi-puts "}")
    ))
 
(define (oi-uscale how)
  (lambda (msg)
    (oi-puts "Scale {")
    (oi-puts (string-append "   scaleFactor " 
                            (n-s how) " " 
                            (n-s how) " " 
                            (n-s how)))
    (oi-puts "}")
    ))

(define (oi-translation v)
  (lambda (msg)
    (oi-puts "Translation {")
    (oi-puts (string-append "      translation " (v3-s v)))
    (oi-puts "}")
    ))

(define (oi-xlate v)
  (lambda (msg)
    (oi-puts "Translation {")
    (oi-puts (string-append "      translation " (v3-s v)))
    (oi-puts "}")
    ))










;; Separator generators-- there are a lot of them!

;; this helper routine is also used by the 
;; TransformSeparators.
(define (oi-sep-helper-guy kid-list)
  (if (eq? kid-list '())
    't
    (begin
      ((car kid-list) 'recite)
      (oi-sep-helper-guy (cdr kid-list))
      )))

(define (oi-separator-comp cf . children)
  (lambda (msg)
    (oi-puts "Separator {")
    (oi-indent++)
    (cond ( (eq? cf 'AUTO) (oi-puts "renderCulling AUTO") )
          ( (eq? cf 'OFF)  (oi-puts "renderCulling OFF") )
          ( (eq? cf 'ON)   (oi-puts "renderCulling ON") )
          )
    (oi-sep-helper-guy children)
    (oi-indent--)
    (oi-puts "}")
    ))

(define (oi-sep . children)
   (lambda (msg)
    (oi-puts "Separator {")
    (oi-indent++)
    (oi-sep-helper-guy children)
    (oi-indent--)
    (oi-puts "}")
    ))
 

 













;; ShapeHints
(define (oi-shape-hints-comp vo st ft ca)
  (lambda (msg)
    (oi-puts "ShapeHints {")
    (oi-indent++)
    (cond 
     ((eq? vo 'UNKNOWN_ORDERING)(oi-puts "vertexOrdering UNKNOWN_ORDERING"))
     ((eq? vo 'COUNTERCLOCKWISE)(oi-puts "vertexOrdering COUNTERCLOCKWISE"))
     ((eq? vo 'CLOCKWISE)       (oi-puts "vertexOrdering CLOCKWISE"))
     )
    (cond
     ((eq? st 'UNKNOWN_SHAPE_TYPE)(oi-puts "shapeType UNKNOWN_SHAPE_TYPE"))
     ((eq? st 'SOLID) (oi-puts "shapeType SOLID") )
     )
    (cond
     ((eq? ft 'UNKNOWN_FACE_TYPE) (oi-puts "faceType UNKNOWN_FACE_TYPE"))
     ((eq? ft 'CONVEX) (oi-puts "faceType CONVEX"))
     )
    (oi-puts (string-append "creaseAngle " (n-s ca)))
    (oi-indent--)
    (oi-puts "}")
    ))

(define (oi-shape-hints vo)
  (lambda (msg)
    (oi-puts "ShapeHints {")
    (oi-indent++)
    (cond 
     ((eq? vo 'UNKNOWN_ORDERING)(oi-puts "vertexOrdering UNKNOWN_ORDERING"))
     ((eq? vo 'COUNTERCLOCKWISE)(oi-puts "vertexOrdering COUNTERCLOCKWISE"))
     ((eq? vo 'CLOCKWISE)       (oi-puts "vertexOrdering CLOCKWISE"))
     )
    (oi-indent--)
    (oi-puts "}")
    ))
   

















;; Switch-- why? No input, no time, what's it going to do??




;; Texture2 has redundant means for image input. That's good.
;; However, it means that if you try to specify all of the information
;; that could be specified, the LEAST that could happen is overwriting.
;; So, here we have two routines-- one using a file name, and 
;; one using a texture object.
;; Texture2
(define (oi-texture2-file fn wraps)
  (lambda (msg)
    (begin
      (oi-puts "Texture2 {")
      (oi-indent++)
      (oi-puts (string-append "filename \"" fn "\""))
      (cond ( (eq? wraps 'REPEAT) (oi-puts "wrapS REPEAT wrapT REPEAT") )
	    ( (eq? wraps 'CLAMP) (oi-puts "wrapS CLAMP wrapT REPEAT") )
	    )
      (oi-puts "model DECAL")
      (oi-indent--)
      (oi-puts "}")
      )))


(define (oi-texture2-obj tex-obj wraps)
  (lambda (msg)
    (begin
      (oi-puts "Texture2 {")
      (oi-indent++)
      (oi-puts "image ")
      ((tex-obj 'recite))
      (cond ( (eq? wraps 'REPEAT) (oi-puts "wraps REPEAT") )
	    ( (eq? wraps 'CLAMP) (oi-puts "wraps CLAMP") )
	    )
      (oi-indent--)
      (oi-puts "}")
      )))







;; Texture2Transform
;; "xl", "scf" and "cen" are length-2 vectors (I mean lists).
;; "rot" is a scalar.

(define (oi-texture2-transform-comp xl rot scf cen)
  (lambda (msg)
    (begin
      (oi-puts "Texture2Transform {")
      (oi-indent++)
      (oi-puts (string-append "translation " (v2-s xl)))
      (oi-puts (string-append "rotation " (n-s rot)))
      (oi-puts (string-append "scaleFactor " (v2-s scf)))
      (oi-puts (string-append "center " (v2-s cen)))
      (oi-indent--)
      (oi-puts "}")
      )))







;; TextureCoordinate2
;; This routine expects a "mfvec2f" object as input. 
;; There's no comp version.
(define (oi-texture-coordinate2 t-obj)
  (lambda (msg)
      (oi-puts "TextureCoordinate2 {")
      (oi-indent++)
      (oi-puts "point ")
      ((t-obj 'recite))
      (oi-indent--)
      (oi-puts "}")
      ))












;; TransformSeparator
(define (oi-transform-separator . children)
  (lambda (msg)
    (oi-puts "TransformSeparator {")
    (oi-indent++)
    (oi-sep-helper-guy children)
    (oi-indent--)
    (oi-puts "}")
    ))
   

;; same thing, shorter name
(define (oi-xfsep . children)
  (lambda (msg)
    (oi-puts "TransformSeparator {")
    (oi-indent++)
    (oi-sep-helper-guy children)
    (oi-indent--)
    (oi-puts "}")
    ))
   
   












;; These next two routines are useful only in VRML files.

;; WWWAnchor
(define (oi-www-anchor-comp nm desc mp)
  (lambda (msg)
    (oi-puts "WWWAnchor {")
    (oi-indent++)
    (oi-puts (string-append "name " nm))
    (oi-puts (string-append "description " desc))
    (cond ( (eq? mp 'NONE) (oi-puts (string-append "map NONE")))
	  ( (eq? mp 'POINT) (oi-puts (string-append "map POINT")))
	  )
    (oi-indent--)
    (oi-puts "}")
    ))


  

;; WWWInline
(define (oi-www-inline-comp name bbxsz bbxcnt)
  (lambda (msg)
    (oi-puts "WWWInline {")
    (oi-indent++)
    (oi-puts (string-append "name " nm))
    (oi-puts (string-append "bboxSize " (v3-s bbxsz)))
    (oi-puts (string-append "bboxCenter " (v3-s bbxcnt)))
    (oi-indent--)
    (oi-puts "}")
    ))













;; defining instances
;; The way I'm doing this is, you stick a "DEF" in there
;; like it's a child node of the current separator. The OI or
;; VRML parser will read it differently-- it will be read as
;; a prefix of the next node. I'll give an example later.

(define (oi-def name)
  (lambda (msg)  (oi-puts (string-append "DEF " name))))

(define (oi-use name)
  (lambda (msg)  (oi-puts (string-append "USE " name))))



