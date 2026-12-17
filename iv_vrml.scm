

;; This set of routines provides the functionality the file
;; "oi_vrml.scm" provides-- access to most of the OI node types
;; present in VRML 1.0, a subset that includes most of the 
;; visible-object-producing nodes in OI.


;; duh! does nothing.

(define (iv-comment str) 
  (lambda (msg)
    (display str)
    (newline)
    (new-soSeparator)
    ))



(define (*iv-std-callback* user-data selection-path)
  (begin

    ;; (define tail (-> selection-path 'getTail))
    ;; (define tail-title (-> tail 'getName))
    ;; (define tail-string (-> tail-title 'getString)) 

    (define tail-string 
      (-> (-> (-> selection-path 'getTail) 'getName) 'getString))

    ;; BUUUG FIIIX: Ivy adds a leading underscore somewhere.
    (define tail-text 
      (string->number (substring tail-string 
				 1 
				 (string-length tail-string))))
    
    ;; (define tail-num (string->number tail-text))
    
    ;; error check for out-of-range (undefined) group references.
    
    (set! tail-num (max (- (length *iv-group-calls*) 1) tail-num))
    ((list-ref *iv-group-calls* tail-num))
    ))



;; AsciiText
(define (iv-ascii-text str)
  (lambda (msg)
    (let ((myText2 (new-soText3))
	  (myStrings (new-SoMFString))
	  (myString (new-SbString))
	  )
      
      (-> myString 'setValue str)
    (display "so-far3") (newline)
      (-> MyStrings 'setValue myString)
    (display "so-far3") (newline)
      (-> myText2 'setString myStrings)
    (display "so-far2") (newline)
      myText2
      )))
  


(define (iv-cone)
  (lambda (msg)
    (new-soCone)
    ))


(define (iv-cube)
  (lambda (msg)
    (new-soCube)
    ))


(define (iv-cylinder)
  (lambda (msg)
    (new-soCylinder)
    ))


(define (iv-rotation ax rads)
  (lambda (msg)
    (let ((rot (new-soRotation))
	  )
      (-> (-> rot 'rotation) 'setValue (car ax) (cadr ax) (caddr ax) rads)
      rot
      )))

(define (iv-translation vec)
  (lambda (msg)
    (let ((rot (new-soTransform))
	  )
      (-> (-> rot 'translation) 'setValue (car vec) (cadr vec) (caddr vec))
      rot
      )))


(define (iv-rotationXYZ ax rads)
  (lambda (msg)
    (let ((rot (new-soRotationxyz))
	  )
      (cond ( (eq? ax 'X) 
	      (-> (-> rot 'axis) 'setValue SoRotationXYZ::X) )
	    ( (eq? ax 'Y) 
	      (-> (-> rot 'axis) 'setValue SoRotationXYZ::Y) )
	    ( (eq? ax 'Z) 
	      (-> (-> rot 'axis) 'setValue SoRotationXYZ::Z) )
	    ( t 
	      (begin 
		(display "iv-rotationXYZ:: Error: axis must = x, y, or z")
		(newline)
		))
	    )
      (-> (-> rot 'angle) 'setValue rads)
      rot
      )))


(define (iv-scale vec)
  (lambda (msg)
    (let ((sc (new-soScale))
	  )
      (-> (-> sc 'scaleFactor) 'setValue (car vec) (cadr vec) (caddr vec))
      sc
      )))

(define (iv-uscale vec)
  (lambda (msg)
    (let ((sc (new-soScale))
	  )
      (-> (-> sc 'scaleFactor) 'setValue vec vec vec)
      sc
      )))


(define (iv-sphere)
  (lambda (msg)
    (new-soSphere)
    ))



(define (iv-sep-helper-guy root kid-list)
  (if (eq? kid-list '())
      root
      (begin
	(-> root 'addChild ((car kid-list) 'recite))
	(iv-sep-helper-guy root (cdr kid-list))
	)
      ))

(define (iv-separator . children)
  (lambda (msg)
    (let ( (myRoot (new-soSeparator))
	   )
      
      (-> myRoot 'ref)
      (iv-sep-helper-guy myRoot children)
      )))



