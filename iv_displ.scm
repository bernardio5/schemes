
;; These routines use a uniform technique for providing
;; "point and click" capabilities out of OpenInventor.
;; This is:
;;  1) Determine which objects you want to attach callbacks to.
;;  2) Make up a string that will be used to uniquely identify the object.
;;  3) Write the routine you want to get called. It must take no arguments.
;;  4) use the iv-set-call routine below in an iv-recite call.
;;  5) The window will come up; you're done.







;; This stuff has to be global. Sorry! It's a list of unique identifiers 
;; and callbacks. The ID strings are used to set the "name" fields of 
;; visible OI nodes, which are retrieved when OI reports a click.
;; The names then allow the *iv-std-callback* routine to look up
;; the correct routine and execute it.

(define *iv-group-calls* '())





;; This is the routine that associates callbacks with viz objects.
;; Arguments:
;;   name: a unique string identifier for the viz object
;;   callback: the routine that will be called when you click on the viz obj
;;   root: the object returned by the routine you use to create the
;;          viz object. This is a single object, so if you want to have
;;          multiple objects attached, use a separator.

;; This is a lambda function because it has to not run until it's called
;; inside a "iv-recite" or "separator".

(define (iv-set-call name callback root)
  (lambda (msg)
    (begin
      (set! *iv-group-calls* (cons (list name callback) *iv-group-calls*))
      
      (define bracket (new-SoSeparator))
      (-> bracket 'ref)
      (-> bracket 'addChild (root 'recite))
      (-> bracket 'setName (new-SbName (new-SbString name)))
      bracket))
  )







;; These two routines, given a "path" (look it up in the "Inventor Mentor")
;; pace through it to look for the labeled separators generated 
;; by the "iv-set-call" routine above. If they find one, they return
;; the node's label. If not, they return the token 'no-callback.

(define (iv-find-bracket path)
  (let* ( (len (-> path 'getLength))
	  )
    (if (> len 1) 
	(iv-find-bracket-helper path len 0 'no-callback)
	'no-callback
	)))


;; This routine finds the lowermost named node in the path and 
;; returns its name. The "lowermost" means that you can make a callback
;; for an object embedded in a scene with a different callback. Whee!

(define (iv-find-bracket-helper path len place laststr)
  (if (< place len)
      (begin
	(define nthNode (-> path 'getNode place))
	(define nodeStr (-> (-> nthNode 'getName) 'getString))
	(if (string=? nodeStr "")
	    (begin
	      (iv-find-bracket-helper path len (+ place 1) laststr)
	      )
	    (iv-find-bracket-helper path len (+ place 1) nodeStr)

	    ))
      (begin 
	laststr)
      ))
	    
    







;; this routine, given an identifier, tries to find the 
;; corresponding callback.

(define (iv-callback-lookup call-list name)
  (if (eq? call-list '())
      'no-call
      (if (string=? (car (car call-list)) name)
	  (cadr (car call-list))
	  (iv-callback-lookup (cdr call-list) name)
	  )))







;; This is the routine that gets called when OI reports a click.
;; It peels the name out of the "path" (look it up in the Inventor 
;; Mentor) and uses the name to look up the corresponding callback 
;; routine.

(define (*iv-std-callback* user-data selection-path)
  (begin
    (define name (iv-find-bracket selection-path))

    (if (not (eq? name 'no-callback))
	(begin
	  (define cb (iv-callback-lookup *iv-group-calls* name))
	  (cb)
	  )
	)
    
    ))

   






;; This function is the capsule in which all viz takes place.

;; iv-recite is the only function you can use to make viz objects
;; appear. It brings up a window and routes all callbacks.
;; => YOU actually are the one that calls this routine.

;; Arguments:
;;  mode-- ignored, but there because we're mimicking "oi-recite"
;;  title-- a string that becomes the title of the window
;;  disp-objs-- one or more iv_* display objects.

(define (iv-recite mode title . disp-objs)
  (let ( (objs-root (new-soSeparator))
	 (sel-root (new-soSelection))
	 (viewer (new-SoXtExaminerViewer))
	 (cb-info (new-SchemeSoCBInfo))
	 
	 )

    (set! *iv-group-calls* '())

    ;; Set up the callbacks
    (-> sel-root 'ref)
    (-> (-> sel-root 'policy) 'setValue SoSelection::SINGLE)
    (-> cb-info 'ref)
    (-> (-> cb-info 'callbackName) 'setValue "*iv-std-callback*")
    (-> sel-root 
	'addSelectionCallback  
	(get-scheme-selection-path-cb) 
	(void-cast cb-info))

    ;; Add nodes for all the viz objs
    (-> objs-root 'ref) 
    (iv-recite-helper-guy objs-root disp-objs)

    (-> sel-root 'addchild objs-root)

    ;; bring up the window
    (-> viewer 'setSceneGraph sel-root)   
    (-> viewer 'setTitle title)
    (-> viewer 'show)
    ))






;; This routine attaches the root of each of the viz objects
;; to the "objs-root" that got created in "iv-recite".

(define (iv-recite-helper-guy objs-root childlist)
  (if (eq? childlist '())
      objs-root
      (begin
	(-> objs-root 'addChild ((car childlist) 'recite))
	(iv-recite-helper-guy objs-root (cdr childlist))
	)))



;;; What a pain. And I can't believe it works.



