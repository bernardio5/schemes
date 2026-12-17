

;; this routine will load the file specified 
;; and put it in an examinerViewer.


(define (iv-view-it fn)
 (begin
	(soxt::init "Ivy")
	(define myScene (new-soinput))
	(if (-> myScene 'openFile fn)
	    (begin
		(define myGraph (new-soSeparator))
		(set! myGraph (sodb::readall myScene))
		(if (not (eq? myGraph '()))
		    (begin
			(define myViewer (new-soxtexaminerviewer))
			(-> myViewer 'setscenegraph myGraph)
			(-> myViewer 'show)
			(schedule-scheme-callback)
			(soxt::mainloop)
			)
		    (display "viewit::problem reading file")
		))
   	     (display "viewit::couldn't open file")
	)))


