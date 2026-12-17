
;; This file implements the hierarchy of graphical data objects.

;; The basic hierarchy is:
;;  points are at the lowest level.
;;    Points are implemented as lists of coordinates-- lists, not vectors.
;;    See "vector.scm"
;;  collections of points make up potentially many objects.
;;    point-lists are lists of points.
;;    point-list + interpolation method -> spline
;;    point-list + adjacency list -> graph
;;    point-list + field samples -> field ?


;;  splines
;;    We should be able to support arbitrary interpolation methods.
;;    An interpolation method should be implemented as a routine 
;;      that takes a point-list, other info (like weights) and a parameter
;;      in the range 0->1, and returns a point.
;;    We should be able to aggregate splines into surfaces.
;;    We should implement various operations on splines.
;;      samplers, resamplers, conversion into display objects.

;; ******* The standard source for the variable names and algorithms
;; ******* here will be _Computer Graphics, Principles and Practice_
;; ******* Foley et al, 1990, chapter 11.

;; ADDITIONAL DATA FOR POINT LISTS:
;; Often, mere positioning data is not enough. If you're in this state,
;;    you have several options:
;;    1) Extra dimentionality: as long as the first 3 elements in each
;;       point are position information, you can have any amount of
;;       real-valued data in each point. You're only going to be able
;;       to use the first 3 for graphing, though.
;;    2) If your extra data is not in real numbers, you'll have to have 
;;       a seperate list for it.

;; Discussion: would it make sense to reserve coordinate 4 for lists of
;; un-real data? for instance, you could have a point (x y z (a)).
;; Well, no, becuase I would have to rewrite all the vector manipulation
;; routines to jump over the 4th entry. Tough it out, kids.



;;  Graphs
;;    Other people have done far more with graphs than I. Let them put
;;    their stuff here.
;;    A graph is a list of adjacencies. Each point on a graph is a list
;;    of the numbers of the nodes that are adjacent to it.
;;    I think. Anyway, I'm not implementing anything here-- look for a
;;    "mt_graph.scm"-- if there is one, that's where my work will be.

;;  Surfaces
;;    Splines + spline interpolator -> surface
;;    



;; Stuff for making points


;; returns a list -- that's a point.
(define (mt-pt-make . coordlist) coordlist)



;; coordinate access. Supports standard notations.
(define (mt-pt-get-x pt) (car pt))
(define (mt-pt-get-y pt) (cadr pt))
(define (mt-pt-get-z pt) (caddr pt))

(define (mt-pt-get-r pt) (car pt))
(define (mt-pt-get-g pt) (cadr pt))
(define (mt-pt-get-b pt) (caddr pt))




;; Scrap data manufacture-- makes point-list*'s with 
;; a regular number of entries.


(define (mt-make-ptl len val)
  (vector->list (make-vector len val)))

(define (mt-make-ptll len pl-len val)
  (vector->list (make-vector len
			     (mt-make-ptl pl-len val))))

(define (mt-make-ptlll len 
		       pll-len 
		       pl-len 
		       val)
  (vector->list (make-vector len 
			    (mt-make-ptll pll-len pl-len val))))



;; makes a new ptl with the same dimensionalities
;; as the input ptl

(define (mt-dupe-ptl ptl val)
  (mt-make-ptl (length ptl) val))

(define (mt-dupe-ptll ptll val)
  (mt-make-ptll (length ptll) (length (car ptll)) val))

(define (mt-dupe-ptlll ptlll val)
  (mt-make-ptll (length ptlll) 
		(length (car ptlll)) 
		(length (car (car ptlll)))
		val))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; MAPS
;; Mapping routines for manipulating point-lists.


;; This one maps one point-list to another using some function
;; that needs no other arguments.

(define (mt-ptl-map ptl fn)
  (mt-ptl-map-helper ptl fn '()))

(define (mt-ptl-map-helper ptl fn so-far)
  (if (eq? ptl '())
      (reverse so-far)
      (mt-ptl-map-helper (cdr ptl) fn (cons (fn (car ptl)) so-far))
      ))



;; This one maps one point-list to another using some function
;; that uses a different argument or list of args for each point.
;; Note that if the length of the argument list is shorter than
;; the point-list, you get an error.

(define (mt-ptl-map-args ptl argl fn)
  (mt-ptl-map-args-helper ptl argl fn '()))

(define (mt-ptl-map-args-helper ptl argl fn so-far)
  (if (eq? ptl '())
      (reverse so-far)
      (if (eq? argl '())
	  (tg "error:: mt-ptl-map-args: not enough arguments")
	  (mt-ptl-map-args-helper (cdr ptl) 
				  (cdr argl) 
				  fn 
				  (cons (fn (car ptl) (car argl)) so-far)
				  ))))






;;;;;;;;; Maps for point-list-lists.

;; For this one, "fn" is a function that takes one point as an argument.
(define (mt-ptll-map ptll fn)
  (mt-ptll-map-helper ptll fn '()))

(define (mt-ptll-map-helper ptll fn so-far)
  (if (eq? ptll '())
      (reverse so-far)
      (mt-ptll-map-helper (cdr ptll)
			  fn
			  (cons (mt-ptl-map (car ptll) fn)
				so-far))
      ))



(define (mt-ptlll-map ptlll fn)
  (mt-ptlll-map-helper ptlll fn '()))


(define (mt-ptlll-map-helper ptlll fn so-far)
  (if (eq? ptlll '())
      (reverse so-far)
      (mt-ptlll-map-helper (cdr ptlll)
			  fn
			  (cons (mt-ptll-map (car ptlll) fn)
				so-far))
      ))





