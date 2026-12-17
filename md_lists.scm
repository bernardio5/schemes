
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; NOTE LISTS are lists of "notes".
;;    A note is a list: '(abs-t dt duration key-number velocity)

;; Note-lists normally are kept in reverse order, time-wise (last note is first)
;; because that way it's faster to append stuff to the end of the note list.

;; abs-t and dt are both in divisions; use the time-conversion routines in "md_file.scm"



(define (mdn-at note) (car note))
(define (mdn-dt note) (cadr note))
(define (mdn-dr note) (caddr note))
(define (mdn-kn note) (cadddr note))
(define (mdn-vl note) (caddr (cddr note)))






;; append "note" to a note-list. 
;; if abs-t is '(), set it. If dt is '(), set it.
;; if both are wrong, crap out.
;; Assumes that the new note will be the last one.
;; Returns a new note list,

(define (append-note note notes)
  (if (eq? notes '())
      (if (eq? (mdn-at note) '())
	  (list (cons (mdn-dt note) (cdr note)))
	  (list (cons (mdn-at note) (cons (mdn-at note) (cddr note))))
	  )
      (if (eq? (mdn-at note) '())  ;; we're going to set abs-t
	  (cons (cons (+ (mdn-dt note) (mdn-at (car notes)))
		      (cdr note))
		notes)
	  (cons (cons (mdn-at note)
		      (cons (- (mdn-at note) (mdn-at (car notes)))
			    (cddr note)))
		notes)
	  )
      )
  )




;; This one is much slower. Well, O(n) instead of O(1)
;; It uses the absolute time of the note, or a potentially
;; negative dt, to insert the note into the track.
;; returns the new note list


(define (md-insert-note note notes)
  (if (eq? notes '())
      (if (eq? (mdn-at note) '())
	  (list (cons (mdn-dt note) (cdr note)))
	  (list (cons (mdn-at note) (cons (mdn-at note) (cddr note))))
	  )
      (if (eq? (mdn-at note) '())
	  (md-insert-note-helper notes 
				 (cons (+ (mdn-dt note) (mdn-at (car notes))) (cdr note))
				 '())
	  (md-insert-note-helper notes note '())
	  )
      )
  )
  

;; The call has already set abs-t. dt is wrong. The note has to go somewhere;
;; find out where.

(define (md-insert-note-helper notes note results)
  (if (eq? notes '())   ;; hit bottom?
      (reverse (cons (list (mdn-at note) (cons (mdn-at note) (cddr note)))
		     (mdnl-set-prev (mdn-at note) results)))
      (if (> (mdn-at note) (mdn-at (car notes)))  
	  ;; note goes here! GOD what a mess.
	  (list-append (reverse (cons (cons (mdn-at note) 
					    (cons (- (mdn-at note) (mdn-at (car notes)))
						  (cddr note)))
				      (mdnl-set-prev (mdn-ab note) results)))
		       notes)

	  (insert-note-helper (cdr notes) note (cons (car notes) results)) ;; recurse

	  )))






;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Note-list plumbing routines

;; use this routine only on "reversed" note-lists in which 
;; the notes occur in playing order in the list. 
;; Use it to set the dt of the first note so you can put a new note 
;; in front of it and have the dt be correct.
(define (mdnl-set-prev abs-t note-list)
  (define ick (car note-list))
  (cons (cons (car ick)
	      (cons (- (car ick) abs-t)
		    (cddr ick))
	      ))
  )



;; for regular, reverse-order note lists, this will return the last
;; abs-t.
(define (mdnl-last-time note-list)
  (car (car note-list)))




;; this routine merges two note lists, a and b. Call it with "way" = 'a or 'b,
;; doesn't matter, and with "so-far"=='(), does matter.

;; This routine is basically a huge CASE statement, but with 5 tests:
;;   whether a=='(), whether b=='(), whether so-far=='(), whether way=='a,
;;   and whether the abs-t of the last note of "a" comes before or after the 
;;   last note of "b"

;; Boy is this ever going to be pure hell to debug.
;; "way" indicates which list the first note in "so-far" came from.

(define (md-merge-note-lists way a b so-far)
  (if (eq? a '())
      (if (eq? b '())
	  (if (eq? so-far '())
	      so-far
	      (reverse (mdnl-set-prev 0.0 so-far))
	      )
	  (if (eq? so-far '())
	      b
	      (if (eq? way 'a)
		  (reverse (append-list (reverse b) 
					(mdnl-set-prev (mdnl-last-time b) so-far)))
		  (reverse (append-list (reverse b) so-far))
		  )
	      )
	  )
      (if (eq? b '())   
	  (if (eq? so-far '())
	      a
	      (if (eq? way 'a)
		  (reverse (append-list (reverse a) so-far))
		  (reverse (append-list (reverse a)
					(mdnl-set-prev (mdnl-last-time a) 
						       so-far)))
		  )
	      )


	  ;; a!='() and  b!='() => recurse
	  (if (eq? so-far '())
	      (if (> (mdnl-last-time a) (mdnl-last-time b))
		  (md-merge-note-lists 'a (cdr a) b (list (car a)))
		  (md-merge-note-lists 'b a (cdr b) (list (car b)))
		  )
	      (if (eq? way 'a)
		  (if (> (mdnl-last-time a) (mdnl-last-time b))
		      (md-merge-note-lists 'a (cdr a) b (cons (car a) so-far))
		      (md-merge-note-lists 'b a (cdr b) (cons (car b) 
							      (mdnl-set-prev (last-time b)
									     so-far)))
		      )
		  (if (> (mdnl-last-time a) (mdnl-last-time b))
		      (md-merge-note-lists 'a (cdr a) b  (cons (car a) 
							       (mdnl-set-prev (last-time a)
									     so-far)))
		      (md-merge-note-lists 'b a (cdr b) (cons (car b) so-far))
		      )
		  )
	      )
	  )
      )
  )





    
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; routines having to do with note-list=>
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;                   MIDI string conversion.


;; This routine takes a note-list and returns a second note-list 
;; containing the note-off events associated with the list.
;; Call with "results"="()
    
;; remember: note format: (list abs-t dt duration key-number velocity)

(define (md-make-note-offs notes results)
  (if (eq? notes '())
      (reverse results)
      (md-make-note-offs (cdr notes)
		      (cons (list (+ (mdn-dt (car notes)) (mdn-at (car notes)))
				  0.0
				  0.0
				  (mdn-ky (car notes))
				  0.0)
			    (mdnl-set-prev (+ (mdn-dt (car notes)) (mdn-at (car notes)))
					   results)
		      )
      )))
	


;; returns the string corresponding to all the events that the note-list 
;; requires to be played. 

;; does the following: !) adds in the note-offs for the note list @) reverses the 
;; combined list #) gives the helper a "" to start with.

;; You gotta do it this way. Note off events can get scrambled up; they don't
;; always occur immediately after the note they're turning off. Therefore the dt
;; of the note-off event will be screwed up by the intervening note-on/off event;
;; therefore we have to merge note on's and note off's here.

;; note that md-nl->hex does NOT provide events for anything but note on's/off's
;; but we're getting real close to actually having a wrking MIDI generator 
;; with this function.

(define (md-notelist->hex notes)
  (mdnl->hex-helper (reverse (md-merge-notelists notes (md-make-note-offs notes '()))) ""))


(define (mdnl->hex-helper notes hex)
  (if (eq? notes '())
      hex
      (mdnl->hex-helper (cdr notes)
			(string-append hex 
				       (md-note-str (mdn-dt (car notes)) 
						    (mdn-ky (car notes))
						    (mdn-vl (car notes)))
				       ))))

