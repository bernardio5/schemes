

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;  This file provides routines to make it easier to input melodies.

;;  A "melody" structure has the following format:
;;       (list mnote mnote ...)

;; Left unspecified are key, base octave, tempo, time signature,
;; and whatever else. This information is provided when the 
;; melody is converted into a note-list.

;; A melody note is a pair of numbers in the list: note# and duration.
;;  duration here is measured in 64th notes-- an 8th note, "doe" would be
;;  the pair "1 8". A -1 as the note number indicates a rest.

;; the note number refers to the note's place in its scale, not a MIDI
;; key number. Below is a list of supported keys. Key encapsulates the 
;; idea of tuning. Most keys have 24 notes: 8 plains, 8 sharps and 8 flats.
;; But other tunings could give you a different number. 
;; Do I need to know more about this? Yes I do.

;; This makes a melody sensitive to what key it's in?

(define (md-melody->note-list key beats-per-min beats-per-measure 
			      beats-per-note base-octave melody so-far)
  (if (eq? melody '()) 
      so-far
      (
       )))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;  This routine takes a key, octave and a note number and returns
;; a MIDI key number.


;; These lists assume that middle c is 0 and give you 8 key numbers 
;; for the 8 notes in a scale.

(define md-key-c (list 1 2 3 4 5 6 7 8))
(define md-key-d-major (list ))

;; etc.

(define (md-note->key key octave note)
  (+ (* octave 12) (list-ref key note) 5))









