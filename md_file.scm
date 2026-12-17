
;; The basis for an ability to generate MIDI files (format 1) is provided here.

;; file and port commands

(define *md-fn* "tmp.mid")
(define *md-port* '())    ;; output port


;; open the output file. 
(define (md-open fn)
  (begin
    (set! *md-fn* (string-append fn ".mid"))
    (set! *md-port* (open-output-file *md-fn*))
    ))

;; Close the output file.
(define (md-close)
  (close-output-port *md-port*))



;; outputs the bytes stored in the string 
(define (md-puts-chars-helper str so-far len)
  (if (< so-far len)
      (begin
	(display (string-ref str so-far) *md-port*)
	(md-puts-chars-helper str (+ 1 so-far) len)
	)))

(define (md-puts-chars str)
  (md-puts-chars-helper str 0 (string-length str)))







;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; formatting 

;; converts a string containing hexadecimal numbers 
;; to a string containing the equivalent bytes.
;; God help ya if ya give it an odd number of digits.

(define (md-hex->bytes-helper str target to-do so-far)
  (if (< (* 2 so-far) to-do)
      (begin
	(string-set! target so-far 
		     (integer->char (string->number (string (string-ref str (* so-far 2))
							    (string-ref str (+ 1 (* so-far 2)))) 16)
				    ))
	(md-hex->bytes-helper str target to-do (+ 1 so-far))
	)
      target
      ))

(define (md-hex->bytes str)
  (md-hex->bytes-helper str 
			(make-string (inexact->exact (* 0.5 (string-length str))))
			(string-length str) 
			0))

(define (md-puts-hex str)
  (md-puts-chars (md-hex->bytes str)))








;; convert a number to the format required for the time stamps
;; all this does is take the number to be output and reformat it
;; for the 1-4 byte code. Output is hex string.
(define (md-delta->hex ticks)
  (cond ( (< ticks 16)           ;; 1-byte; needs a padding "0"
	  (string-append "0" (number->string ticks 16))
	  )

	( (and (> ticks 15) (< ticks 128))   ;; 1-byte, 2-digit number
	  (number->string ticks 16)
	  )
 
	( (and (> ticks 127) (< ticks 16384))         ;; two-byte
	  (define mid (inexact->exact (/ ticks 128)))
	  (define low (- ticks (* mid 128)))

	  (set! mid (number->string (+ 128 mid) 16))
	  (if (< low 16) (set! low (string-append "0" (number->string low 16)))
	      (set! low (number->string low 16)))

	  (string-append mid low)
	  )

	( (and (> ticks 16383) (< ticks 2097152))           ;; 3-byte
	  (define high (inexact->exact (/ ticks 16384)))
	  (define mid (inexact->exact (/ (- ticks (* high 16384)) 128)))
	  (define low (- ticks (* high 16384) (* mid 128)))

	  (set! high (number->string (+ 128 high) 16))
	  (set! mid (number->string (+ 128 mid) 16))
	  (if (< low 16) (set! low (string-append "0" (number->string low 16)))
	      (set! low (number->string low 16)))

	  (string-append high mid low)
	  )

	( (> ticks 2097151)                                       ;; 4-byte
	  (define way-high (inexact->exact (/ ticks 2097152)))
	  (define high (inexact->exact (/ (- ticks (* way-high 2097152)) 16384)))
	  (define mid (inexact->exact (/ (- ticks (* way-high 2097152) (* high 16384)) 128)))
	  (define low (- ticks (* way-high 2097152) (* high 16384) (* mid 128)))


	  (set! way-high (number->string (+ 128 high) 16))
	  (set! high (number->string (+ 128 high) 16))
	  (set! mid (number->string (+ 128 mid) 16))
	  (if (< low 16) (set! low (string-append "0" (number->string low 16)))
	      (set! low (number->string low 16)))
	  (string-append way-high high mid low)
	  )
	))
	  



;; hex bytes; guaranteed to be even length.
(define (md-num->hex n)
  (define x (number->string n 16))
  (if (odd? (string-length x)) (set! x (string-append "0" x)))
  x)
  

;; hex bytes of a given length. Length specifies the number of characters, 
;; not the number of bytes.
(define (md-num->hex-len n len)
  (define x (number->string n 16))
  (string-append (make-string (- len (string-length x)) #\0)
	         x)
  )
  


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; constants and globals


;; Set these BEFORE you generate the header string for your file.

(define *md-timesig-num* 4)    ;; default is 4/4 time
(define *md-timesig-den* 4)    ;; that's 4 beats per measure / 4 beats per whole note.

(define (md-set-timesig num den)
  (begin (set! *md-timesig-num* num)
	 (set! *md-timesig-den* den)))


(define *md-pbm* 120)          ;; default is 120 beats per minute 


;; The secret mystery constants for midi hackers 

(define *md-divisions-per-beat* 240)      ;; usu. equal to divisions per 1/4 note. 

(define *md-divisions-per-clock* 10)      ;; divisions per MIDI clock signal





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; time conversions
;; There are all sorts of time units floating about, but midi events all need
;; their delta times in divisions. 


;; converts time measured in measures into a number of divisions.
(define (md-measures->dt measures)
  (* measures *md-bpm* *md-timesig-num* *md-timesig-den*))


(define (md-note->dt num-notes)
  (* num-notes *md-bpm* *md-timesig-num*))


(define (md-min->dt minutes)
  (* minutes *md-bpm* *md-divisions-per-beat*))


(define (md-sec->dt seconds)
  (* seconds *md-bpm* *md-divisions-per-beat* 0.016666666667))   ;; 0.01667 = 1/60






;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; some standard strings

;; Generates a header string for the midi file. There needs to be one.
;; Contains the number of tracks and other stuff.
(define (md-header-str num-tracks) 
  (string-append "4d54686400000006" 
		 "0001"                          ;;MIDI file type 1=>more than 1 track 
		 (md-num->hex-len num-tracks 4)   ;; => 2-byte track count
		 (md-num->hex-len (* 0.25 *md-timesig-den* *md-divisions-per-beat*) 4) ;;divisions/.25note
		 ))


;; Puts unneeded info about the time-signature into the file,
;; so someone else's program can disply it nicely.

(define (md-timesig-event-str)
  (string-append "00ff5804"
		 (md-num->hex-len *md-timesig-num* 2)
		 (md-num->hex-len (* (log *md-timesig-den*) 1.442695) 2)  ;; 1.4426 = 1/(ln 2)
		 (md-num->hex-len (/ *md-divisions-per-beat* *md-divisions-per-clock*) 2)
		 (md-num->hex-len (/ (* 768 *md-divisions-per-clock*) 
				     (* *md-divisions-per-beat* *md-timesig-den*) ) 2)
		 ))



;; The default tempo is 120 quarter-notes per minute.
;; If you want something else, set the constants, above, generate this string,
;; and output it somehow.

(define (md-tempo-event-str)
  (string-append "00ff5103"
		 (md-num->hex-len (/ (* 15000000 *md-timesig-den*) *md-bpm*) 6)))


(define md-track-header-str "4d54726b")
(define md-track-footer-str "00ff2f00")


;; select an instrument. Immediately.
(define (md-program-change-str which)
  (string-append "00c0" (md-num->hex-len which 2)))


;; set global volume. Immediately.
(define (md-global-volume-str what)
  (string-append "00b007" (md-num->hex-len what 2)))


;; note event! Takes "dt" in divisions; see above.
(define (md-note-str dt which vel)
  (string-append (md-delta->hex dt) "90" (md-num->hex which) (md-num->hex vel)))

;; note event! "dt" as above.
(define (md-note-off-str dt which)
  (string-append (md-delta->hex dt) "90" (md-num->hex which) "00"))


(define (md-put-header num-tracks)
  (md-puts-hex (md-header-str num-tracks)))


(define (md-put-track-zero)
  (md-puts-hex (string-append md-track-header-str
			      "00000013"
			      (md-timesig-event-str)
			      (md-tempo-event-str)
			      md-track-footer-str
			      )))


(define (md-put-track hexnotes instrument)
  (md-puts-hex (string-append md-track-header-str
			      (md-num->hex-len (+ 3 (string-length hexnotes) 4) 8)
			      (md-program-change-str instrument)
			      hexnotes
			      md-track-footer-str
			      )))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; HOW TO MAKE A MIDI FILE

;; 1) set *md-bpm*--  that's "beats per minute".
;; 2) call md-set-simesig with your time signature.
;; 3) somehow make some number of note-lists. make a list of them.
;; 4) make a list of instruments; one for each note-list.
;; 5) give the two lists to "md-make-file", along with a filename.


(define (md-make-file filename notelist-list instrument-list)
  (begin
    (md-open filename)
    (md-put-header (+ 1 (length notelist-list)))
    (md-put-track-zero)
    (md-make-file-helper notelist-list instrument-list)
    ))


(define (md-make-file-helper nll inl)
  (if (eq? nll '())
      (md-close)
      (begin
	(md-put-track (md-notelist->hex (car nll)) (car inl))
	(md-make-file-helper (cdr nll) (cdr inl))
	)))

