

;; Since R4RS does not specify a randum-number generator,
;; This code loads the random-number stuff from SLIB.
;; 
;; If you don't need random numbers, you don't need to 
;; load this. 

;; You might need to change the "homedir" variable to suit your system.


(define homedir "/usr/local/lib/slib/")

;; These are the files from SLib that I need.

;; To use the random-number generator
(load (string-append homedir "logical.scm"))
(load (string-append homedir "random.scm"))

;; To use the formattable printing utilities

(load (string-append homedir "strcase.scm"))
(load (string-append homedir "strport.scm"))
;; ?? (load "/usr/local/lib/slib/rev4-optional-procedures.scm")
(load (string-append homedir "format.scm"))


(define (rand) (random 1.0))

