
;; this would be much nicer as a slib #include.
;; Unfortuneately, a scan of slib turns up nothing.

;; This shamelessly slow monster implements basic matrix
;; functionality. Someday I might rewrite it if I'm still employed.

;; As defined here, a matrix is a variable-length list of lists.
;; Actually, it's a list of rows, which are lists of numbers.
;;
;; The maker routine will crap out if you try to make a mx with 
;; uneven rows.



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; helper functions

;; this pair gives you a routine that returns the first n
;; elements of a list
(define (mt-first-n-helper-guy so-far n the-list)
  (if (> n 0)
      (mt-first-n-helper-guy (cons (car the-list) so-far)
			  (- n 1)
			  (cdr the-list))
      (reverse so-far)))

(define (mt-first-n the-list n)
  (mt-first-n-helper-guy '() n the-list))


;; This function sets the nth element of a list to be x
;; instead of whatever it is to start off with

(define (list-set-helper so-far lst n x)
  (if (> n 0)
      (list-set-helper (cons (car lst) so-far) (cdr lst) (- n 1) x)
      (append (reverse so-far) (list x) (cdr lst))))

(define (list-set! lst n x)
  (if (> n (length lst))
      lst
      (list-set-helper '() lst n x)))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constructor


;; constructors helper:
;; converts a blank list of "entries" into the matrix
;; row-by-row structure.


(define (mx-make-helper-guy rows-to-go row-size entries)
  (if (> rows-to-go 0)
      (cons (mt-first-n entries row-size) 
	    (mx-make-helper-guy (- rows-to-go 1) 
				row-size 
				(list-tail entries row-size)
				))
      entries
      )
  )
	


;; Returns a new matrix. Specify the number of columns, 
;; (the number of rows is taken care of automatically), 
;; and then a long sequence of numbers.

(define (mt-list->mx nrows lst)
  (if (eq? (modulo (length lst) nrows) 0)
      (mx-make-helper-guy nrows (/ (length lst) nrows) lst)
      (display "list->mx:: wrong number of entries=> uneven rows.")
      ))

			

;; For this one, which I think will be less useful,
;; don't put the entries in a list.	    

(define (mx-make nrows . entries)
  (if (eq? (modulo (length lst) nrows) 0)
      (mx-make-helper-guy nrows (/ (length entries) nrows) entries)
      (display "mx-make:: wrong number of entries for this row width.")
      ))







;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Operations on matrices




(define (mx-num-columns A) (length (car A)))

(define (mx-num-rows A) (length A))




;; sets the (i, j)th entry of A to be x

(define (mx-set! A i j x)
  (list-set! A 
	     i
	     (list-set! (mx-get-row A i) j x)))





;; returns the (i,j)th entry of A

(define (mx-ref A i j)
  (list-ref (list-ref A i) j))





;; Returns row i of A. Numbering starts at 0.

(define (mx-get-row A i) (list-ref A i))






;; Returns a list that is the nth colum of A.
;; A lot slower than getting a row.

(define (mx-get-col-helper-guy A col-num num-rows ctr)
  (if (> ctr 0)
      (cons (list-ref (list-ref A (- num-rows ctr)) col-num)
	    (mx-get-col-helper-guy A col-num num-rows (- ctr 1))
	    )
      (list (list-ref (list-ref A num-rows) col-num))
      ))


(define (mx-get-col A n)
  (let ( (nr (- (mx-num-rows A) 1)) )
    (mx-get-col-helper-guy A n nr nr)
    ))








;; Multiplies all the elements of the ith row of A by c.
(define (mx-sc-mult-row A i c)
  (list-set! A i (sc-mult (mx-get-row A i) c)))






;; Returns the mx C st C=A+B

(define (mx-add A B)
  (let ( (nrowsA (mx-num-rows A))
	 (nrowsB (mx-num-rows B))
	 (ncolsA (mx-num-columns A))
	 (ncolsB (mx-num-columns B))
	 )
    (if (or (not (eq? nrowsA nrowsB)) 
	    (not (eq? ncolsA ncolsB)))
	(display "mx-add:: you're trying to add mxn that aren't the same size.")
	(mx-add-helper-guy A B)
	)))

(define (mx-add-helper-guy A B)
  (if (eq? A '())
      '()
      (cons (v-add (car A) (car B))
	    (mx-add-helper-guy (cdr A) (cdr B))
	    )))






;;;;;
;; Returns the transpose of A


(define (mx-transpose-helper-guy A n-cols current-col)
  (if (eq? 0 current-col)
      (list (mx-get-col A n-cols))             ;; return the bottom col
      (cons (mx-get-col A (- n-cols current-col))
	    (mx-transpose-helper-guy A n-cols (- current-col 1))
	    )
      ))

(define (mx-transpose A)
  (let ( (nc (- (mx-num-columns A) 1)) )
    (mx-transpose-helper-guy A nc nc)))





;;;;;;
;; Returns b st Ax=b, where A is a mx, and x and b are vectors (lists)

(define (mx-v-mult A x)
  (if (not (eq? (length x) (mx-num-columns A)))
      (display "mx/vector mult:: A is not the right width for x")
      (mx-v-mult-helper-guy A x)
      ))

(define (mx-v-mult-helper-guy A x)
  (if (eq? A '())
      '()
      (cons (v-dot (car A) x)
	    (mx-v-mult-helper-guy (cdr A) x))
      ))






;;;;;
;; Returns C st C=AB, where A, B, and C are matrices.
;; Slow a as all hell, but debuggable.

;; this is what gets called, but it just calls a helper function.
(define (mx-mult A B)
  (let ( (ncA (- (mx-num-columns A) 1)) ;; == i, the number of columns of C
	 (ncB (- (mx-num-columns B) 1)) ;; =j, the number of mults per entry.
	 (nrA (- (mx-num-rows A) 1)) ;; == j
	 (nrB (- (mx-num-rows B) 1)) ;; == k, the number of rows of C 
	 )
    (if (not (eq? ncA nrB))
	(display "mx-mult:: A and B can't be multiplied-- wrong size")
	(mx-mult-make-the-rows A (mx-transpose B) nrA ncA ncB nrA))))

;; remember, B has been transposed, so traverse both A and Bt by rows.
(define (mx-mult-make-the-rows A Bt i j k which-row)
  (if (> which-row 0)
      (append (mx-mult-make-the-rows A Bt i j k (- which-row 1))
	      (list (mx-mult-do-row-entries (mx-get-row A which-row)
				      Bt 
				      k 
				      k))
	    )
      (list (mx-mult-do-row-entries (mx-get-row A 0) Bt k k))
      ))		                       ;; i?

(define (mx-mult-do-row-entries A-row Bt k which-col)
  (if (> which-col 0)
      (cons (v-dot A-row (mx-get-row Bt (- k which-col)))
	    (mx-mult-do-row-entries A-row Bt k (- which-col 1))
	    )
      (list (v-dot A-row (mx-get-row Bt k)))
      ))






;;;;;;
;; mx manipulation routines:
;; Routines to be used by solvers, decomposers, etc




;; This routine returns a version of A wherein 
;; the elements of the nth row of A have all been 
;; multiplied by x

(define (mx-row-mult A n x)
  (list-set! A n (sc-mult (mx-get-row A n) x)))





;; This routine returns a version of the mx A 
;; wherein the elements of the ith row of A
;; have had the elements of the jth row added to them.

(define (mx-row-add A i j)
  (list-set! A i (v-add (mx-get-row A i) (mx-get-row A j))))





;; Swap the ith and jth rows of A

(define (mx-row-swap A i j)
  (let ( (ri (mx-get-row A i))
	 (rj (mx-get-row A j)) )
    (list-set! (list-set! A i rj) j ri)))






;; Set the nth element of the nth row of A to 1
;; by dividing all the elements of that row by the 
;; current value of that element.

;; Avoid divide by zero!
(define *mx-epsilon* 0.00001)


(define (mx-diagonalize-row A n)
  (let ( (factor (mx-ref A n n)) )
    (if (> (abs factor) *mx-epsilon*)
	(display "mx-diagonalize-row:: zero diagonal element!")
	(list-set! A n (sc-mult (mx-get-row A n) (/ 1 factor)))
	)))

