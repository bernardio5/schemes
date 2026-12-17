

;; vector algebra implemented under duress.
;; no thanks to you, smay.

;; in this implementation, a vector is a plain old
;; lisp list. It can be of any length, although
;; cross-product is only defined for 3D.






;; +. Defined to add infinitely many vectors together.

;; this one adds two any-length vectors.
(define (v-add-helper-guy-helper a b so-far)
  (if (eq? a '())
    (reverse so-far)
    (v-add-helper-guy-helper (cdr a) (cdr b) (cons (+ (car a) (car b)) so-far))
    ))

;; this is the recursive helper for the real adder.
(define (v-add-helper-guy sum lst)
  (if (eq? lst '())
      sum
      (v-add-helper-guy (v-add-helper-guy-helper sum (car lst) '()) (cdr lst) )
      ))

;; Finally! adds any list of equal-length vectors.
(define (v-add . vlist)
  (v-add-helper-guy (car vlist) (cdr vlist)))








;; -. It will crash if length of a is more than b
;; defined for only two.
(define (v-sub a b)
  (v-sub-helper-guy a b '()))

(define (v-sub-helper-guy a b so-far)
  (if (eq? a '())
    (reverse so-far)
    (v-sub-helper-guy (cdr a) (cdr b) (cons (- (car a) (car b)) so-far)) 
    ))

;; scalar multiplication
(define (sc-mult v c)
  (sc-mult-helper-guy v c '()))

(define (sc-mult-helper-guy v c so-far)
  (if (eq? v '())
    (reverse so-far)
    (sc-mult-helper-guy (cdr v) c (cons (* (car v) c) so-far))
    ))


;; as matrix-multiply
(define (v-mult a b)
  (v-mult-helper-guy a b '())
  )

(define (v-mult-helper-guy a b so-far)
  (if (eq? a '())
    (reverse so-far)
    (v-mult-helper-guy (cdr a) (cdr b) (cons (* (car a) (car b)) so-far))
    ))


;; dot product
(define (v-dot a b)
  (v-dot-helper-guy a b 0.0))

(define (v-dot-helper-guy a b so-far)
  (if (eq? a '())
    so-far
    (v-dot-helper-guy (cdr a) (cdr b) (+ (* (car a) (car b)) so-far))
    ))


;; cross-product 
(define (v-cross a b)
  (list (- (* (list-ref a 1) (list-ref b 2))
	   (* (list-ref a 2) (list-ref b 1)))
	(- (* (list-ref a 2) (list-ref b 0))
	   (* (list-ref a 0) (list-ref b 2)))
	(- (* (list-ref a 0) (list-ref b 1))
	   (* (list-ref a 1) (list-ref b 0)))
	))


;; length
(define (v-length a)
  (sqrt (v-dot a a)))




;; normalization-- outputs a vector with same direction, 
;; but with length=1.
(define (v-norm a)
  (sc-mult a (/ 1 (v-length a))))




;; lerp

(define (v-lerp-helper-guy a d u)
  (if (eq? a '())
    '()
    (cons (+ (car a) (* u (car d)))
          (v-lerp-helper-guy (cdr a) (cdr d) u))
    ))


(define (v-lerp a b u)
  (v-lerp-helper-guy a (v-sub b a) u)) 


