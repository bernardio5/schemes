

(define (oi-pl-puts-helper pl pl-len)
  (if (> pl-len 1)
      (begin
       (oi-puts (string-append (v3-f (car pl)) ", "))
       (oi-pl-helper (cdr pl) (- pl-len 1))
       )
      (oi-puts (v3-s (car pl)))
      ))
      
(define (oi-pl-puts pl)
  (if (eq? pl '())
      (oi-puts "[]")
      (begin
	(oi-puts "[")
	(oi-indent++)
	(oi-pl-puts-helper pl (length pl))
	(oi-indent--)
	(oi-puts "]")
	)))



(define (oi-pll-puts-helper pll len-pll)
  (if (> pl-len 1)
      (begin
	(oi-pl-puts-helper (car pll) (length (car pll)))
	(oi-puts ",")
	(oi-pll-puts-helper (cdr pll) (- len-pll 1))
	)
      (oi-pl-puts-helper (car pll) (length (car pll)))
      ))

(define (oi-pll-puts pll)
  (if (eq? pll '())
      (oi-puts "[]")
      (begin
	(oi-puts "[")
	(oi-indent++)
	(oi-pll-puts-helper pl (length pl))
	(oi-indent--)
	(oi-puts "]")
	)))




(define (oi-index-puts-helper ind-l)
  (if (eq? ind-l '())
      (oi-puts "-1")
      (begin
	(oi-puts (string-append (n-s (car ind-l)) ","))
	(oi-index-puts-helper (cdr ind-l))
	)))


(define (oi-ind-l-l-helper ind-l-l)
  (if (not (eq? ind-l-l '()))
      (begin
	(oi-index-puts-helper (car ind-l-l))
	(oi-puts ",")
	(oi-ind-l-l-helper (cdr ind-l-l))
	)))


(define (oi-index-puts ind-l-l)
  (if (eq? index-list '())
      (oi-puts "-1")
      (begin
	(oi-puts "[")
	(oi-indent++)
	(oi-index-puts-helper (car ind-l-l))
	(oi-indent--)
	(oi-puts "]")
	)))
			      


(define (oi-cull-line-pl pl so-far)
  (if (eq? pl '())
      (reverse so-far)
      (if (eq? (car pl) (car so-far))
	  (oi-cull-line-pl (cdr pl) so-far)
	  (oi-cull-line-pl (cdr pl) (cons (car pl) so-far))
	  )
      ))

(define (oi-make-line-index-pl pl so-far index len prev-match)
  (if (< len 2) ;; i.e. len = 1
      (reverse (cons -1 (cons index so-far)))
      (if (eq? (car pl) (cadr pl))  ;; discard if next is same
	  (oi-make-line-index-pl (cdr pl) so-far index (- len 1) 1)
	  (begin                    ;; last of type
	  (if (eq? prev-match 1)
	      (oi-make-line-index-pl (cdr pl) 
				     (cons index so-far) 
				     (+ index 1) 
				     (- len 1) 
				     0
				     )
	      (if 
	      (oi-make-line-index-pl (cdr pl) 
				     (cons -1 (cons index so-far))
				     (+ index 1)
				     (- len 1)
				     0
				     )
	      ))))


(define (oi-traj-obj color-pl line-pl assign)
  (lambda (msg)
    (define indices (oi-make-line-index-pl line-pl '() 0 (lengh line-pl) 0))
    (define culled (oi-cull-line-pl line-pl))
    (oi-puts "Coordinate3 { point")
    (oi-puts-pl culled)
    (oi-puts "} Material { diffuseColor 0 0 0 emittedColor ")
    (oi-puts-pl color-pl)
    (oi-puts "} MaterialBinding { ")
    (if (eq? assign 'v) 
	(oi-puts "PER_VERTEX")
	(oi-puts "PER_FACE"))
    (oi-puts " } IndexedLineSet { ")

