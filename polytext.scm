

(define (q) (load "polytext.scm"))
(load "mt_loader.scm")
(load "mt_loader.scm")
(load "mt_loader.scm")


(define a (list 0 0 0))
(define b (list 1 1 0))
(define c (list 2 0 0))
(define d (list 3 1 0))


(define pla (list a b c d))
(display pla)
(newline)


(display (mt-set-pl-length pla 5))
(newline)


