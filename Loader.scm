

;; This file defines one function that loads all 
;; of Neal's scheme routines.

;; The function can take a variable number of tokens.
;; How do I get them to it? So it's a 2-line initialization:
;; (load "Loader.scm")
;; (setup-neal 'mt 'fn 'md 'gm 'oi 'ps 'sc)



;; set "homedir to be the FULL PATH NAME to the DIRECTORY
;; holding neal's scheme libs.

(define homedir "/nfs/grumpy/home/cis/mcdonald/scheme/libs/")

(define (setup-neal . which)
  (let ( (hl-loaded 0)
	 (mt-loaded 0)
	 (fn-loaded 0)
	 (md-loaded 0)
	 (gm-loaded 0)
	 (oi-loaded 0)
	 (ps-loaded 0)
	 (sc-loaded 0)
	 
	 )

   (define (mt-loader)
    (if (eq? hl-loaded 0)
	(begin (load (string-append homedir "helper.scm"))
	       (set! hl-loaded 1)))
    (load (string-append homedir "mt_pts.scm"))
    (load (string-append homedir "mt_splines.scm"))
    (load (string-append homedir "mt_vectors.scm"))
    (load (string-append homedir "mt_matrix.scm"))
    (load (string-append homedir "mt_lorenz.scm"))
    (load (string-append homedir "mt_funct.scm"))
    (load (string-append homedir "mt_pgl.scm"))
    (set! mt-loaded 1)
    )


  (define (fn-loader)
    (if (eq? mt-loaded 0) (mt-loader))
    (load (string-append homedir "fn_arr.scm"))
    (load (string-append homedir "fn_arr3d.scm"))
    (load (string-append homedir "fn_color.scm"))
    (load (string-append homedir "fn_dxf.scm"))
    (load (string-append homedir "fn_knots.scm"))
    (load (string-append homedir "fn_map.scm"))
    (load (string-append homedir "fn_rays.scm"))
    (set! fn-loaded 1)
    )


  (define (md-loader)
    (if (eq? mt-loaded 0) (mt-loader))
    (load (string-append homedir "md_file.scm"))
    (load (string-append homedir "md_notes.scm"))
    (load (string-append homedir "md_lists.scm"))
    (load (string-append homedir "md_beats.scm"))
    (set! md-loaded 1)
    )


  (define (gm-loader)
    (if (eq? mt-loaded 0) (mt-loader))
    (load (string-append homedir "gm_file.scm"))
    (load (string-append homedir "gm_basic.scm"))
    (load (string-append homedir "gm_shaders.scm"))
    ;; (load (string-append homedir "gm_labels.scm"))
    ;; (load (string-append homedir "gm_display.scm"))
    (load (string-append homedir "gm_props.scm"))
    (load (string-append homedir "gm_motion.scm"))
    (set! gm-loaded 1)
    )


  (define (oi-loader)
    (if (eq? mt-loaded 0) (mt-loader))
    (load (string-append homedir "oi_file.scm"))
    (load (string-append homedir "oi_vrml.scm"))
    (load (string-append homedir "oi_objs.scm"))
    (load (string-append homedir "oi_labels.scm"))
    (load (string-append homedir "oi_display.scm"))
    (load (string-append homedir "oi_props.scm"))
    (load (string-append homedir "oi_motion.scm"))
    (set! oi-loaded 1)
    )


  (define (ps-loader)
    (if (eq? hl-loaded 0)
	(begin (load (string-append homedir "helper.scm"))
	       (set! hl-loaded 1)))
    (load (string-append homedir "ps_file.scm"))
    (set! ps-loaded 1)
    )

  (define (sc-loader)
    (if (eq? mt-loaded 0) (mt-loader))
    (load (string-append homedir "sc_parts.scm"))
    (set! sc-loaded 1)
    )

  (define (load-neal-h whichlist)
    (if (not (eq? whichlist '()))
	(begin
	  (cond ( (eq? (car whichlist) 'mt) (mt-loader) )
		( (eq? (car whichlist) 'fn) (fn-loader) )
		( (eq? (car whichlist) 'md) (md-loader) )
		( (eq? (car whichlist) 'gm) (gm-loader) )
		( (eq? (car whichlist) 'oi) (oi-loader) )
		( (eq? (car whichlist) 'ps) (ps-loader) )
		( (eq? (car whichlist) 'sc) (sc-loader) )
		)
	  (load-neal-h (cdr whichlist))
	  )))

  (load-neal-helper which)
)

