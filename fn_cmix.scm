

;; This file gives you routines that let you manipulate
;; color sort of like paint does.

;; DEPENDENCIES: requires the routines in "mt_*"


;; In this file's representation, color is a continuous function
;; of light wavelength. There is a light color, which 
;; describes incident light on an object. There is a paint color,
;; which tells what fraction of each of the light wavelengths
;; is reflected from the object. 

;; To convert these color functions into an RGB triplet, 
;; they are convoluted with 3 different absorption functions,
;; one for each of R, G, and B. The result of this convolution 
;; is integrated, and this (we pray) is a number between 0 and 1, 
;; which then becomes one of the RGB values.

;; The functions are represented as point-lists (see mt_*), 
;; and are interpolated by the hermetian spline routines.
;; The domain is 0->1, which corresponds to 0->360 on the old color
;; wheel, or 400->640 angstroms on the old light wavelength.


;; SLIGHT PROBLEM: due to the hermetian interpolation method,
;; all of the color functions have to have at least 4 (FOUR) 
;; data points. Data points are 2D: (color, intensity)



;; LIGHTS: 

;; A cheap white light
(define (col-grey-light inten) (list (list 0.00 inten)
				     (list 0.25 inten)
				     (list 0.50 inten)
				     (list 0.75 inten)
				     (list 1.00 inten)))
			
;; Converts a color to a light by multiplying it by some intensity value

(define (col-light c inten) 
  (



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; COLORS
;; These are a few standard colors
;; A note about scale: since intensity is determined by an integration,
;; "brightness" is a function of both the intensity AND the size of the 
;; non-zero color region. RGB White (1, 1, 1) could be the result of 
;; either very intense color on a few wavelengths, or relatively dim color
;; over a wide region of the spectrum. This is in fact how your eye works, 
;; but it's more difficult mathematically, because we want to control both
;; color and brightness, and they're not seperable.

;; solution: you get preliminary RGB colors, which sometimes have components
;; larger than 1, but you then scale them with some function that takes 
;; an argument that specifies the overall RGB intensity (defined as the sum
;; of the R, G, and B values) you want.


;; Here's a function that gives you a "bump" of non-0 color
;; that is nicely rounded and centered on the location you like.

;; arguments: "color": the wavelength of light that's the maximum inten
;; "max-inten" the maximum of the function. "purity": how quickly the 
;; functions falls away from maximum-- purity=0 => fast falloff p=1 => slow.
;; "width": how wide the non-0 portion of the function is.

(define (col-bump-col color width purity max-inten)
  (let ( (result '())
	 )
    (if (> 1.0 (+ color width))
	(set! result (cons (list 1.0 0.0) result))
	)
    (set! result (append (list (list (- color width) 0.0)
			       (list (- color (* 0.8 width) )
				     (* purity max-inten))
			       (list color max-inten)
			       (list (+ color (* 0.8 width))
				     (* purity max-inten))
			       (list (+ color width) 0.0)
			       )
			 result))
    (if (< 0.0 (- color width))
	(set! result (cons (list 0.0 0.0) result))
	)
    result
    ))







;; some standard colors

(define col-red    (col-bump-col 0.1 0.095 0.5 1.0))
(define col-orange (col-bump-col 0.2 0.095 0.5 1.0))
(define col-yellow (col-bump-col 0.3 0.095 0.5 1.0))
(define col-green  (col-bump-col 0.5 0.095 0.5 1.0))
(define col-blue   (col-bump-col 0.7 0.095 0.5 1.0))
(define col-indigo (col-bump-col 0.8 0.095 0.5 1.0))
(define col-violet (col-bump-col 0.9 0.095 0.5 1.0))


;; An exceptionally pure grey
(define (col-gray-col inten) (list (list 0.00 inten)
				   (list 0.25 inten)
				   (list 0.50 inten)
				   (list 0.75 inten)
				   (list 1.00 inten)))

(define col-white (col-gray 1.0))
(define col-black (col-gray 0.0))




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; EYE MODEL FUNCTIONS:
;; For converting paints into RGB triplets. 


;; These functions represent the intensities of the various types
;; of light receptors in the human eye. 

(define col-red-cone-fn (list (list 0.0 )
			      ))





;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;; functions on colors
;; 


;; returns c1 with extra samples; the ones c2 has.
(define (col-addsamples c1 c2)
  (let ( (t -1.0)
	 (c1temp c1)
	 (c2temp c2)
	 (c1f '())
	 (c2f '())
	 )
    








(define (col-mix c1 c2)
  (let* ( (c1a (mt-resample-pl c1 







(define (while var test body)
  (if (test var)
      (body)
      (while var test body)))
