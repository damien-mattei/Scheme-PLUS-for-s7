;; Translated from Scheme+ for Gauche (increment.sld) for s7.
;; Translated from Scheme+ for CHICKEN (increment.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (increment.rkt) for Guile.



(define-library (Scheme+ increment)

  (import
	(scheme base)
	(scheme case-lambda)
	(scheme char)
	(scheme complex)
	(scheme cxr)
	(scheme eval)
	(scheme file)
	(scheme inexact)
	(scheme lazy)
	(scheme process-context)
	(scheme read)
	(scheme write)
	(Scheme+ s7-compat))

  (export
	incf
	add1)

  (begin



  
    


;; increment variable
;; this is different than add1 in DrRacket
(define-syntax incf
  (syntax-rules ()
    ((_ x)   (begin (set! x (+ x 1))
		    x))))

(define-syntax add1
  (syntax-rules ()
    ((_ x)   (+ x 1))))




 ; end library

  ) ; end begin
) ; end library
