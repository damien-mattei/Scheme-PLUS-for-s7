;; Translated from Scheme+ for Gauche (conjunction.sld) for s7.
;; Translated from Scheme+ for CHICKEN (conjunction.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (conjunction.rkt) for Guile.

(define-library (Scheme+ conjunction)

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
	&&)

  (begin



	

	(define (&& f . r)
	     
	   (cond ((null? r) f)
		 (f (apply && r))
		 (else #f)))
	



 ;  end library

  ) ; end begin
) ; end library
