;; Translated from Scheme+ for Gauche (recursive-apply.sld) for s7.
;; Translated from Scheme+ for CHICKEN (recursive-apply.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (recursive-apply.rkt) for Guile.

(define-library (Scheme+ recursive-apply)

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
	recursive-apply)

  (begin




	

	;;(require Scheme+/atom)


	(define (recursive-apply L)

	  (cond ((not (list? L)) L) ;;((atom? L) L)
		;; now should be a list
		((null? L) L)
		((procedure? (car L)) ; something to evaluate
		 (apply (car L)
			(map recursive-apply (cdr L))))
		(else L))) ; a simple list of data
	



 ;  end library

  ) ; end begin
) ; end library
