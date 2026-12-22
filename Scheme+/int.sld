;; Translated from Scheme+ for Gauche (int.sld) for s7.
;; Translated from Scheme+ for CHICKEN (int.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (int.rkt) for Guile.

(define-library (Scheme+ int)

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
	int)

  (begin




  


;; (int -3.7)
;; -3
(define (int x)
  (inexact->exact (truncate x)))

  ) ; end begin
) ; end library
