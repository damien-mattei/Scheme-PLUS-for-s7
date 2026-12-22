;; Translated from Scheme+ for Gauche (square-and-cubic-root.sld) for s7.
;; Translated from Scheme+ for CHICKEN (square-and-cubic-root.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (square-and-cubic-root.rkt) for Guile.

(define-library (Scheme+ square-and-cubic-root)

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
	√
	∛)

  (begin




  


  ;; (√ 2)
  ;; 1.4142135623730951
  (define √ sqrt)

  ;; (∛ 7)
  ;; 1.912931182772389
  (define ∛ (lambda (x) (expt x (/ 1.0 3)))) ; s7 : (expt 27 1/3) is 3.0000000000000004

  ) ; end begin
) ; end library
