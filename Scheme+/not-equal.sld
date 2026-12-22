;; Translated from Scheme+ for Gauche (not-equal.sld) for s7.
;; Translated from Scheme+ for CHICKEN (not-equal.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (not-equal.rkt) for Guile.



(define-library (Scheme+ not-equal)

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
	(Scheme+ s7-compat)
	(only (Scheme+ s7-names)
	      fx=))

  (export
	<>
	≠
	fx≠
	fl≠)

  (begin




   ; or flonums

  


;; not equal operator for numbers

;; scheme@(guile-user)> (<> 1 2)
;; #t
;; scheme@(guile-user)> {1 <> 2}
;; #t
;; scheme@(guile-user)> {1 <> 1}
;; #f


(define (<> x y)
  (not (= x y)))

(define (≠ x y)
  (not (= x y)))

;; specialized versions of ≠ (and <>) for fixnums and flonums
(define (fx≠ x y)
  (not (fx= x y)))

(define (fl≠ x y)
  (not (fl= x y)))





 ; end library

  ) ; end begin
) ; end library
