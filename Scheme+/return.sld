;; Translated from Scheme+ for Gauche (return.sld) for s7.
;; Translated from Scheme+ for CHICKEN (return.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (return.rkt) for Guile.

(define-library (Scheme+ return)

  (import
	(scheme base)
	(scheme write)
	(Scheme+ s7-compat)
	(only (s7 base) define-syntax-parameter syntax-parameterize))

  (export
	return
	return-rec
	return-to return-rec-to ; used by def , def-function , lambda+
	uses-symbol? ; used by def , def-function , lambda+ and for-next-step at expansion time
	escape-syntax)

  (begin



(define err-string "can only be used inside def or lambda+")

;; return and return-rec are syntax parameters , as in Racket and Guile (define-syntax-parameter and syntax-parameterize of
;; expander/) : def and lambda+ give them another transformer while their body is expanded , the return written in the template of
;; another macro used in the body is seen too. Out of def and lambda+ they are errors , when they are run (as in Racket and Guile).

(define-syntax-parameter return-rec
  (syntax-rules () ((_ . vs) (error "return-rec: can only be used inside def")))) ; def+ and rec+ are deprecated

(define-syntax-parameter return
  (syntax-rules () ((_ . vs) (error (string-append "return: " err-string)))))

;; (return-to k body ...) : the body , where (return v ...) calls the continuation k
(define-syntax return-to
  (syntax-rules ()
    ((_ k body ...)
     (syntax-parameterize ((return (syntax-rules () ((x) (k (if #f #f))) ((x . vs) (k . vs)))))
       body ...))))
(define-syntax return-rec-to
  (syntax-rules ()
    ((_ k body ...)
     (syntax-parameterize ((return-rec (syntax-rules () ((x) (k (if #f #f))) ((x . vs) (k . vs)))))
       body ...))))

;; (escape-syntax name k) , at expansion time : the binding of let-syntax that makes (name v ...) the call of the
;; continuation k , and (name) its call with an unspecified value. The
;; name is a macro , as the return of Racket and Guile (a syntax parameter).
(define (escape-syntax name k)
  `(,name (syntax-rules ()
	    ((x) (,k (if #f #f)))
	    ((x v) (,k v))
	    ((x . vs) (,k . vs)))))

;; is the symbol sym in the datum d (the body of a def , with the names of the identifiers : strip-syntax) ?
(define (uses-symbol? sym d)
  (cond ((eq? d sym) #t)
	((pair? d) (or (uses-symbol? sym (car d))
		       (uses-symbol? sym (cdr d))))
	((vector? d) (uses-symbol? sym (vector->list d)))
	(else #f)))

  ) ; end begin
) ; end library
