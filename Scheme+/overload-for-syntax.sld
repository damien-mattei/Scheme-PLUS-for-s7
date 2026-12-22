;; Translated from Scheme+ for Gauche (overload-for-syntax.sld) for s7.
;; Translated from Scheme+ for CHICKEN (overload.scm) for MIT Scheme.
;; The procedures used by the macros of (Scheme+ overload) at expansion time.

(define-library (Scheme+ overload-for-syntax)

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
	(Scheme+ syntax-case)
	(only (srfi 1)
	      every)
	(only (s7 base) ; the tables of the expander
	      x:current x:find-library x:imported x:identifier-of x:library-exports)
	(only (Scheme+ s7-names)
	      exact-integer? make-key-weak-eqv-hash-table hash-table-set! hash-table-ref/default))

  (export
	already-overloaded? current-expression definition-expansion exported-binding find-library
	imported-binding imported-value module-name? note-overloaded! operator-overload-kind overload-expansion)

  (begin

  ;; the library or the program being expanded : its table of names
  (define (current-senv) x:current)

  ;; the operators already overloaded by a library or a program : their next overloads add to the same overloaded procedure
  (define overloaded-in-modules (make-key-weak-eqv-hash-table)) ; module -> list of names

  (define (note-overloaded! id)
    (let ((senv (current-senv)))
      (hash-table-set! overloaded-in-modules senv
		       (cons (syntax->datum id) (hash-table-ref/default overloaded-in-modules senv '())))))

  (define (already-overloaded? id)
    (and (memq (syntax->datum id) (hash-table-ref/default overloaded-in-modules (current-senv) '())) #t))

  ;; the module of a library name ((scheme base) -> scheme.base , (srfi 1) -> srfi.1) , if it is loaded , or #f
  (define (find-library d) (and (pair? d) (x:find-library d)))
  (define (value-binding? m) (and (vector? m) (eq? (vector-ref m 0) 'var)))

  (define (module-name? stx)
    (let ((d (syntax->datum stx)))
      (and (pair? d)
	   (list? d)
	   (every (lambda (x) (or (symbol? x) (exact-integer? x))) d)
	   (find-library d)
	   #t)))

  ;; is the value sym exported by the library named d ?
  ;; the variable sym exported by the library d , the variable sym imported : an identifier with this meaning , or #f
  (define (exported-binding d sym)
    (let* ((l (find-library d)) (e (and l (assq sym (x:library-exports l)))))
      (and e (value-binding? (cdr e)) (x:identifier-of sym (cdr e)))))
  (define (imported-binding sym)
    (let ((m (x:imported sym (current-senv)))) (and m (x:identifier-of sym m))))
  (define imported-value imported-binding)

  (define (current-expression proc-stx module-stx)
    (define sym (syntax->datum proc-stx))
    (cond ((already-overloaded? proc-stx) proc-stx) ; the next overloads add to the overloaded procedure of the module
	  (module-stx (or (exported-binding (syntax->datum module-stx) sym) (syntax-violation 'overload "no such value in the library" module-stx proc-stx)))
	  ((imported-binding sym))
	  (else (syntax #f))))

  ;; (define proc (overload-add! <current> 'proc kind overload-kind funct (list pred ...)))
  (define (overload-expansion stx proc-stx module-stx kind overload-kind funct-stx preds-stx)
    (syntax-case preds-stx ()
      ((pred ...) #t)
      (_ (syntax-violation 'overload "expected a list of predicates" stx preds-stx)))
    (let ((current (current-expression proc-stx module-stx)))
      (note-overloaded! proc-stx)
      (with-syntax ((proc proc-stx) (current current) (kind (datum->syntax proc-stx kind))
		    (overload-kind (datum->syntax proc-stx overload-kind))
		    (funct funct-stx) ((pred ...) preds-stx))
	(syntax (define proc (overload-add! current 'proc 'kind 'overload-kind funct (list pred ...)))))))

  ;; the kind of an overload of an operator from its predicates : 1 predicate n-ary , 2 predicates binary
  (define (operator-overload-kind stx preds-stx)
    (syntax-case preds-stx ()
      ((pred) 'n-ary)
      ((pred1 pred2) 'exact)
      (_ (syntax-violation 'overload-operator
			   "expected 1 predicate (n-ary overload : all arguments of that type) or 2 predicates (binary overload)"
			   stx preds-stx))))

  ;; (define proc <the overloaded procedure , without overload yet>) : the first step of the old macros
  (define (definition-expansion proc-stx module-stx kind)
    (let ((current (current-expression proc-stx module-stx)))
      (note-overloaded! proc-stx)
      (with-syntax ((proc proc-stx) (current current) (kind (datum->syntax proc-stx kind)))
	(syntax (define proc (overloaded-procedure-of current 'proc 'kind))))))

  ) ; end begin
) ; end library
