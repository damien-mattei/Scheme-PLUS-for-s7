;; Translated from Scheme+ for Gauche (syntax-case.sld) for s7.
;; Translated from Scheme+ for CHICKEN (syntax-case.scm) for MIT Scheme.
;; syntax-case.scm
;; CHICKEN Scheme version (CHICKEN 6) , written for Scheme+ for CHICKEN (not translated from Guile).
;;
;; A syntax-case for the transformers of Scheme+ : CHICKEN has no syntax-case (its macros are syntax-rules ,
;; er-macro-transformer and ir-macro-transformer). The macros of Scheme+ for Racket and Guile are written with
;; syntax-case ; with this library their code stays the same in CHICKEN :
;;
;;   (define-syntax m (syntax-case-transformer (lambda (stx) (syntax-case stx (literal ...) clause ...))))
;;
;; - syntax-case-transformer makes an ir-macro-transformer : the form is given as plain data , the identifiers of the user
;;   renamed by CHICKEN (a renamed symbol plays the part of a syntax object of Racket , strip-syntax the part of
;;   syntax->datum) ; the names added by the templates are renamed in the module of the macro (the hygiene) ;
;; - (syntax-case e (literal ...) (pattern [fender] expr ...) ...) : the patterns of R6RS (_ , ... , literals compared by
;;   their names , vectors) ;
;; - (syntax template) , (quasisyntax template) with unsyntax and unsyntax-splicing , (... ...) ; the translation writes
;;   #'t , #`t , #,e , #,@e as (syntax t) , (quasisyntax t) , (unsyntax e) , (unsyntax-splicing e) (the reader of CHICKEN
;;   does not know these abbreviations) ;
;; - (with-syntax ((pattern expr) ...) body ...) ;
;; - datum->syntax : the datum given to the user (inject) , free-identifier=? : the compare of the transformer ,
;;   identifier? , bound-identifier=? , generate-temporaries , syntax-violation.
;; The pattern variables are ordinary variables bound to the parts of the form ; syntax-case rewrites the templates of
;; its clauses (and of the syntax-case and with-syntax inside them) with the pattern variables (syntax-case-expander.scm).
;; The modules of Scheme+ import this library with import-for-syntax : it is used by their transformers.

;; Copyright 2026 Damien MATTEI

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


(define-library (Scheme+ syntax-case)

  (import
 (only (Scheme+ s7-names) er-macro-transformer)
	(scheme base)
	(scheme cxr)
	(only (Scheme+ s7-compat) syntax->datum)
	(Scheme+ syntax-case-expander)
	(only (Scheme+ s7-names)
	      gensym ir-macro-transformer strip-syntax))

  (export syntax-case-transformer
	  syntax-case syntax quasisyntax with-syntax
	  sc-dispatch sc-ref
	  current-inject current-compare
	  datum->syntax syntax->datum free-identifier=? bound-identifier=? identifier? generate-temporaries syntax-violation)

  (begin





;; the inject and the compare of the ir-macro-transformer being run
(define current-inject (make-parameter #f))
(define current-compare (make-parameter #f))

;; (syntax-case-transformer (lambda (stx) ...)) : the transformer of a define-syntax
(define-syntax syntax-case-transformer
  (er-macro-transformer
   (lambda (form r c)
     (let ((proc (cadr form)) (f (r 'form)) (i (r 'inject)) (k (r 'compare)))
       `(,(r 'ir-macro-transformer)
	 (,(r 'lambda) (,f ,i ,k)
	  (,(r 'parameterize) ((,(r 'current-inject) ,i) (,(r 'current-compare) ,k))
	   (,proc ,f))))))))

;; the name of a symbol (a renamed symbol too) , at run time of the transformers (syntax-case-expander gives the same at
;; the expansion of syntax-case)
(define (symbol-name x) (if (symbol? x) (strip-syntax x) x))

;; the pattern variables of a pattern (at run time of the transformer) , their names only
(define (pattern-names pat literals)
  (let walk ((p pat) (acc '()))
    (cond ((symbol? p)
	   (if (or (memq p '(_ ...)) (memq p literals)) acc (cons p acc)))
	  ((pair? p) (walk (cdr p) (walk (car p) acc)))
	  ((vector? p) (walk (vector->list p) acc))
	  (else acc))))

;; (sc-match pattern x literals) : the bindings (an alist name -> part of x) , or #f
(define (sc-match pat x literals)
  (let m ((pat pat) (x x) (b '()))
    (cond
     ((symbol? pat)
      (cond ((eq? pat '_) b)
	    ((memq pat literals) (and (symbol? x) (eq? (symbol-name x) pat) b))
	    (else (cons (cons pat x) b))))
     ((pair? pat)
      (if (and (pair? (cdr pat)) (eq? (cadr pat) '...))
	  ;; (p ... . rest) : the elements of x matched by p , then rest on the end of x
	  (let* ((rest (cddr pat))
		 (n-rest (let count ((r rest) (n 0)) (if (pair? r) (count (cdr r) (+ n 1)) n)))
		 (items (let collect ((x x) (acc '())) (if (pair? x) (collect (cdr x) (cons x acc)) (reverse acc))))
		 (n-items (length items)))
	    (and (>= n-items n-rest)
		 (let* ((n-head (- n-items n-rest))
			(tail (if (= n-head n-items)
				  (let last ((x x)) (if (pair? x) (last (cdr x)) x))
				  (list-ref items n-head)))
			(heads (let take ((x x) (k n-head)) (if (= k 0) '() (cons (car x) (take (cdr x) (- k 1))))))
			(matches (map (lambda (h) (m (car pat) h '())) heads)))
		   (and (not (memq #f matches))
			(let ((b2 (append (map (lambda (v) (cons v (map (lambda (mb) (cdr (assq v mb))) matches)))
					       (pattern-names (car pat) literals))
					  b)))
			  (m rest tail b2))))))
	  (and (pair? x)
	       (let ((b2 (m (car pat) (car x) b)))
		 (and b2 (m (cdr pat) (cdr x) b2))))))
     ((null? pat) (and (null? x) b))
     ((vector? pat) (and (vector? x) (m (vector->list pat) (vector->list x) b)))
     (else (and (equal? pat (strip-syntax x)) b)))))

(define (sc-ref b v) (cdr (assq v b)))

;; (sc-dispatch x clauses literals) : clauses is a list of (pattern . procedure) , the procedure receives the bindings
;; and gives a thunk (the body of the clause) , or #f (its fender is false)
(define (sc-dispatch x clauses literals)
  (let loop ((cs clauses))
    (if (null? cs)
	(syntax-violation #f "bad syntax" x)
	(let* ((b (sc-match (caar cs) x literals))
	       (thunk (and b ((cdar cs) b))))
	  (if thunk (thunk) (loop (cdr cs)))))))

;; (syntax-case e (literal ...) (pattern [fender] expr ...) ...)
(define-syntax syntax-case
  (er-macro-transformer
   (lambda (form r c)
     (let* ((x (r 'x))
	    (b (r 'b))
	    (literals (map name (caddr form))) ; name : of syntax-case-expander
	    (clauses
	     (map (lambda (clause)
		    (let* ((pat (car clause))
			   (env (pattern-vars pat literals))
			   (bindings (map (lambda (v) (list (car v) (list (r 'sc-ref) b (list (r 'quote) (car v))))) env))
			   (fender? (and (pair? (cdr clause)) (pair? (cddr clause))))
			   (body (map (lambda (e) (rewrite-templates e env r)) (if fender? (cddr clause) (cdr clause)))))
		      `(,(r 'cons) (,(r 'quote) ,pat)
			(,(r 'lambda) (,b)
			 (,(r 'let) ,bindings
			  ,(if fender?
			       `(,(r 'if) ,(rewrite-templates (cadr clause) env r) (,(r 'lambda) () ,@body) #f)
			       `(,(r 'lambda) () ,@body)))))))
		  (cdddr form))))
       `(,(r 'let) ((,x ,(cadr form)))
	 (,(r 'sc-dispatch) ,x (,(r 'list) ,@clauses) (,(r 'quote) ,literals)))))))

;; (with-syntax ((pattern expr) ...) body ...)
(define-syntax with-syntax
  (er-macro-transformer
   (lambda (form r c)
     (let ((bindings (cadr form)))
       `(,(r 'syntax-case) (,(r 'list) ,@(map cadr bindings)) ()
	 (,(map car bindings) (,(r 'let) () ,@(cddr form))))))))

;; a template out of syntax-case : no pattern variable
(define-syntax syntax
  (er-macro-transformer
   (lambda (form r c) (template-code (cadr form) '() r))))

(define-syntax quasisyntax
  (er-macro-transformer
   (lambda (form r c) (quasi-template-code (cadr form) '() r))))

;; the datum given to the user : inject (unhygienic , as datum->syntax with the context of the form)
(define (datum->syntax ctx d)
  (let ((inject (current-inject)))
    (if inject (inject d) d)))

(define (free-identifier=? a b)
  (let ((compare (current-compare)))
    (if compare (compare a b) (eq? (symbol-name a) (symbol-name b)))))

(define (bound-identifier=? a b) (eq? a b))

(define (identifier? x) (symbol? x))

(define (generate-temporaries lst) (map (lambda (x) (gensym 'tmp)) (if (list? lst) lst (list lst))))

(define (syntax-violation who message form . subform)
  (error (string-append (if who (string-append (symbol->string (symbol-name who)) ": ") "") message) (strip-syntax form)))

  ) ; end begin
) ; end library
