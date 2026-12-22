;; Translated from Scheme+ for Gauche (syntax-case-expander.sld) for s7.
;; Translated from Scheme+ for CHICKEN (syntax-case-expander.scm) for MIT Scheme.
;; syntax-case-expander.scm
;; CHICKEN Scheme version (CHICKEN 6) , written for Scheme+ for CHICKEN (not translated from Guile).
;; The procedures used at the expansion of the macros of (Scheme+ syntax-case) : the pattern variables of a pattern , and
;; the code that builds a template (syntax , quasisyntax) from the pattern variables. They run at expansion time of the
;; transformers of Scheme+ (meta level 2) : (Scheme+ syntax-case) imports them with import-for-syntax.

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


(define-library (Scheme+ syntax-case-expander)

  (import
	(scheme base)
	(scheme cxr)
	(only (Scheme+ s7-names)
	      strip-syntax))

  (export pattern-vars
	  name ; the name of a symbol , renamed or not
	  template-code
	  quasi-template-code
	  rewrite-templates)

  (begin



;; (list* a b ... rest) : the list of a b ... before rest
(define (list* x . r) (if (null? r) x (cons x (apply list* r))))

;; the name of a symbol (a renamed symbol too)
(define (name x) (and (symbol? x) (strip-syntax x)))

(define (ellipsis? x) (eq? (name x) '...))

;; the pattern variables of a pattern : an alist (name . depth) , depth : the number of ellipses above the variable ;
;; _ , ... and the literals are not variables
(define (pattern-vars pat literals)
  (let walk ((p pat) (depth 0) (acc '()))
    (cond ((symbol? p)
	   (if (or (eq? (name p) '_) (ellipsis? p) (memq (name p) literals))
	       acc
	       (cons (cons p depth) acc)))
	  ((pair? p)
	   (if (and (pair? (cdr p)) (ellipsis? (cadr p)))
	       (walk (cddr p) depth (walk (car p) (+ depth 1) acc))
	       (walk (cdr p) depth (walk (car p) depth acc))))
	  ((vector? p) (walk (vector->list p) depth acc))
	  (else acc))))

;; the variables of env (an alist (name . depth)) used in the template t , with a depth >= 1
(define (vars-in t env)
  (let walk ((t t) (acc '()))
    (cond ((symbol? t)
	   (let ((v (assq t env)))
	     (if (and v (>= (cdr v) 1) (not (memq t acc))) (cons t acc) acc)))
	  ((pair? t) (walk (cdr t) (walk (car t) acc)))
	  ((vector? t) (walk (vector->list t) acc))
	  (else acc))))

;; does the template t use a pattern variable ?
(define (uses-vars? t env)
  (cond ((symbol? t) (and (assq t env) #t))
	((pair? t) (or (uses-vars? (car t) env) (uses-vars? (cdr t) env)))
	((vector? t) (uses-vars? (vector->list t) env))
	(else #f)))

;; the count of ellipses after the first element of the list t , and the rest of the list after them
(define (count-ellipses t)
  (let loop ((r (cdr t)) (k 0))
    (if (and (pair? r) (ellipsis? (car r)))
	(loop (cdr r) (+ k 1))
	(values k r))))

;; the code (an expression) that builds the template t ; env : the pattern variables (name . depth) ; r : the rename of
;; the macro (the names of the code : quote , cons , map ...) ; quasi? : quasisyntax , (unsyntax e) and
;; (unsyntax-splicing e) are the expressions e
(define (template-code t env r)
  (gen t env r #f #t))

(define (quasi-template-code t env r)
  (gen t env r #t #t))

(define (gen t env r quasi? ellipsis-on?)
  (define (quoted x) (list (r 'quote) x))
  (cond
   ((symbol? t)
    (let ((v (assq t env)))
      (cond ((not v) (quoted t))
	    ((= (cdr v) 0) t)
	    (else (error "syntax: pattern variable used without its ellipsis" t)))))
   ((pair? t)
    (cond
     ;; (... ...) : the symbol ... ; (... t) : t without ellipses
     ((and ellipsis-on? (ellipsis? (car t)) (pair? (cdr t)) (null? (cddr t)))
      (gen (cadr t) env r quasi? #f))
     ;; quasisyntax : (unsyntax e) , and (unsyntax-splicing e) at the head of a list
     ((and quasi? (memq (name (car t)) '(unsyntax)) (pair? (cdr t)) (null? (cddr t)))
      (rewrite-templates (cadr t) env r))
     ((and quasi? (pair? (car t)) (eq? (name (caar t)) 'unsyntax-splicing) (pair? (cdar t)))
      (list (r 'append) (rewrite-templates (cadar t) env r) (gen (cdr t) env r quasi? ellipsis-on?)))
     ;; (sub ... ... . rest)
     ((and ellipsis-on? (pair? (cdr t)) (ellipsis? (cadr t)))
      (let-values (((k rest) (count-ellipses t)))
	(let ((sub-code (gen-ellipsis (car t) k env r quasi?)))
	  (if (null? rest)
	      sub-code
	      (list (r 'append) sub-code (gen rest env r quasi? ellipsis-on?))))))
     ((not (or quasi? (uses-vars? t env))) (quoted (if ellipsis-on? (unescape t) t)))
     (else (list (r 'cons) (gen (car t) env r quasi? ellipsis-on?) (gen (cdr t) env r quasi? ellipsis-on?)))))
   ((vector? t)
    (if (or quasi? (uses-vars? t env))
	(list (r 'list->vector) (gen (vector->list t) env r quasi? ellipsis-on?))
	(quoted (if ellipsis-on? (unescape t) t))))
   (else (quoted t))))

;; a template without pattern variable : (... t) is t (an escaped ellipsis : (... ...) is ...)
(define (unescape t)
  (cond ((and (pair? t) (ellipsis? (car t)) (pair? (cdr t)) (null? (cddr t))) (cadr t))
	((pair? t) (cons (unescape (car t)) (unescape (cdr t))))
	((vector? t) (list->vector (unescape (vector->list t))))
	(else t)))

;; the list of the elements of (sub ... [... ...]) , k ellipses
(define (gen-ellipsis sub k env r quasi?)
  (let ((vs (vars-in sub env)))
    (when (null? vs) (error "syntax: no pattern variable before an ellipsis" sub))
    (let ((env-1 (map (lambda (v) (if (memq (car v) vs) (cons (car v) (- (cdr v) 1)) v)) env)))
      (cond ((and (= k 1) (symbol? sub)) sub) ; (v ...) : the list of v itself
	    ((= k 1)
	     (cons (r 'map) (cons (list (r 'lambda) vs (gen sub env-1 r quasi? #t)) vs)))
	    (else
	     (list (r 'apply) (r 'append)
		   (cons (r 'map) (cons (list (r 'lambda) vs (gen-ellipsis sub (- k 1) env-1 r quasi?)) vs))))))))

;; the code e where each (syntax t) and (quasisyntax t) is replaced by the code that builds t , with the pattern
;; variables env ; the clauses of a syntax-case and the bindings of a with-syntax inside e add their pattern variables
;; (a later expansion of these inner forms finds no more template) ; the quoted data are kept
(define (rewrite-templates e env r)
  (define (head-is? x sym) (and (pair? x) (eq? (name (car x)) sym)))
  (cond
   ((not (pair? e)) e)
   ((head-is? e 'quote) e)
   ((and (head-is? e 'syntax) (pair? (cdr e)) (null? (cddr e))) (template-code (cadr e) env r))
   ((and (head-is? e 'quasisyntax) (pair? (cdr e)) (null? (cddr e))) (quasi-template-code (cadr e) env r))
   ;; (syntax-case expr (literal ...) clause ...)
   ((and (head-is? e 'syntax-case) (pair? (cdr e)) (pair? (cddr e)))
    (let ((literals (map name (caddr e))))
      (list* (car e) (rewrite-templates (cadr e) env r) (caddr e)
	     (map (lambda (clause)
		    (let ((env+ (append (pattern-vars (car clause) literals) env)))
		      (cons (car clause) (map (lambda (x) (rewrite-templates x env+ r)) (cdr clause)))))
		  (cdddr e)))))
   ;; (with-syntax ((pattern expr) ...) body ...)
   ((and (head-is? e 'with-syntax) (pair? (cdr e)) (list? (cadr e)))
    (let ((env+ (append (apply append (map (lambda (b) (pattern-vars (car b) '())) (cadr e))) env)))
      (list* (car e)
	     (map (lambda (b) (list (car b) (rewrite-templates (cadr b) env r))) (cadr e))
	     (map (lambda (x) (rewrite-templates x env+ r)) (cddr e)))))
   (else
    (let loop ((x e)) ; a list , maybe improper
      (cond ((pair? x) (cons (rewrite-templates (car x) env r) (loop (cdr x))))
	    (else x))))))

  ) ; end begin
) ; end library
