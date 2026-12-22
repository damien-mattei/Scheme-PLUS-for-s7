;; Translated from Scheme+ for Gauche (def-function.sld) for s7.
;; Translated from Scheme+ for CHICKEN (def-function.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (def-function.rkt) for Guile.


;; This file is part of Scheme+

;; Copyright 2021-2025 Damien MATTEI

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



;; for internal use only , see def for the extern use

(define-library (Scheme+ def-function)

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
	(Scheme+ return)
	(only (Scheme+ return) return-to return-rec-to)
	(only (Scheme+ s7-names)
	      ir-macro-transformer))

  (export
	def
	return
	return-rec)

  (begin




	
	
	
	  




;; Welcome to DrRacket, version 8.14 [cs].
;; Language: racket, with debugging; memory limit: 8192 MB.
;; > (require Scheme+/def-function)
;; > (def (foo) (display "hello") (newline) (return) (display "world") (newline))
;; > (foo)
;; hello
;; > (return)
;; return: can only be used inside def


;; scheme@(guile-user)> (def (foo) (when #t (return "hello") "bye"))
;; scheme@(guile-user)> (foo)
;;  "hello"

;; (def x)

;;(define return '()) ;; for debug of Typed Racket


;;(def (foo) (return 1 2 3))

;; (foo)
;; 1
;; 2
;; 3

;; list of the arguments from the formals of a procedure
;; (formals->list (a b)) -> (cons a (cons b '()))
;; (formals->list (a b . L)) -> (cons a (cons b L))
;; (formals->list L) -> L
(define-syntax formals->list

  (syntax-rules ()

    ((_ ()) '())
    ((_ (a . rest)) (cons a (formals->list rest)))
    ((_ r) r)))


;; escape-syntax (of (Scheme+ return)) runs at expansion time


;; def with return and return-rec , without the infix of def (see def.scm) ; the body always in a call/cc , as in Guile
;; return is the continuation of the call , return-rec the one of the first call of a recursive procedure
(define-syntax def
  (ir-macro-transformer
   (lambda (form inject compare)
     (let ((args (cdr form)))
       (cond
	;; (def (var1 ...)) : the variables defined to '()
	((and (pair? args) (pair? (car args)) (null? (cdr args)))
	 `(begin ,@(map (lambda (v) `(define ,v '())) (car args))))
	;; (def (name . formals) body ...)
	((and (pair? args) (pair? (car args)))
	 (let* ((head (car args))
		(name (car head))
		(formals (cdr head))
		(body (cdr args)))
	   `(define ,head
	      (call-with-exit
	       (lambda (ret-rec-id)
		 (return-rec-to ret-rec-id
		   (apply (letrec ((,name (lambda ,formals
					    (call-with-exit (lambda (ret-id) (return-to ret-id ,@body))))))
			    ,name)
			  (formals->list ,formals))))))))
	((and (pair? args) (null? (cdr args))) `(define ,(car args) '()))
	;; (def var expr)
	((and (pair? args) (pair? (cdr args)) (null? (cddr args))) `(define ,(car args) ,(cadr args)))
	(else '(error "Bad def form")))))))

 ; end module

  ) ; end begin
) ; end library
