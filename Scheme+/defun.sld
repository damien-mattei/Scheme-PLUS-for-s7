;; Translated from Scheme+ for Gauche (defun.sld) for s7.
;; Translated from Scheme+ for CHICKEN (defun.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (defun.rkt) for Guile.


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



;; defun : the old name of def , a procedure with return (not return-rec) ; the body always in a call/cc , as in Guile.
;; CHICKEN : without the infix form (defun s 3 ² + 2 * 3 * 5 + 5 ²) , deprecated since Scheme+ 18.0 : write
;; (defun s {3 ² + 2 * 3 * 5 + 5 ²}) (the curly brackets are converted by the parser).

(define-library (Scheme+ defun)

  (import
	(scheme base)
	(scheme write)
	(Scheme+ s7-compat)
	(Scheme+ return)
	(only (Scheme+ return) return-to)
	(only (Scheme+ s7-names)
	      ir-macro-transformer))

  (export
	defun
	return
	return-rec)

  (begin



;; > (defun (foo) (display "hello") (newline) (return) (display "world") (newline))
;; > (foo)
;; hello
;; > (defun (foo) (when #t (return "hello") "bye"))
;; > (foo)
;; "hello"
;; > (defun (foo a . L) (when #t (return (cons a L))))
;; > (foo 1 2 3)
;; (1 2 3)

;; list of the arguments from the formals of a procedure
;; (formals->list (a b)) -> (cons a (cons b '()))
;; (formals->list (a b . L)) -> (cons a (cons b L))
;; (formals->list L) -> L
(define-syntax formals->list
  (syntax-rules ()
    ((_ ()) '())
    ((_ (a . rest)) (cons a (formals->list rest)))
    ((_ r) r)))


(define-syntax defun
  (ir-macro-transformer
   (lambda (form inject compare)
     (let ((args (cdr form)))
       (cond
	;; (defun (var1 ...)) : the variables defined to '()
	((and (pair? args) (pair? (car args)) (null? (cdr args)))
	 `(begin ,@(map (lambda (v) `(define ,v '())) (car args))))
	;; (defun (name . formals) body ...) : return is the continuation of the call
	((and (pair? args) (pair? (car args)))
	 (let* ((head (car args))
		(name (car head))
		(formals (cdr head))
		(body (cdr args)))
	   `(define ,head
	      (apply (letrec ((,name (lambda ,formals
				       (call-with-exit (lambda (ret-id) (return-to ret-id ,@body))))))
		       ,name)
		     (formals->list ,formals)))))
	;; (defun var)
	((and (pair? args) (null? (cdr args))) `(define ,(car args) '()))
	;; (defun var expr) , expr can be written in curly brackets : (defun s {3 ² + 5 ²})
	((and (pair? args) (pair? (cdr args)) (null? (cddr args))) `(define ,(car args) ,(cadr args)))
	;; the infix form without curly brackets is deprecated , not ported
	((pair? args) '(error "defun : the infix form (defun var expr ...) is deprecated , write (defun var {expr ...})"))
	(else '(error "Bad defun form")))))))

  ) ; end begin
) ; end library
