;; test-defun+.scm

;; s7 version : translated from the tests of Scheme+ for Gauche.

;; defun , the old name of def : a procedure whose body is always in a call/cc , with return (Scheme+/defun.scm). Its
;; infix form without curly brackets , (defun s 3 ² + 5 ²) , deprecated since Scheme+ 18.0 , is not ported : an error.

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

(import (scheme base)
	(scheme case-lambda)
	(scheme char)
	(scheme cxr)
	(scheme inexact)
	(scheme write)
	(Scheme+)
	(tests rackunit))

;; return leaves the procedure
(defun (bar) (when #t (return "hello")) "bye")
(check-equal? (bar) "hello")

;; without return : the value of the last expression
(defun (fact n) (if {n < 2} 1 {n * (fact {n - 1})}))
(check-equal? (fact 10) 3628800)

;; return from a loop
(defun (find-first v x)
  (for-each-in (i (in-range (vector-length v)))
     (when {v[i] = x} (return i)))
  #f)
(check-equal? (list (find-first #(5 6 7) 6) (find-first #(5 6 7) 9)) '(1 #f))

;; a variadic procedure
(defun (baz a . L) (when #t (return (cons a L))))
(check-equal? (baz 1 2 3) '(1 2 3))

;; several values
(defun (several) (return 1 2 3))
(check-equal? (call-with-values several list) '(1 2 3))

;; a variable : its value written in curly brackets , or none ('())
(defun s {3 ² + 2 * 3 * 5 + 5 ²})
(check-equal? s 64)
(defun (x y z))
(check-equal? (list x y z) '(() () ()))
(defun w)
(check-equal? w '())

;; the deprecated infix form without curly brackets : an error
(check-exn exn:fail? (lambda () (defun t 3 + 4)))

(displayln "test-defun+ : done")

(tests-report "test-defun")
