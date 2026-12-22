;; test-return+.scm

;; s7 version : translated from the tests of Scheme+ for Gauche.

;; return and return-rec written in the template of another macro used in the body of def or lambda+ : as in Racket
;; and Guile (syntax parameters) , they return from the innermost def or lambda+ being called. s7 has no
;; syntax parameters : def and lambda+ put their continuation in the parameters current-return and current-return-rec of
;; (Scheme+ return) , that the global return and return-rec call (Scheme+/return.sld).
;; The call/cc of def is made only when return (or return-rec) is written in its body , as in Racket and Guile : a
;; return that comes only from a template is then an error , in Racket and Guile too.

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

(define-syntax return-if-big
  (syntax-rules () ((_ x) (when {x > 10} (return 'big)))))

(define-syntax return-rec-if-zero
  (syntax-rules () ((_ x) (when {x = 0} (return-rec 'zero)))))

;; def : the return of the template , and the one of the body
(def (g x)
  (return-if-big x)
  (when {x < 0} (return 'negative))
  'small)
(check-equal? (list (g 5) (g 50) (g -1)) '(small big negative))

;; lambda+
(define (h x)
  ((lambda+ (y) (return-if-big y) (when {y < 0} (return 'negative)) 'small) x))
(check-equal? (list (h 5) (h 50) (h -1)) '(small big negative))

;; nested def : the return of the template returns from the inner def
(def (k x)
  (def (inner y) (return-if-big y) (when {y < 0} (return 'neg-inner)) 'small-inner)
  (when {x < -100} (return 'very-negative))
  (list (inner x) 'outer))
(check-equal? (list (k 5) (k 50) (k -500)) '((small-inner outer) (big outer) very-negative))

;; return-rec of a template , with return-rec in the body : returns from the first call of the recursive procedure
(def (r n)
  (return-rec-if-zero n)
  (when {n < 0} (return-rec 'neg))
  (r {n - 1}))
(check-equal? (list (r 3) (r -2)) '(zero neg))

;; the return of a template only , without return in the body : no call/cc , an error (as in Racket and Guile)
(def (f x)
  (return-if-big x)
  'small)
(check-equal? (f 5) 'small)
(check-exn exn:fail? (lambda () (f 50)))

;; return out of def and lambda+ : an error
(check-exn exn:fail? (lambda () (return 1)))

(displayln "test-return+ : done")

(tests-report "test-return")
