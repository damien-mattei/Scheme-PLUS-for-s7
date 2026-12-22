;; rackunit.sld

;; Translated from (tests rackunit) of Scheme+ for MIT Scheme for s7.

;; The checks of Racket (rackunit) used by the tests of Scheme+ , for s7. The checks are
;; counted here , each failed check is printed with its form , the expected
;; value and the actual one , and (tests-report name) prints the counts and exits with the number of failures as status
;; (0 : all passed).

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


(define-library (tests rackunit)

  (import (scheme base)
	  (scheme write)
	  (only (scheme read) read)
	  (only (scheme file) file-exists? call-with-input-file)
	  (only (scheme cxr) caddr)
	  (only (scheme inexact) nan?)
	  (only (scheme process-context) exit)
	  (only (s7 base) er-macro-transformer)
	  (rename (only (Scheme+ s7-names) record? record-type-descriptor record-type-field-names record-accessor)
		  (record-type-descriptor record-rtd) (record-type-field-names rtd-field-names) (record-accessor rtd-accessor))
	  (only (Scheme+ s7-names) condition? condition/report-string void handle-exceptions string-contains)
	  (only (Scheme+ s7-compat) foldl displayln void?))

  (export check-equal? check-not-equal? check-eq? check-eqv? check-true check-false check-not-false check-pred
	  check-= check-exn check-not-exn
	  exn:fail? exn:fail:contract? exn:fail:syntax? exn:fail:contract:divide-by-zero?
	  struct displayln void void? sqr build-vector foldl
	  check-result tests-report)

  (begin

(define passes 0)
(define fails 0)
(define knowns 0) ; the failed checks that are known differences of s7 (s7-differences.scm)

;; the known differences of s7 , (reason form expected actual) , read in s7-differences.scm of the current directory , put there by
;; run-tests.sh (form , expected and actual are the texts written by write) ; none when the file is not there
(define known-differences
  (if (file-exists? "s7-differences.scm")
      (call-with-input-file "s7-differences.scm"
	(lambda (port)
	  (let loop ((acc '()))
	    (let ((d (read port)))
	      (if (eof-object? d) (reverse acc) (loop (cons (cdr d) acc)))))))
      '()))

;; the text written by write
(define (written x) (let ((port (open-output-string))) (write x port) (get-output-string port)))

;; (check-result ok? form expected actual) : count the check , print it when it failed
(define (check-result ok? form expected actual)
  (cond (ok? (set! passes (+ passes 1)))
	((member (map written (list form expected actual)) known-differences)
	 (set! knowns (+ knowns 1)))
	(else
	 (set! fails (+ fails 1))
	 (display "FAIL : ") (write form) (newline)
	 (display "     expected : ") (write expected) (newline)
	 (display "     actual   : ") (write actual) (newline))))

;; the counts of the checks , and the exit with the number of failures as status
(define (tests-report name)
  (display name) (display " : ") (display passes) (display " checks passed , ") (display fails) (display " failed")
  (when (> knowns 0)
    (display " , ") (display knowns) (display " known differences of s7 (tests/s7-differences.scm)"))
  (newline)
  (exit (min fails 255)))

;; the equality of check-equal? : equal? , except that a NaN is equal to a NaN , and that two records are equal when their
;; fields are equal (equal? of s7 : when they are the same record) , as in Racket (#:transparent) and Guile
(define (same? a b)
  (cond ((and (pair? a) (pair? b)) (and (same? (car a) (car b)) (same? (cdr a) (cdr b))))
	((and (vector? a) (vector? b))
	 (and (= (vector-length a) (vector-length b))
	      (let loop ((i 0))
		(or (= i (vector-length a))
		    (and (same? (vector-ref a i) (vector-ref b i)) (loop (+ i 1)))))))
	((and (record? a) (record? b)) ; the same type , the same fields
	 (and (eq? (record-rtd a) (record-rtd b))
	      (let loop ((fields (rtd-field-names (record-rtd a))))
		(or (null? fields)
		    (and (same? ((rtd-accessor (record-rtd a) (car fields)) a) ((rtd-accessor (record-rtd b) (car fields)) b))
			 (loop (cdr fields)))))))
	((and (real? a) (real? b) (inexact? a) (inexact? b) (nan? a) (nan? b)) #t)
	(else (equal? a b))))

;; an error in the expression of a check is a failed check (as in SRFI 64)
(define-syntax checked-value
  (syntax-rules ()
    ((_ expr) (handle-exceptions e (list 'error (condition->message e)) expr))))

(define (condition->message e) ; without the call that s7 adds to the message : (/ 2 -0.0) , (/ 2.0 -0.0) with the annotation
  (if (condition? e)
      (let* ((text (condition/report-string e)) (i (string-contains text ", (")))
	(if i (substring text 0 i) text))
      e))

(define-syntax check-equal?
  (syntax-rules ()
    ((_ actual expected . message)
     (let ((a (checked-value actual)) (x (checked-value expected))) ; s7 : an error in both , (/ 2 -0.0) , is the same result
       (check-result (same? a x) 'actual x a)))))

(define-syntax check-not-equal?
  (syntax-rules ()
    ((_ actual expected . message)
     (let ((a (checked-value actual)) (x expected))
       (check-result (not (same? a x)) 'actual (list 'not x) a)))))

(define-syntax check-eq?
  (syntax-rules ()
    ((_ actual expected . message)
     (let ((a (checked-value actual)) (x expected))
       (check-result (eq? a x) 'actual x a)))))

(define-syntax check-eqv?
  (syntax-rules ()
    ((_ actual expected . message)
     (let ((a (checked-value actual)) (x expected))
       (check-result (eqv? a x) 'actual x a)))))

(define-syntax check-true
  (syntax-rules ()
    ((_ expr . message) (let ((a (checked-value expr))) (check-result (eq? a #t) 'expr #t a)))))

(define-syntax check-false
  (syntax-rules ()
    ((_ expr . message) (let ((a (checked-value expr))) (check-result (eq? a #f) 'expr #f a)))))

(define-syntax check-not-false
  (syntax-rules ()
    ((_ expr . message) (let ((a (checked-value expr))) (check-result (and a (not (and (pair? a) (eq? (car a) 'error)))) 'expr 'true a)))))

(define-syntax check-pred
  (syntax-rules ()
    ((_ pred expr . message) (let ((a (checked-value expr))) (check-result (pred a) '(pred expr) 'true a)))))

(define-syntax check-=
  (syntax-rules ()
    ((_ actual expected epsilon . message)
     (let ((a (checked-value actual)) (x expected))
       (check-result (and (number? a) (<= (abs (- a x)) epsilon)) 'actual x a)))))

(define-syntax check-exn
  (syntax-rules ()
    ((_ predicate thunk . message)
     (check-result (handle-exceptions e #t (begin (thunk) #f)) '(thunk) 'an-error 'no-error))))

(define-syntax check-not-exn
  (syntax-rules ()
    ((_ thunk . message)
     (check-result (handle-exceptions e #f (begin (thunk) #t)) '(thunk) 'no-error 'an-error))))

(define (exn:fail? e) #t)
(define (exn:fail:contract? e) #t)
(define (exn:fail:syntax? e) #t)
(define (exn:fail:contract:divide-by-zero? e) #t)

;; (struct name (field ...) option ...) of Racket : a record type <name> , the constructor name , the predicate name? and
;; the accessors name-field ; the options (#:transparent) are ignored
(define-syntax struct
  (er-macro-transformer
   (lambda (form r c)
     (let* ((name (cadr form))
	    (fields (caddr form))
	    (n (symbol->string name))
	    (make-id (lambda (str) (string->symbol str))))
       `(,(r 'define-record-type) ,(make-id (string-append "<" n ">"))
	 (,name ,@fields)
	 ,(make-id (string-append n "?"))
	 ,@(map (lambda (f) (list f (make-id (string-append n "-" (symbol->string f))))) fields))))))

(define (sqr x) (* x x))

(define (build-vector n f)
  (let ((v (make-vector n)))
    (do ((i 0 (+ i 1))) ((= i n) v)
      (vector-set! v i (f i)))))

  ) ; end begin
) ; end library
