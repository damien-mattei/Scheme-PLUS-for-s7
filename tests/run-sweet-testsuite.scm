;; run-sweet-testsuite.scm

;; The test suite of the sweet-expression reader of the "Readable Lisp S-expressions Project" (sweet-testsuite.txt , next
;; to this file) run on the reader of SRFI 110 of Scheme+ for s7 (SRFI-110/kernel.sld) : each test is the expected
;; S-expression (read by the read of s7) followed by its sweet-expression (read by sweet-read). Run twice : in the
;; strict SRFI 105 mode (as the original reader : all the tests must pass) and in the mode of Scheme+ (the curly
;; brackets are infix with precedence : differences expected , the same tests as in Scheme+ for Guile and Kawa). The exit
;; code is 1 when a test of the strict mode fails.
;; The known differences of the read of s7 are counted apart (known-differences).
;; Translated from tests/run-sweet-testsuite.scm of Scheme+ for MIT Scheme.
;; usage (from the directory tests) : gosh -r7 -I .. run-sweet-testsuite.scm < /dev/null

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
	(scheme write)
	(scheme file)
	(scheme read)
	(only (scheme process-context) exit)
	(only (Scheme+ s7-names) param:reader-fold-case? format)
	(rename (only (Scheme+ s7-names) read-string) (read-string read-whole-string))
	(only (Scheme+ s7-compat) port-next-location)
	(SRFI-110 kernel)
	(only (Scheme+ parser-declarations) reset-declarations-for-parser!))

(define testsuite-file "sweet-testsuite.txt")

;; the tests whose expected result the read of s7 reads differently from Racket and Guile (the sweet-expression is
;; read as by Racket and Guile)
(define known-differences
  '((53 . "the read of s7 reads (hi \\\\) as (hi |\\| |\\|) : two symbols \\ (sweet-read gives the symbol \\\\ of SRFI 110)")))

(define (port-line port) ; the line of the port , from 1
  (call-with-values (lambda () (port-next-location port)) (lambda (line column position) line)))

(define (skip-to-empty-line port)
  (let loop ()
    (let ((l (read-line port)))
      (unless (or (eof-object? l)
		  (string=? l ""))
	(loop)))))

(define (run-testsuite title)
  (define port ; a string port
    (open-input-string (call-with-input-file testsuite-file (lambda (port) (read-whole-string #f port)))))
  (define n 0) ; tests
  (define ok 0)
  (define bad 0)
  (define unreadable 0) ; expected result not readable by read
  (define known 0) ; known differences of the read of s7
  (reset-declarations-for-parser!) ; the procedures defined by the previous run are forgotten
  (display title) (newline)
  (let loop ()
    (let ((expected (guard (e (#t 'unreadable)) (parameterize ((param:reader-fold-case? #f)) (read port)))))
      (cond ((eof-object? expected)
	     (display (format #f "~a : ~a tests , ~a passed , ~a failed , ~a known differences of the read of s7 , ~a expected results not readable by read~%~%"
			      title n ok bad known unreadable)))
	    ((eq? expected 'unreadable)
	     (set! unreadable (+ unreadable 1))
	     (skip-to-empty-line port)
	     (loop))
	    (else
	     (let ((got (guard (e (#t (list 'sweet-read-error e)))
		          (sweet-read port))))
	       (set! n (+ n 1))
	       (cond ((equal? expected got)
		      (set! ok (+ ok 1)))
		     ((assv n known-differences)
		      => (lambda (k)
			   (set! known (+ known 1))
			   (display (format #f "known difference , test ~a : ~a~%" n (cdr k)))))
		     (else
		      (set! bad (+ bad 1))
		      (display (format #f "FAILED test ~a , line ~a~%  expected : ~s~%  got      : ~s~%"
				       n (port-line port) expected got))))
	       (when (and (pair? got)
			  (eq? (car got) 'sweet-read-error))
		 (skip-to-empty-line port))
	       (loop))))))
  (close-input-port port)
  bad)

(sweet-read (open-input-string "BEGIN-STRICT-SRFI-105-REGION\nx\n"))
(define bad-strict (run-testsuite "Strict SRFI 105 mode (as the original reader)"))
(sweet-read (open-input-string "END-STRICT-SRFI-105-REGION\nx\n"))
(run-testsuite "Mode of Scheme+ (differences expected only for the curly brackets)")
(exit (if (= bad-strict 0) 0 1))
