;; curly-infix2prefix4s7.scm

;; The parser of Scheme+ for s7 : it reads a program written in Scheme+ (SRFI 105 Curly Infix , infix with
;; precedence , [ ] , superscripts , postfix , pragmas ANNOTATION-ON / ANNOTATION-OFF and CARE-OF-QUOTES-ON /
;; CARE-OF-QUOTES-OFF , type annotations) and writes the program in prefix Scheme on the standard output.
;; The macros are expanded by the expander of expander/ (s7 has no syntax-rules and no library) : the converted program is plain
;; s7 code , run by s7 or by the script s7+.

;; usage : curly-infix2prefix4s7 [--verbose] program+.scm > program.scm
;; (the script curly-infix2prefix4s7 runs this program , expanded in lib/ by make)

;; Translated from curly-infix2prefix4chicken.scm (Scheme+ for CHICKEN) for MIT Scheme.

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


(import
	(scheme base)
	(scheme write)
	(scheme file)
	(scheme inexact)
	(only (scheme process-context) get-environment-variable)
	(SRFI-105 SRFI-105-curly-infix)
	(only (SRFI-105 annot+) remove-annotation-markers)
	(SRFI-105 parser-common)
	(only (Scheme+ parser-declarations) verify-if-declaration-for-parser-then-store-it reset-declarations-for-parser!)
	(only (Scheme+ care-of-quotes) process-care-of-quotes)
	(SRFI-105 s7-writer)
	(only (Scheme+ s7-names)
	      command-line-arguments exit string-prefix?)
	(only (Scheme+ s7-names)
	      handle-exceptions print-error-message)
	(rename (only (Scheme+ s7-names) read-string) (read-string read-whole-string)))



(define version "17.3") ; the version of SRFI 105 for Racket that this parser follows
(define scheme+-version "23.0")

(define stderr (current-error-port))
(define stdout (current-output-port))

(define verbose #f)
(define prefix? #f) ; option --prefix : the prefix code , its macros not expanded
(define directories '()) ; options -I : where the libraries of the user are searched , before the directory of the program

;; the type annotation , the check of the assignments and the header of the file are in (SRFI-105 parser-common) ,
;; shared with the parser of SRFI 110


;; the writer of the converted code (write-form) : (SRFI-105 s7-writer) , shared with the parser of SRFI 110



;; read all the forms of the file , the pragmas and the declarations for the parser are processed (not kept)
(define (read-forms in src)
  (let loop ((acc '()))
    (define result (curly-infix-read in src))
    (cond ((eof-object? result) (reverse acc))
	  ((read-was-a-datum-comment?) (loop acc)) ; #;<datum> at the top level : dropped (as by SRFI 105 for Racket since its version 17.3)
	  ((begin
	     (process-annotation-pragma result)
	     (or (process-strict-pragma result) ; BEGIN-STRICT-SRFI-105-REGION / END-STRICT-SRFI-105-REGION
		 (verify-if-declaration-for-parser-then-store-it result))) ; a declaration of postfix operators
	   (loop acc))
	  (else (loop (cons result acc))))))


(define (convert-file src)
  (set-annot-flag! #f) ; the pragmas act only on the file where they are written
  (set-annot-on-read! #f)
  (reset-srfi-strict!)
  (reset-declarations-for-parser!)
  (when verbose
    (display (string-append "SRFI 105 Curly Infix v" version " for Scheme+ v" scheme+-version " (s7) by Damien Mattei.")
	     stderr)
    (newline stderr)
    (display "(based on code from David A. Wheeler and Alan Manuel K. Gloria.)" stderr) (newline stderr) (newline stderr))
  (let*-values (((text) (call-with-input-file src (lambda (port) (read-whole-string #f port))))
		((code flag-r6rs) (skip-header text))
		;; the lines of the header , skipped , are given back as empty lines : the reader counts the lines of the
		;; file
		((in) (open-input-string
		       (string-append (make-string (count-lines (substring text 0 (- (string-length text) (string-length code))))
						   #\newline)
				      code))))
    (if flag-r6rs
	(let ((result (curly-infix-read in src)))
	  (when (eof-object? result)
	    (error "ERROR: EOF : End Of File : " result))
	  (display ";; #!r6rs") (newline) ; R6RS code : the line is kept as a comment
	  (write-form (remove-annotation-markers result) stdout)
	  (newline))
	(let ((result (read-forms in src)))
	  (when (null? result)
	    (error "ERROR: Empty program."))
	  (when verbose
	    (display (if (get-annot-on-read) "type annotation : on" "type annotation : off") stderr) (newline stderr))
	  (let ((converted (annotate-or-remove-types (process-care-of-quotes result) (get-annot-on-read))))
	    (check-assignments converted "curly-infix2prefix4s7")
	    (if (or prefix? (get-environment-variable "SCHEME_PLUS_S7_NO_FINAL") (only-libraries? converted))
		(for-each (lambda (expr) (write-form expr stdout)) converted)
		(expand-and-write converted src (get-environment-variable "SCHEME_PLUS_S7_HOME") (reverse directories) stdout)))))))


(define (main options)
  (when (member "--help" options)
    (display "curly-infix2prefix4s7 documentation:") (newline) (newline)
    (display "curly-infix2prefix4s7 [options] file2parse.scm") (newline)
    (newline)
    (display "options:") (newline) (newline)
    (display "  --verbose : display information on stderr") (newline) (newline)
    (display "  --prefix : write the program in prefix Scheme , with the macros of Scheme+ not expanded (to read it : s7 can not run it)")
    (newline) (newline)
    (display "  -I directory : search the libraries (define-library) of the user in the directory , before the one of the program")
    (newline) (newline)
    (exit 0))
  (when (member "--verbose" options)
    (set! verbose #t))
  (when (member "--prefix" options)
    (set! prefix? #t))
  (let loop ((l options))
    (when (and (pair? l) (pair? (cdr l)))
      (when (string=? (car l) "-I") (set! directories (cons (cadr l) directories)))
      (loop (cdr l))))
  (when (null? options)
    (display "curly-infix2prefix4s7 : a file name is needed (see --help)" stderr) (newline stderr)
    (exit 1))
  (let ((file-name (car (reverse options))))
    (when (string-prefix? "--" file-name)
      (error "filename start with -- ,this is confusing with options."))
    ;; an error (of reading , of parsing) : its message only 
    (handle-exceptions e
	(begin (print-error-message e stderr) (exit 1))
      (convert-file file-name))))

(main (command-line-arguments))
(exit 0)
