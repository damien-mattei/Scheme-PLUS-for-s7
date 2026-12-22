;; make-libraries.scm
;; s7 version , written for Scheme+ for s7
;;
;; expands the libraries of Scheme+ (run by make , from the directory of the repository) : the files given are
;;   lib/scheme+.scm : what a converted program loads : r7rs.scm , writer.scm , reader.scm and the code of the libraries of (Scheme+)
;;   lib/parser.scm  : the expander , and the code of the other libraries : the parser of SRFI 105 , the type annotation , SRFI 110
;;   lib/curly-infix2prefix4s7.scm , lib/sweet-infix2prefix4s7.scm : the converters
;;   lib/tables.scm  : the tables of the expander for all these libraries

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


(for-each load '("expander/r7rs.scm" "expander/writer.scm" "expander/reader.scm" "expander/expander.scm" "expander/standard.scm" "expander/dump.scm"))

(define start (*s7* 'cpu-time))
(define status 0)
(define (expand name)
  (catch #t
    (lambda () (if (not (x:find-library name)) (error 'syntax-error "unknown library")))
    (lambda (type info)
      (set! status 1)
      (format *stderr* "~A : ~A ~A~%" name type (catch #t (lambda () (apply format #f info)) (lambda args info))))))
(for-each expand '((Scheme+) (SRFI-105 SRFI-105-curly-infix) (SRFI-105 annot+) (SRFI-105 parser-common) (SRFI-105 s7-writer) (SRFI-110 kernel)
		   (Scheme+ match) (Scheme+ array) (Scheme+ source-locations)))
(if (> status 0) (exit status))

(define runtime (x:needed '((Scheme+))))
(define all (x:needed '((Scheme+) (Scheme+ match) (Scheme+ array) (Scheme+ source-locations)
			(SRFI-105 SRFI-105-curly-infix) (SRFI-105 annot+) (SRFI-105 parser-common) (SRFI-105 s7-writer) (SRFI-110 kernel))))

(define (copy-file file port)
  (call-with-input-file file (lambda (in) (let loop ((line (read-line in))) (if (not (eof-object? line)) (begin (write-string line port) (newline port) (loop (read-line in))))))))
(define (write-title file port) (format port ";; ~A : made by make , from the sources of Scheme+ for s7 ; do not edit~%~%" file))
(define (write-libraries file sources libraries)
  (call-with-output-file file
    (lambda (port)
      (write-title file port)
      (for-each (lambda (f) (copy-file f port)) sources)
      (for-each (lambda (l) (format port "~%;; ~A~%" (vector-ref l 1)) (for-each (lambda (form) (x:write-code form port)) (vector-ref l 4))) libraries))))
(write-libraries "lib/scheme+.scm" '("expander/r7rs.scm" "expander/writer.scm" "expander/reader.scm") runtime)
(write-libraries "lib/parser.scm" '("expander/expander.scm" "expander/standard.scm" "expander/dump.scm") (r7:filter (lambda (l) (not (memq l runtime))) all))
(for-each
 (lambda (file)
   (call-with-output-file (string-append "lib/" file)
     (lambda (port)
       (write-title (string-append "lib/" file) port)
       (for-each (lambda (f) (format port "(load (string-append (getenv \"SCHEME_PLUS_S7_HOME\") \"/lib/~A\"))~%" f)) '("scheme+.scm" "parser.scm" "tables.scm"))
       (format port "(set! x:evaluate? #f)~%")
       (x:program (x:read-file file) (lambda (form) (x:write-code form port))))))
 '("curly-infix2prefix4s7.scm" "sweet-infix2prefix4s7.scm"))
(call-with-output-file "lib/tables.scm" (lambda (port) (x:dump-tables all runtime port)))
(format #t "~A libraries expanded in ~,2F s~%" (length all) (- (*s7* 'cpu-time) start))
(exit 0)
