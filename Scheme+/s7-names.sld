;; s7-names.sld
;; s7 version (s7 11.9)
;; The modules of Scheme+ for s7 are translated from Scheme+ for Gauche , itself translated from Scheme+ for MIT Scheme and for
;; CHICKEN. This library gives them the names of CHICKEN , of SRFI 13 and of MIT Scheme that they use , with the procedures of s7.
;; They are imported one by one ; the forms and procedures of Racket and Guile are in s7-compat.sld.
;;
;; - the operations of MIT Scheme flo:+ , int:+ ... and fx+ , fx< ... : the generic operations of s7 , exported under these names
;;   (rename) : the converted code contains + , < ... , that the evaluator of s7 computes itself ;
;; - format , fprintf : written here : ~a ~s ~v ~% ~n ~~ (the same output in every Scheme+) ;
;; - string->keyword : the symbol name: , as in MIT Scheme ;
;; - param:reader-fold-case? : a parameter without effect : the reader never folds the case.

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



(define-library (Scheme+ s7-names)

  (import (except (scheme base) read-string)
	  (rename (only (scheme base) read-string) (read-string base-read-string))
	  (scheme char)
	  (scheme inexact)
	  (scheme write)
	  (scheme process-context)
	  (only (srfi 1) cons*)
	  (only (srfi 13) string-prefix? string-null?)
	  (only (srfi 69) hash-table-ref/default hash-table-set! hash-table-exists? hash-table-keys hash-table?)
	  (only (s7 base) ; the names of s7 and of expander/ , as they are
		er-macro-transformer gensym x:strip float? integer? logand logior logxor lognot ash
		r7:make-hash-table r7:record? r7:record-rtd r7:rtd-name r7:rtd-field-names r7:rtd-accessor r7:rtd-mutator
		r7:error-object? r7:error-text exact->inexact with-output-to-string r7:pretty-print hash-table-ref symbol->value))

  (export add1 sub1 (rename float? flonum?)
	  (rename + fx+) (rename - fx-) (rename * fx*) (rename < fx<) (rename <= fx<=) (rename = fx=) (rename > fx>)
	  (rename >= fx>=) fxmax fxmin (rename lognot fxnot)
	  format fprintf
	  gensym void
	  handle-exceptions print-error-message
	  ir-macro-transformer ir->er strip-syntax
	  read-string (rename r7:pretty-print pretty-print) with-output-to-string
	  string->keyword string-contains string-contains-ci string-index string-index-right
	  ;; the names of MIT Scheme
	  er-macro-transformer (rename symbol? identifier?) (rename strip-syntax identifier->symbol) (rename gensym generate-uninterned-symbol)
	  (rename + flo:+) (rename - flo:-) (rename * flo:*) (rename / flo:/) (rename < flo:<) (rename <= flo:<=)
	  (rename = flo:=) (rename > flo:>) (rename >= flo:>=) (rename abs flo:abs) (rename min flo:min) (rename max flo:max)
	  (rename sqrt flo:sqrt) (rename exp flo:exp) (rename log flo:log) (rename sin flo:sin) (rename cos flo:cos)
	  (rename tan flo:tan) (rename asin flo:asin) (rename acos flo:acos) (rename atan flo:atan) (rename expt flo:expt)
	  (rename floor flo:floor) (rename ceiling flo:ceiling) (rename round flo:round) (rename truncate flo:truncate)
	  (rename - flo:negate) (rename atan flo:atan2) (rename float? flo:flonum?) (rename - int:negate)
	  (rename + int:+) (rename - int:-) (rename * int:*) (rename < int:<) (rename <= int:<=) (rename = int:=)
	  (rename > int:>) (rename >= int:>=) (rename abs int:abs) (rename quotient int:quotient)
	  (rename remainder int:remainder) (rename modulo int:modulo) (rename exact->inexact int:->flonum)
	  (rename integer? fixnum?) (rename integer? exact-integer?)
	  make-equal-hash-table make-key-weak-eqv-hash-table hash-table? (rename hash-table-exists? hash-table-contains?) hash-table-keys
	  hash-table-ref/default hash-table-set!
	  (rename logand bitwise-and) (rename logior bitwise-ior) (rename logxor bitwise-xor) (rename lognot bitwise-not)
	  (rename ash arithmetic-shift)
	  condition? condition/report-string access-condition
	  (rename r7:record? record?) (rename r7:record-rtd record-type-descriptor) (rename r7:rtd-name record-type-name)
	  (rename r7:rtd-field-names record-type-field-names) (rename r7:rtd-accessor record-accessor)
	  (rename r7:rtd-mutator record-modifier)
	  command-line-arguments exit string-map string-null? string-prefix? symbol-append
	  param:reader-fold-case?)

  (begin

;; ---------- the macros of CHICKEN

;; (ir-macro-transformer (lambda (form inject compare) ...)) : the identifiers of the form are given renamed (here by a marker ,
;; a new symbol) ; in the result a marker is the identifier of the user , any other symbol a name of the library of the macro ,
;; (inject symbol) a name of the user
(define identifiers (r7:make-hash-table 'eq?)) ; marker -> the identifier of the user
(define (identifier-of marker) (hash-table-ref identifiers marker))

(define (map-identifiers f x)
  (cond ((pair? x) (cons (map-identifiers f (car x)) (map-identifiers f (cdr x))))
	((vector? x) (vector-map (lambda (e) (map-identifiers f e)) x))
	((symbol? x) (f x))
	(else x)))

;; the datum , the renamed identifiers back to their names
(define (strip-syntax x) (map-identifiers (lambda (id) (x:strip (or (identifier-of id) id))) x))

(define (ir->er transformer)
  (lambda (form rename compare)
    (let ((markers '())) ; identifier -> marker
      (define (mark id)
	(let ((known (assq id markers)))
	  (if known
	      (cdr known)
	      (let ((marker (gensym (symbol->string (x:strip id)))))
		(hash-table-set! identifiers marker id)
		(set! markers (cons (cons id marker) markers))
		marker))))
      (define (unmark id) (or (identifier-of id) (rename id)))
      (map-identifiers unmark
		       (transformer (map-identifiers mark form)
				    (lambda (id) (if (identifier-of id) id (mark id)))
				    (lambda (a b) (and (symbol? a) (symbol? b) (compare (unmark a) (unmark b)))))))))

(define-syntax ir-macro-transformer
  (syntax-rules () ((_ transformer) (er-macro-transformer (ir->er transformer)))))


;; ---------- numbers

(define (add1 x) (+ x 1))
(define (sub1 x) (- x 1))

(define (fxmax a b) (if (< a b) b a))
(define (fxmin a b) (if (< a b) a b))


;; ---------- output

(define (void . ignored) (if #f #f))

(define (write-format port control args)
  (let ((n (string-length control)))
    (let loop ((i 0) (args args))
      (cond ((>= i n) (if (pair? args) (error "format: too many arguments" control args)))
	    ((and (char=? (string-ref control i) #\~) (< (+ i 1) n))
	     (let ((directive (string-ref control (+ i 1))))
	       (case directive
		 ((#\a #\A #\s #\S #\v #\V)
		  (if (null? args) (error "format: too few arguments" control))
		  (if (memv directive '(#\a #\A)) (display (car args) port) (write (car args) port))
		  (loop (+ i 2) (cdr args)))
		 ((#\% #\n #\N) (newline port) (loop (+ i 2) args))
		 ((#\~) (write-char #\~ port) (loop (+ i 2) args))
		 (else (error "format: unknown directive" directive control)))))
	    (else (write-char (string-ref control i) port) (loop (+ i 1) args))))))

;; (format control arg ...) and (format #f control arg ...) give a string , (format port control arg ...) writes on the port ,
;; #t : the current output port
(define (format destination . args)
  (define (to-string control args)
    (let ((port (open-output-string))) (write-format port control args) (get-output-string port)))
  (cond ((string? destination) (to-string destination args))
	((not destination) (to-string (car args) (cdr args)))
	(else (write-format (if (eq? destination #t) (current-output-port) destination) (car args) (cdr args)))))
(define (fprintf port control . args) (write-format port control args))



;; ---------- exceptions

(define-syntax handle-exceptions
  (syntax-rules ()
    ((_ e handler body ...) (guard (e (#t handler)) body ...))))

(define (print-error-message e . port)
  (let ((port (if (pair? port) (car port) (current-output-port))))
    (display "Error: " port)
    (if (condition? e) (display (condition/report-string e) port) (write e port))
    (newline port)))


;; ---------- ports

;; (read-string k [port]) ; CHICKEN : (read-string #f port) reads up to the end of the file
(define (read-string k . port)
  (let ((port (if (pair? port) (car port) (current-input-port))))
    (if k
	(base-read-string k port)
	(let loop ((parts '()))
	  (let ((s (base-read-string 4096 port)))
	    (if (eof-object? s) (apply string-append (reverse parts)) (loop (cons s parts))))))))


;; ---------- strings and symbols

(define (string->keyword s) (string->symbol (string-append s ":")))

(define (char-test criterion) (if (procedure? criterion) criterion (lambda (c) (char=? c criterion))))

;; the index of the first (the last) character equal to a character , or that satisfies a predicate ; #f if none
(define (string-index s criterion)
  (let ((ok? (char-test criterion)) (n (string-length s)))
    (let loop ((i 0)) (cond ((>= i n) #f) ((ok? (string-ref s i)) i) (else (loop (+ i 1)))))))
(define (string-index-right s criterion)
  (let ((ok? (char-test criterion)))
    (let loop ((i (- (string-length s) 1))) (cond ((< i 0) #f) ((ok? (string-ref s i)) i) (else (loop (- i 1)))))))

;; the index of the first occurrence of the string pattern in the string s , #f if none
(define (string-contains s pattern)
  (let* ((n (string-length s)) (m (string-length pattern)) (last (- n m)))
    (let loop ((i 0))
      (cond ((> i last) #f)
	    ((let same ((j 0)) (or (= j m) (and (char=? (string-ref s (+ i j)) (string-ref pattern j)) (same (+ j 1))))) i)
	    (else (loop (+ i 1)))))))
(define (string-contains-ci s pattern) (string-contains (string-foldcase s) (string-foldcase pattern)))

;; ---------- the names of MIT Scheme

(define (make-equal-hash-table . size) (r7:make-hash-table 'equal?))
(define (make-key-weak-eqv-hash-table . size) (r7:make-hash-table 'eq?)) ; not weak : the keys are few

(define (symbol-append . symbols) (string->symbol (apply string-append (map symbol->string symbols))))

(define (condition? x) (error-object? x))
(define (condition/report-string e) (r7:error-text e)) ; the message and the irritants , as in MIT Scheme
(define (access-condition e field)
  (case field
    ((message) (error-object-message e))
    ((irritants) (error-object-irritants e))
    (else (error "access-condition: unknown field" field))))

(define (command-line-arguments) (let ((l (command-line))) (if (pair? l) (cdr l) '())))

(define param:reader-fold-case? (make-parameter #f))

  ) ; end begin
) ; end library
