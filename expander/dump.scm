;; dump.scm
;; s7 version , written for Scheme+ for s7
;;
;; make writes the expanded libraries in files (tools/make-libraries.scm) : the code , plain s7 , and the tables of the expander
;; (x:dump-tables) that give back the libraries with their macros to a program that imports them , without their sources.
;;
;; The meanings (expander.scm) are compared with eq? : each one is written once , in a vector , and named by its index. An alias (an
;; identifier renamed by a macro) is written as the symbol %N:name , and put again in x:aliases when the file is loaded. A table
;; keeps only the names that the macros of the library can write.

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


;; the code of the libraries ls , for s7 : each form is on several lines ; a datum that the reader of s7 would read otherwise is read by r7:read
(define (x:write-code form port) (r7:pretty-print (x:readable-data form) port 'code))

(define (x:readable-data x)
  (define (odd? x)
    (cond ((pair? x) (or (and (symbol? (car x)) (memq (car x) '(#f cond-expand reader-cond))) (odd? (car x)) (odd? (cdr x))))
	  ((symbol? x) (char=? ((r7:symbol->text x) 0) #\|))
	  ((and (vector? x) (not (float-vector? x)) (not (int-vector? x))) (r7:any odd? (vector->list x)))
	  (else #f)))
  (let walk ((x x))
    (cond ((not (pair? x)) x)
	  ((and (eq? (car x) 'quote) (pair? (cdr x)))
	   (if (odd? (cadr x)) (list 'r7:datum (call-with-output-string (lambda (p) (r7:put (cadr x) p 'write)))) x))
	  (else (cons (walk (car x)) (walk (cdr x)))))))

(define (x:dump-tables ls runtime port) ; runtime : the libraries of lib/scheme+.scm (the other ones are in lib/parser.scm)
  (let ((index (make-hash-table 4096 eq?)) (count 0) (renamed (make-hash-table 1024 eq?)) (aliases ()) (rename-count 0)
	(tops (map (lambda (l) (vector-ref l 2)) ls)) (names (make-hash-table 1024 eq?)))
    (define (emit x) (r7:put (x:readable-data x) port 'code) (newline port))
    (define (top-index env)
      (let loop ((l tops) (i 0))
	(cond ((null? l) (if (eq? (vector-ref env 2) 's7) -1 (x:error "dump : a macro of a body or of a program:" env)))
	      ((eq? (car l) env) i)
	      (else (loop (cdr l) (+ i 1))))))
    ;; the datum of a macro , with the new symbols of the aliases
    (define (clean x)
      (cond ((pair? x) (cons (clean (car x)) (clean (cdr x))))
	    ((and (vector? x) (not (float-vector? x)) (not (int-vector? x))) (apply vector (map clean x)))
	    ((and (symbol? x) (hash-table-ref x:aliases x))
	     => (lambda (a)
		  (or (hash-table-ref renamed x)
		      (let ((new (begin (set! rename-count (+ rename-count 1)) (string->symbol (string-append "%" (number->string rename-count) ":" (symbol->string (x:base x)))))))
			(hash-table-set! renamed x new)
			(let ((base (clean (car a)))) (set! aliases (cons (list new base (top-index (cdr a))) aliases)))
			new))))
	    (else x)))
    ;; the names written by the macros , in the table names (and the aliases themselves)
    (define (note! x)
      (cond ((pair? x) (note! (car x)) (note! (cdr x)))
	    ((and (vector? x) (not (float-vector? x)) (not (int-vector? x))) (for-each note! x))
	    ((symbol? x)
	     (if (not (hash-table-ref names x))
		 (begin (hash-table-set! names x #t) (let ((a (hash-table-ref x:aliases x))) (if a (note! (car a)))))))))
    (define (meaning m) ; its index
      (or (hash-table-ref index m)
	  (let ((spec (case (vector-ref m 0)
			((special) (list 'special (vector-ref m 1)))
			((var) (list 'var (vector-ref m 1) (if (memq (vector-ref m 3) tops) (top-index (vector-ref m 3)) -1)))
			((macro) (list 'macro (clean (vector-ref m 3)) (top-index (vector-ref m 2)))))))
	    (hash-table-set! index m count)
	    (set! count (+ count 1))
	    (emit (list 'x:load-meaning (list 'quote spec)))
	    (- count 1))))
    (for-each (lambda (env) (for-each (lambda (p) (let ((m (cdr p))) (if (and (eq? (x:kind m) 'macro) (eq? (vector-ref m 2) env)) (note! (vector-ref m 3))))) (vector-ref env 1))) tops)
    (emit (list 'x:load-tops (list 'quote (map (lambda (l) (vector-ref l 1)) ls))))
    (let* ((tables (map (lambda (env)
			  (r7:filter-map (lambda (p) (and (vector? (cdr p)) (hash-table-ref names (car p)) (cons (clean (car p)) (meaning (cdr p))))) (vector-ref env 1)))
			tops))
	   (exports (map (lambda (l) (map (lambda (p) (cons (car p) (if (vector? (cdr p)) (meaning (cdr p)) (cdr p)))) (vector-ref l 3))) ls)))
      (for-each (lambda (l table exports i)
		  (emit (list 'x:load-library-tables i (list 'quote table) (list 'quote exports) (list 'quote (vector-ref l 5)) (list 'quote (if (memq l runtime) 'runtime 'parser)))))
		ls tables exports (r7:iota (length ls))))
    (emit (list 'x:load-aliases (list 'quote aliases)))))


;; ---------- the forms of the file of the tables

(define x:loaded-tops #f)
(define x:loaded-names #f)
(define x:loaded-meanings #f)
(define x:loaded-count 0)
(define (x:load-tops names)
  (set! x:loaded-names (apply vector names))
  (set! x:loaded-tops (apply vector (map x:top names)))
  (set! x:loaded-meanings (make-vector 4096 #f))
  (set! x:loaded-count 0))
(define (x:loaded-top i) (if (< i 0) x:core (vector-ref x:loaded-tops i)))
(define (x:load-meaning spec)
  (if (= x:loaded-count (length x:loaded-meanings)) (set! x:loaded-meanings (append x:loaded-meanings (make-vector x:loaded-count #f))))
  (vector-set! x:loaded-meanings x:loaded-count
	       (case (car spec)
		 ((special) (hash-table-ref (vector-ref x:core 1) (cadr spec)))
		 ((var) (if (< (caddr spec) 0) (x:s7-variable (cadr spec)) (vector 'var (cadr spec) 'defined (x:loaded-top (caddr spec)))))
		 (else (x:make-macro (cadr spec) (x:loaded-top (caddr spec))))))
  (set! x:loaded-count (+ x:loaded-count 1)))
(define (x:load-library-tables i table exports imports file)
  (let* ((env (x:loaded-top i)) (names (vector-ref env 1)) (name (vector-ref x:loaded-names i)))
    (for-each (lambda (p) (hash-table-set! names (car p) (vector-ref x:loaded-meanings (cdr p)))) table)
    (hash-table-set! x:libraries name
		     (vector 'library name env (map (lambda (p) (cons (car p) (if (integer? (cdr p)) (vector-ref x:loaded-meanings (cdr p)) (cdr p)))) exports)
			     file imports)))) ; no code : it is loaded before
(define (x:load-aliases aliases)
  (for-each (lambda (a) (hash-table-set! x:aliases (car a) (cons (cadr a) (x:loaded-top (caddr a))))) aliases))
