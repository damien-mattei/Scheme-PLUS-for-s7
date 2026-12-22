;; writer.scm
;; s7 version , written for Scheme+ for s7
;;
;; r7:write writes the data as R7RS : s7 writes a symbol that is not made of ASCII letters as a call , (string->symbol "²") ,
;; here it is written ² , and between | | when it can not be read otherwise. r7:pretty-print writes code on several lines , that
;; expander/reader.scm reads , and s7 itself.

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


(define (r7:symbol->text s)
  (let* ((t (symbol->string s)) (n (length t)))
    (if (or (string->number t)
	    (string=? t ".")
	    (char=? (t 0) #\#)
	    (let loop ((i 0)) (and (< i n) (or (memv (t i) '(#\( #\) #\[ #\] #\{ #\} #\" #\; #\' #\` #\, #\| #\\ #\space #\newline #\tab #\return)) (loop (+ i 1))))))
	(let ((p (open-output-string)))
	  (write-char #\| p)
	  (for-each (lambda (c)
		      (case c
			((#\| #\\) (write-char #\\ p) (write-char c p))
			((#\newline) (display "\\n" p))
			((#\tab) (display "\\t" p))
			((#\return) (display "\\r" p))
			(else (write-char c p))))
		    t)
	  (write-char #\| p)
	  (get-output-string p))
	t)))

;; the text of a flonum , that r7:string->number reads as the same number (s7 writes 16 digits)
(define (r7:digits x n)
  (let ((old (*s7* 'float-format-precision)))
    (dynamic-wind (lambda () (set! (*s7* 'float-format-precision) n)) (lambda () (number->string x)) (lambda () (set! (*s7* 'float-format-precision) old)))))
(define (r7:flonum->text x)
  (let ((t (number->string x)))
    (if (or (nan? x) (infinite? x))
	t
	(let ((t (r7:plain t)))
	  (if (= (r7:string->number t) x) t (r7:plain (r7:digits x 17)))))))
;; 1.4142135623730951E0 , 1.000E22 (GMP) and 6.4870792397802245e+4 : 1.4142135623730951 , 1e+22 and 64870.792397802245
(define (r7:plain t)
  (let ((e (or (char-position #\E t) (char-position #\e t))))
    (if (not e)
	t
	(let* ((sign (if (char=? (t 0) #\-) "-" "")) (n (string->number (substring t (if (char=? (t (+ e 1)) #\+) (+ e 2) (+ e 1)))))
	       (digits (let ((point (char-position #\. t)) (start (length sign)))
			 (if point (string-append (substring t start point) (substring t (+ point 1) e)) (substring t start e))))
	       (digits (let loop ((k (length digits))) (if (and (> k 1) (char=? (digits (- k 1)) #\0)) (loop (- k 1)) (substring digits 0 k)))) (k (length digits)))
	  (string-append
	   sign
	   (cond ((<= 0 n 20) (if (> k (+ n 1)) (string-append (substring digits 0 (+ n 1)) "." (substring digits (+ n 1)))
				  (string-append digits (make-string (- (+ n 1) k) #\0) ".0")))
		 ((<= -4 n -1) (string-append "0." (make-string (- (- n) 1) #\0) digits))
		 (else (string-append (substring digits 0 1) (if (> k 1) (string-append "." (substring digits 1)) "") "e" (if (> n 0) "+" "") (number->string n)))))))))
;; the text for s7 itself , in the converted code : #~ (r7rs.scm) before the numbers that s7 reads with an error
(define (r7:flonum->constant x)
  (let ((t (r7:flonum->text x)))
    (if (or (nan? x) (infinite? x) (= (string->number t) x)) t (string-append "#~" t))))

(define r7:abbreviations '((quote . "'") (quasiquote . "`") (unquote . ",") (unquote-splicing . ",@")))
(define (r7:abbreviation x) (and (pair? x) (pair? (cdr x)) (null? (cddr x)) (symbol? (car x)) (let ((a (assq (car x) r7:abbreviations))) (and a (cdr a)))))

;; mode : write , display , or code (for s7 : its reader expands ` when it reads it , and gives an object that is not the symbol
;; quote for the ' in a quoted datum , written (quote x) here : mode data)
;; the name written for a record (<point> : #<point>) , a record type , an error object , a promise , that are lets ; else #f
(define (r7:object-name x)
  (and (let? x)
       (cond ((r7:record-rtd x) =>
	      (lambda (rtd)
		(let* ((name (r7:rtd-name rtd)) (name (if (symbol? name) (symbol->string name) (object->string name #f))) (n (length name)))
		  (if (and (> n 2) (char=? (name 0) #\<) (char=? (name (- n 1)) #\>)) (substring name 1 (- n 1)) name))))
	     ((r7:rtd? x) (string-append "record-type " (object->string (r7:rtd-name x) #f)))
	     ((r7:error-object? x) (string-append "error " (object->string (let-ref x 'message))))
	     ((r7:promise? x) "promise")
	     (else #f))))

(define (r7:put x port mode)
  (cond ((symbol? x) (display (if (eq? mode 'display) (symbol->string x) (r7:symbol->text x)) port))
	((pair? x)
	 (let ((a (and (case mode ((data) #f) ((code) (eq? (car x) 'quote)) (else #t)) (r7:abbreviation x))))
	   (if a
	       (begin (display a port) (r7:put (cadr x) port (if (eq? mode 'code) 'data mode)))
	       (begin
		 (write-char #\( port)
		 (r7:put (car x) port mode)
		 (let loop ((l (cdr x)))
		   (cond ((pair? l) (write-char #\space port) (r7:put (car l) port mode) (loop (cdr l)))
			 ((not (null? l)) (display " . " port) (r7:put l port mode))))
		 (write-char #\) port)))))
	((and (vector? x) (not (float-vector? x)) (not (int-vector? x)))
	 (display "#" port)
	 (if (= (length x) 0) (display "()" port) (r7:put (vector->list x) port mode)))
	((float? x) (display (if (memq mode '(code data)) (r7:flonum->constant x) (r7:flonum->text x)) port))
	((and (number? x) (not (real? x)))
	 (let ((text (if (memq mode '(code data)) r7:flonum->constant r7:flonum->text)))
	   (let ((im (text (imag-part x))))
	     (display (text (real-part x)) port)
	     (if (not (memv (im 0) '(#\+ #\-))) (write-char #\+ port))
	     (display im port)
	     (write-char #\i port))))
	((r7:object-name x) => (lambda (name) (display "#<" port) (display name port) (write-char #\> port)))
	((eq? mode 'display) (display x port))
	(else (write x port))))

(define (r7:write x . port)
  (let ((port (if (pair? port) (car port) (current-output-port))))
    (if (and (sequence? x) (not (string? x)) (pair? (cyclic-sequences x))) (write x port) (r7:put x port 'write))))
(define (r7:display x . port)
  (let ((port (if (pair? port) (car port) (current-output-port))))
    (if (and (or (pair? x) (vector? x)) (pair? (cyclic-sequences x))) (display x port) (r7:put x port 'display))))
(define (r7:number->string x . radix) (if (and (float? x) (null? radix)) (r7:flonum->text x) (apply number->string x radix)))


;; ---------- the code on several lines

(define (r7:flat x mode) (call-with-output-string (lambda (p) (r7:put x p mode))))

;; the number of characters of x on one line , or #f when it is greater than limit
(define (r7:width x limit mode)
  (let ((left limit))
    (call-with-exit
     (lambda (return)
       (define (use! n) (set! left (- left n)) (if (< left 0) (return #f)))
       (let walk ((x x))
	 (cond ((pair? x)
		(use! 2)
		(let loop ((l x))
		  (cond ((pair? l) (walk (car l)) (use! 1) (loop (cdr l)))
			((not (null? l)) (use! 2) (walk l)))))
	       (else (use! (length (r7:flat x mode))))))
       (- limit left)))))

(define r7:line-width 120)
(define r7:body-forms ; the number of elements on the first line , the body is indented by 2
  '((define . 1) (lambda . 1) (let . 1) (let* . 1) (letrec . 1) (letrec* . 1) (when . 1) (unless . 1) (do . 2) (case . 1) (define-library . 1)
    (define-syntax . 1) (syntax-rules . 1) (def . 1) (lambda* . 1) (define* . 1) (let-values . 1) (let*-values . 1) (parameterize . 1)
    (call-with-exit . 0) (begin . 0)))

(define (r7:pretty-print x . port+mode)
  (define out (if (pair? port+mode) (car port+mode) (current-output-port)))
  (define mode (if (and (pair? port+mode) (pair? (cdr port+mode))) (cadr port+mode) 'write))
  (define (new-line column) (newline out) (do ((i 0 (+ i 1))) ((= i column)) (write-char #\space out)))
  (define (fits? x column) (r7:width x (- r7:line-width column) mode))
  (define (put x column) ; column : where x begins
    (cond ((or (not (pair? x)) (fits? x column)) (r7:put x out mode))
	  ((and (or (not (eq? mode 'code)) (eq? (car x) 'quote)) (r7:abbreviation x)) => (lambda (a) (display a out) (r7:put (cadr x) out (if (eq? mode 'code) 'data mode))))
	  ((and (symbol? (car x)) (pair? (cdr x)))
	   (let* ((head (r7:symbol->text (car x))) (n (length head)) (body (assq (car x) r7:body-forms)))
	     (write-char #\( out)
	     (display head out)
	     (cond (body
		    (let loop ((l (cdr x)) (k (if (and (eq? (car x) 'let) (symbol? (cadr x))) 2 (cdr body))) (c (+ column n 2)))
		      (if (and (> k 0) (pair? l))
			  (begin (write-char #\space out)
				 (put (car l) c)
				 (loop (cdr l) (- k 1) (if (pair? (car l)) c (+ c (length (r7:flat (car l) mode)) 1))))
			  (rest l (+ column 2) #t))))
		   ((< n 24)
		    (write-char #\space out)
		    (put (cadr x) (+ column n 2))
		    (rest (cddr x) (+ column n 2) #t))
		   (else (rest (cdr x) (+ column 2) #t)))))
	  (else (write-char #\( out) (put (car x) (+ column 1)) (rest (cdr x) (+ column 1) #t))))
  (define (rest l column first?)
    (cond ((pair? l) (new-line column) (put (car l) column) (rest (cdr l) column #f))
	  (else (if (not (null? l)) (begin (new-line column) (display ". " out) (put l (+ column 2)))) (write-char #\) out))))
  (put x 0)
  (newline out))
