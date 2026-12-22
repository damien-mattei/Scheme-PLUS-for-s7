;; reader.scm
;; s7 version , written for Scheme+ for s7 (not translated from Gauche)
;;
;; (r7:read [port]) : a reader of the data of R7RS. The read of s7 can not read the sources of Scheme+ : it reads `(a ,b) as a call of
;; its own procedure (list-values) , and [ ] { } as characters of the symbols ; #; and #| |# nested , |a b| , #!fold-case ... are
;; not those of R7RS. Here [ ] and { } are read as parentheses , as in Gauche.
;; The strings are those of s7 : a character that is not ASCII is several bytes (UTF-8) in a string or a symbol , and can not be
;; written #\é.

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

(define r7:read
  (let ((delimiters (list #\space #\tab #\newline #\return #\page #\( #\) #\[ #\] #\{ #\} #\" #\; #\'))
	(closing (list 'closing)) ; unique objects
	(dot (list 'dot))
	(nothing (list 'nothing))
	(names '(("space" . 32) ("newline" . 10) ("tab" . 9) ("return" . 13) ("null" . 0) ("nul" . 0) ("alarm" . 7) ("backspace" . 8)
		 ("delete" . 127) ("escape" . 27) ("altmode" . 27) ("linefeed" . 10) ("page" . 12) ("rubout" . 127))))

    (define (fail port message . args)
      (error 'read-error "~A , line ~A of ~A" (apply format #f message args) (port-line-number port)
	     (let ((name (port-filename port))) (if (equal? name "") "the input" name))))

    (define (delimiter? c) (or (eof-object? c) (memv c delimiters)))

    (define (blanks port) ; goes to the next character of a datum
      (let ((c (peek-char port)))
	(cond ((eof-object? c) c)
	      ((char-whitespace? c) (read-char port) (blanks port))
	      ((char=? c #\;) (do ((c (read-char port) (read-char port))) ((or (eof-object? c) (char=? c #\newline)))) (blanks port))
	      (else c))))

    (define (block-comment port)
      (let loop ((c (read-char port)) (depth 1))
	(cond ((eof-object? c) (fail port "end of the file in a comment #|"))
	      ((and (char=? c #\|) (eqv? (peek-char port) #\#))
	       (read-char port)
	       (if (> depth 1) (loop (read-char port) (- depth 1))))
	      ((and (char=? c #\#) (eqv? (peek-char port) #\|)) (read-char port) (loop (read-char port) (+ depth 1)))
	      (else (loop (read-char port) depth)))))

    (define (token port) ; the characters up to a delimiter ; a part between | | is taken as it is
      (let ((symbol? #f))
	(let ((s (call-with-output-string
		  (lambda (out)
		    (let loop ()
		      (let ((c (peek-char port)))
			(cond ((delimiter? c))
			      ((char=? c #\|) (read-char port) (set! symbol? #t) (display (string-until port #\|) out) (loop))
			      (else (write-char (read-char port) out) (loop)))))))))
	  (cons s symbol?))))

    (define (utf-8 n) ; the string of the character of code n
      (define (tail k) (integer->char (+ 128 (logand (ash n (- (* 6 k))) 63))))
      (cond ((< n 128) (string (integer->char n)))
	    ((< n 2048) (string (integer->char (+ 192 (ash n -6))) (tail 0)))
	    ((< n 65536) (string (integer->char (+ 224 (ash n -12))) (tail 1) (tail 0)))
	    (else (string (integer->char (+ 240 (ash n -18))) (tail 2) (tail 1) (tail 0)))))

    (define (string-until port end)
      (call-with-output-string
       (lambda (out)
	 (let loop ()
	   (let ((c (read-char port)))
	     (cond ((eof-object? c) (fail port "end of the file in a string or a symbol"))
		   ((char=? c end))
		   ((char=? c #\\)
		    (let ((e (read-char port)))
		      (case e
			((#\n) (newline out)) ((#\t) (write-char #\tab out)) ((#\r) (write-char #\return out))
			((#\a) (write-char (integer->char 7) out)) ((#\b) (write-char (integer->char 8) out))
			((#\0) (write-char (integer->char 0) out))
			((#\x #\X)
			 (let ((hex (let digits ((l ())) (let ((d (read-char port))) (if (or (eof-object? d) (char=? d #\;)) (apply string (reverse l)) (digits (cons d l)))))))
			   (display (utf-8 (or (string->number hex 16) (fail port "bad \\x escape"))) out)))
			((#\newline) (let skip () (if (memv (peek-char port) '(#\space #\tab)) (begin (read-char port) (skip)))))
			((#\space #\tab)
			 (let skip () (if (memv (peek-char port) '(#\space #\tab)) (begin (read-char port) (skip))))
			 (if (eqv? (peek-char port) #\newline) (read-char port))
			 (let skip () (if (memv (peek-char port) '(#\space #\tab)) (begin (read-char port) (skip)))))
			(else (write-char e out))))
		    (loop))
		   (else (write-char c out) (loop))))))))

    (define (atom port)
      (let* ((t (token port)) (s (car t)))
	(cond ((cdr t) (string->symbol (if (string=? s "") "||" s))) ; s7 has no empty symbol
	      ((string=? s ".") dot)
	      ((r7:string->number s))
	      (else (string->symbol s)))))

    (define (read-list port end)
      (let loop ((l ()))
	(let ((x (datum port)))
	  (cond ((eof-object? x) (fail port "end of the file in a list"))
		((and (pair? x) (eq? (car x) closing))
		 (if (char=? (cdr x) end) (reverse l) (fail port "~A closed by ~A" end (cdr x))))
		((eq? x dot)
		 (let* ((tail (one port)) (e (let next () (let ((e (datum port))) (if (eq? e nothing) (next) e)))))
		   (if (and (pair? e) (eq? (car e) closing)) (append (reverse l) tail) (fail port "bad dotted list"))))
		((eq? x nothing) (loop l))
		(else (loop (cons x l)))))))

    (define (one port) ; one datum , not a closing parenthesis
      (let ((x (datum port)))
	(cond ((eq? x nothing) (one port))
	      ((eof-object? x) (fail port "end of the file : a datum is missing"))
	      ((or (eq? x dot) (and (pair? x) (eq? (car x) closing))) (fail port "a datum is missing"))
	      (else x))))

    (define (sharp port) ; after #
      (let ((c (peek-char port)))
	(cond
	 ((eof-object? c) (fail port "end of the file after #"))
	 ((char=? c #\() (read-char port) (apply vector (read-list port #\))))
	 ((char=? c #\|) (read-char port) (block-comment port) nothing)
	 ((char=? c #\;) (read-char port) (one port) nothing)
	 ((char=? c #\!) (token port) nothing) ; #!fold-case , #!curly-infix ...
	 ((char=? c #\\)
	  (read-char port)
	  (let* ((first (read-char port)) (rest (if (delimiter? (peek-char port)) "" (car (token port)))) (s (string-append (string first) rest)))
	    (cond ((= (length s) 1) (s 0))
		  ((assoc s names) => (lambda (p) (integer->char (cdr p))))
		  ((and (memv (s 0) '(#\x #\U #\u)) (string->number (substring s 1) 16)) =>
		   (lambda (n) (if (< n 256) (integer->char n) (fail port "#\\~A : not a character of s7 (a byte)" s))))
		  (else (fail port "#\\~A : not a character of s7 (a byte)" s)))))
	 ((char=? c #\') (read-char port) (list 'syntax (one port)))
	 ((char=? c #\`) (read-char port) (list 'quasisyntax (one port)))
	 ((char=? c #\,) (read-char port)
	  (if (eqv? (peek-char port) #\@) (begin (read-char port) (list 'unsyntax-splicing (one port))) (list 'unsyntax (one port))))
	 (else
	  (let ((s (car (token port))))
	    (cond ((member s '("t" "true")) #t)
		  ((member s '("f" "false")) #f)
		  ((and (string=? s "u8") (eqv? (peek-char port) #\()) (read-char port) (apply byte-vector (read-list port #\))))
		  ((r7:string->number (string-append "#" s)))
		  (else (string->symbol (string-append "#" s))))))))) ; #%app , #:key ...

    (define (datum port) ; a datum , or (closing . character) , dot , nothing (a comment)
      (let ((c (blanks port)))
	(case c
	  ((#\() (read-char port) (read-list port #\)))
	  ((#\[) (read-char port) (read-list port #\]))
	  ((#\{) (read-char port) (read-list port #\}))
	  ((#\) #\] #\}) (cons closing (read-char port)))
	  ((#\") (read-char port) (string-until port #\"))
	  ((#\') (read-char port) (list 'quote (one port)))
	  ((#\`) (read-char port) (list 'quasiquote (one port)))
	  ((#\,) (read-char port)
	   (if (eqv? (peek-char port) #\@) (begin (read-char port) (list 'unquote-splicing (one port))) (list 'unquote (one port))))
	  ((#\#) (read-char port) (sharp port))
	  (else (if (eof-object? c) c (atom port))))))

    (lambda port
      (let ((port (if (pair? port) (car port) (current-input-port))))
	(let loop ()
	  (let ((x (datum port)))
	    (cond ((eq? x nothing) (loop))
		  ((or (eq? x dot) (and (pair? x) (eq? (car x) closing))) (fail port "unexpected ~A" (if (eq? x dot) "." (cdr x))))
		  (else x))))))))

;; a datum of the converted code that the reader of s7 would read otherwise (a symbol between | | , a cond-expand in a quoted list)
(define r7:data (make-hash-table 16 string=?))
(define (r7:datum text) (or (hash-table-ref r7:data text) (let ((x (r7:read (open-input-string text)))) (hash-table-set! r7:data text x) x)))
