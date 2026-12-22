;; Translated from Scheme+ for Gauche (nfx.sld) for s7.
;; Translated from Scheme+ for CHICKEN (nfx.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (nfx.rkt) for Guile.

;; This file is part of Scheme+

;; Copyright 2024 Damien MATTEI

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


(define-library (Scheme+ nfx)

  (import
	(scheme base)
	(scheme case-lambda)
	(scheme char)
	(scheme complex)
	(scheme cxr)
	(scheme eval)
	(scheme file)
	(scheme inexact)
	(scheme lazy)
	(scheme process-context)
	(scheme read)
	(scheme write)
	(Scheme+ s7-compat)
	(Scheme+ infix-with-precedence-to-prefix)
	(Scheme+ exponentiation)
	(Scheme+ multiply)
	(Scheme+ def-function)
	(only (Scheme+ infix-with-precedence-to-prefix) !*prec-generic-infix-parser !*prec-generic-infix-parser-rec-prepare)
	(only (Scheme+ s7-names)
	      ir-macro-transformer))

  (export
	$nfx$
	nfx
	$nfx$-rec)

  (begin




	

  

  
  
;; Welcome to DrRacket, version 8.13 [cs].
;; Language: r6rs, with debugging; memory limit: 8192 MB.
;; > ($nfx$ 3 * 5 + 2)
;; $nfx$ : parsed-args={.#<syntax:15-interactions from an unsaved editor:3:15 +> {.#<syntax:15-interactions from an unsaved editor:3:11 *> .#<syntax:15-interactions from an unsaved editor:3:9 3> .#<syntax:15-interactions from an unsaved editor:3:13 5>} .#<syntax:15-interactions from an unsaved editor:3:17 2>}
;; 17

;; partly DEPRECATED : used only with syntax transformers only mode
;; the parsers run at expansion time ; the operators and operands of the user are given back as they are , the names
;; added by the parsers are renamed by ir-macro-transformer in this module


;; ($nfx$ expr) , ($nfx$ op1 e1) , ($nfx$ e1 op1 e2 op ...)
(define-syntax $nfx$
  (ir-macro-transformer
   (lambda (form inject compare)
     (let ((args (cdr form)))
       (!*prec-generic-infix-parser (if (and (pair? args) (null? (cdr args))) (car args) args)
				    (lambda (op a b) (list op a b)))))))

(def (nfx f . r)
    
  ;; 1 argument

  ;; {list(1 2 3)}
  ;; nfx.rkt : nfx : r null , f = (list 1 2 3)
  ;; (list 1 2 3)
  ;; '(1 2 3)

  ;; {(list 1 2 3)}
  ;; nfx.rkt : nfx : r null , f = (list 1 2 3)
  ;; (list 1 2 3)
  ;; '(1 2 3)
  ;; #<eof>

  ;; {#(1 2 3 4)[2]}
  ;; nfx.rkt : nfx : r null , f = ($bracket-apply$ #(1 2 3 4) 2)
  ;; ($bracket-apply$ #(1 2 3 4) 2)
  ;; parse-square-brackets-arguments : args-brackets=(.#<syntax 2>)
  ;; 3
  ;; #<eof>
  (when (null? r)
    ;;(display "nfx.rkt : nfx : r null , f = ") (display f) (newline)
    (return (!*prec-generic-infix-parser-rec-prepare  #;!*prec-generic-infix-parser-rec f ; usefull also for neoteric expressions , see above example
					     (lambda (op a b) (list op a b)))))

  ;; 2 arguments or more
  ;;(display "nfx.rkt : nfx : (cons f r) = ") (display (cons f r)) (newline)

  ;; changed this one for runtime too
  (!*prec-generic-infix-parser-prepare-runtime (cons f r)
					       (lambda (op a b) (list op a b))))





;; this is a version of $nfx$ that call the recursive version of infix/prefix parser of expressions, this is usefull for define+/define
(define-syntax $nfx$-rec
  (ir-macro-transformer
   (lambda (form inject compare)
     (let ((args (cdr form)))
       (!*prec-generic-infix-parser-rec-prepare (if (and (pair? args) (null? (cdr args))) (car args) args)
						(lambda (op a b) (list op a b)))))))

 ; end module


;; (define (foo) 7)

;; (foo)
;; 7

;; (define x  - (foo))

;; x
;; -7

;; (define (bar) -)

;; (bar)
;; #<procedure:->

;; (define z  (bar) (foo))
;; z
;; -7


;; from https://course.dyalog.com/dfns-and-assignment/ :

;; > {2 (lambda (alpha omega) alpha) 3}


;; ($nfx$ 2 (lambda (alpha omega) alpha) 3)
;; 2


;; #<eof>
;; > {2 (lambda (alpha omega) omega) 3}


;; ($nfx$ 2 (lambda (alpha omega) omega) 3)
;; 3


;; > {(lambda (alpha omega) omega) 3}


;; ((lambda (alpha omega) omega) 3)
;; . . ../../../../Applications/Racket v8.14/collects/racket/private/kw.rkt:1260:25: arity mismatch;
;;  the expected number of arguments does not match the given number
;;   expected: 2
;;   given: 1

;; > {2 (lambda (alpha omega) omega)}


;; (2 (lambda (alpha omega) omega))
;; . . ../../../../Applications/Racket v8.14/collects/racket/private/kw.rkt:1260:25: application: not a procedure;
;;  expected a procedure that can be applied to arguments
;;   given: 2
;; >

;; > {2 (lambda (alpha omega) omega) "apl"}


;; ($nfx$ 2 (lambda (alpha omega) omega) "apl")
;; "apl"


;; #<eof>
;; > 



;; https://course.dyalog.com/basic-syntax-and-arithmetic/
;; > (define-overload-existing-operator -)


;; (define-overload-existing-operator -)


;; #<eof>
;; > (define (negate-list L) (map - L))


;; (define (negate-list L) (map - L))


;; #<eof>
;; > (negate-list '(1 -2 3))


;; (negate-list '(1 -2 3))
;; '(-1 2 -3)


;; #<eof>
;; > 	(overload-existing-operator - negate-list (list?))


;; (overload-existing-operator - negate-list (list?))


;; #<eof>
;; > (- 3)


;; (- 3)
;; -3


;; #<eof>
;; > (- '(1 -2 3))


;; (- '(1 -2 3))
;; '(-1 2 -3)


;; #<eof>

;;(define n 7)
;; {1 * (- 2 · (n - 4))}
;; -6


;;{- 2 * (- 2 · (n - 4))}
;; 12

;; {- 2 * (- 2 · (- n 4))}
;; 12

  ) ; end begin
) ; end library
