;; Translated from Scheme+ for Gauche (Scheme+.sld) for s7.
;; Translated from Scheme+ for CHICKEN (Scheme+.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (Scheme+.rkt) for Guile.

;; This file is part of Scheme+

;; Copyright 2023-2025 Damien MATTEI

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

;; version 23.0

;; use: (import (Scheme+))

;; in case of rare bug (only when modifying the language itself, so not for user but developers of Scheme+) like 'undefined something'
;; which is defined and provided remove all the 'compiled' directories from Scheme+ and restart Racket
;; this is not a Scheme+ bug but a Racket bug !


(define-library (Scheme+)

  (import
	(except (except (scheme base) define if) declare)
	(except (scheme case-lambda) declare if)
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
	(except (Scheme+ s7-compat) do)
	(Scheme+ def)
	(except (Scheme+ defun) return return-rec)
	(Scheme+ defvar)
	(Scheme+ def-nfx)
	(Scheme+ declare)
	(Scheme+ block)
	(Scheme+ return)
	(Scheme+ lambda+)
	(Scheme+ slice)
	(Scheme+ bracket-apply)
	(Scheme+ assignment)
	(Scheme+ nfx)
	(Scheme+ if-then-else)
	(Scheme+ for-next-step)
	(Scheme+ condx)
	(Scheme+ while-do)
	(Scheme+ repeat-until)
	(Scheme+ not-equal)
	(Scheme+ exponentiation)
	(Scheme+ bitwise)
	(Scheme+ modulo)
	(Scheme+ multiply)
	(Scheme+ little-greater-or-equal)
	(Scheme+ conjunction)
	(Scheme+ disjunction)
	(Scheme+ square-and-cubic-root)
	(Scheme+ int)
	(Scheme+ overload)
	(Scheme+ infix-with-precedence-to-prefix)
	(Scheme+ operators-list)
	(Scheme+ factorial)
	(only (Scheme+ parser-declarations) declare-postfix-operator declare-prefix-operator declare-literal)
	(Scheme+ type)
	(Scheme+ flonum-fixnum)
	(rename (only (Scheme+ multiply) · ×) (· imported:orig-·) (× imported:orig-×))
	(rename (only (Scheme+ exponentiation) **) (** imported:orig-**))
	(rename (only (Scheme+ not-equal) ≠ <>) (≠ imported:orig-≠) (<> imported:orig-<>))
	(rename (only (scheme base) * - + / expt < > <= >= =) (* imported:orig-*) (- imported:orig--) (+ imported:orig-+) (/ imported:orig-/) (expt imported:orig-expt) (< imported:orig-<) (> imported:orig->) (<= imported:orig-<=) (>= imported:orig->=) (= imported:orig-=))
	(only (Scheme+ range) in-range reversed)
	(only (Scheme+ s7-compat) rest)
	(only (Scheme+ s7-names)
	      fixnum?)
	(only (Scheme+ s7-names)
	      flonum? fx* fx+ fx- fx< fx<= fx= fx> fx>= fxmax fxmin fxnot))

  (export
	λ define-syntax-rule quote-syntax ; CHICKEN : Racket and Guile have them , CHICKEN not (given by s7-compat)
	shape make-array array? array-rank array-start array-end array-ref array-set! ; CHICKEN : the arrays of SRFI 25 that [ ] reads (s7-compat ; Guile and Kawa : in their core)
	def
	defun
	return
	return-rec
	define+
	lambda+
	<+
	+>
	⥆
	⥅
	:+
	|+:|
	declare
	$>
	$+>
	begin-def
	:
	$nfx$
	$bracket-apply$
	$bracket-apply-vector$
	$bracket-apply-string$
	$bracket-apply-vector-natural$
	$bracket-apply-vector-integer$
	$bracket-apply-string-natural$
	$bracket-apply-string-integer$
	$bracket-apply-hash-table$
	$bracket-apply-array$
	$bracket-apply-overloaded$
	<-
	->
	<-vector-vector*
	<-string-string*
	←
	→
	:=
	|=:|
	:=>
	<v
	v>
	⇜
	⇝
	for
	continue
	break
	for-basic
	for-next
	for-basic/break
	for-basic/break-cont
	for/break-cont
	for-each-in
	condx
	repeat
	<>
	≠
	fx≠
	fl≠
	≤
	≥
	**
	%
	<<
	>>
	&
	∣
	^
	·
	×
	~
	√
	∛
	&&
	∣∣
	|\|\|| || ; CHICKEN : the procedure or under its two names (see below)
	int
	!
	overload-procedure
	require-overload-procedure
	define-overload-operator
	overload-operator
	define-overload-existing-operator
	define-overload-existing-operator-annot
	require-overload-operator
	overload-unary-operator
	require-overload-unary-operator
	define-overloaded-operator
	overload-existing-operator
	define-overload-n-ary-associative-operator
	overload-n-ary-operator
	define-overload-existing-n-ary-associative-operator
	define-overload-existing-n-ary-associative-operator-annot
	overload-existing-n-ary-operator
	overload-square-brackets
	require-overload-square-brackets
	find-getter-for-overloaded-square-brackets
	find-setter-for-overloaded-square-brackets
	!*prec-generic-infix-parser-runtime
	infix-operators-lst-for-parser
	declare-postfix-operator
	declare-prefix-operator
	declare-literal
	type
	orig-*
	orig--
	orig-·
	orig-×
	orig-/
	orig-**
	orig-expt
	orig-+
	orig-%
	orig-<
	orig->
	orig-<=
	orig->=
	orig-=
	orig-≠
	orig-<>
	flabs
	flmin
	flmax
	flsin
	flcos
	fltan
	flatan
	flexp
	flsqrt
	fllog
	flexpt
	flfloor
	flceiling
	flround
	fltruncate
	fl+
	fl-
	fl*
	fl/
	fl<
	fl>
	fl<=
	fl>=
	fl=
	fx+
	fx-
	fx*
	fxquotient
	fxmodulo
	fxnot
	fxremainder
	fxabs
	fxmin
	fxmax
	fx->fl
	fx<
	fx>
	fx<=
	fx>=
	fx=
	fl+/fx
	fx/fl+
	fl-/fx
	fx/fl-
	fl*/fx
	fx/fl*
	fl//fx
	fx/fl/
	flmin/fx
	fx/flmin
	fl</fx
	fx/fl<
	fl>/fx
	fx/fl>
	fl<=/fx
	fx/fl<=
	fl>=/fx
	fx/fl>=
	fl=/fx
	fx/fl=
	fl≠/fx
	fx/fl≠
	flonum?
	fixnum?
	ANNOTATION-ON
	ANNOTATION-OFF
	LOOPS-ON
	LOOPS-OFF
	:print-type
	ℕ
	ℤ
	ℝ
	ℚ
	ℂ
	ℝ⁺
	ℤ*
	ℕ*
	
	in-range
	reversed
	rest
	define-overload-procedure
	define-overload-existing-procedure
	overload-existing-procedure
	overload-function
	define-overload-n-arity-operator
	define-overload-existing-n-arity-operator
	overload-n-arity-operator
	overload-existing-n-arity-operator
	when
	unless
	define
	if
	do
	while)

  (begin


;; imported under another name : MIT Scheme does not export them again without a definition
(define orig-· imported:orig-·)
(define orig-× imported:orig-×)
(define orig-** imported:orig-**)
(define orig-≠ imported:orig-≠)
(define orig-<> imported:orig-<>)
(define orig-* imported:orig-*)
(define orig-- imported:orig--)
(define orig-+ imported:orig-+)
(define orig-/ imported:orig-/)
(define orig-expt imported:orig-expt)
(define orig-< imported:orig-<)
(define orig-> imported:orig->)
(define orig-<= imported:orig-<=)
(define orig->= imported:orig->=)
(define orig-= imported:orig-=)
 ; the do of Scheme+ (while-do) is exported

   ; the types nonzero-fixnum? and positive-fixnum? , reserved names


  

   ; end import



  ;; CHICKEN : the version of Scheme+ (in Racket it is read in info.rkt)
  (define version "23.0")

  (define verbose #f) ; otherwise make garbage in curly-infix2prefix4racket
  
  (when verbose
    (newline)
    (display (string-append "Scheme+ v" version " by Damien Mattei.")) (newline)
    (newline))


  


;; Guile : the names of the previous versions of Scheme+ for Guile , kept for the programs written for them

;; the procedure or (∣∣ is U+2223 , | is reserved in Racket) , under its two names : || (written |\|\|| : the symbol of
;; the two characters || , as the reader of SRFI 105 reads it) and || (read by CHICKEN as the empty symbol , as the
;; reader of SRFI 110 reads it , as in Racket) ; CHICKEN : before , only the empty symbol was defined , and not exported
(define |\|\|| ∣∣)
(define || ∣∣)


;; when and unless with definitions allowed in the body : the ones of (Scheme+ racket-compat)



 ; end library


;; note: under Linux and on a PC (french) keyboard superscript characters
;; can be generated with the keystroke sequence: ^ n where n is  a number or sign
;; under MacOS the keystroke sequence is : Command Shift + n (you really need to type + key for superscript)

;; Using the text editor vim, one can produce subscripted and superscripted numbers by using the digraphs control-k-ns for subscription and control-k-nS for superscription, where n is an Arabic numeral.

  ) ; end begin
) ; end library
