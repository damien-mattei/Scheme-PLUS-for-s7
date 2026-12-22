;; Translated from Scheme+ for Gauche (superscript.sld) for s7.
;; Translated from Scheme+ for CHICKEN (superscript.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (superscript.rkt) for Guile.


;; superscript definitions

;; port from scheme+ to scheme

;; Damien MATTEI

;; this code parse only the superscript expressions

(define-library (Scheme+ superscript)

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
	(Scheme+ def-function)
	(Scheme+ operators-list)
	(only (srfi 1)
	      every))

  (export
	string-superscript-number->string-number
	string-replace-chars
	translate-char
	superscript->normal
	string-superscript-number->number
	superscript?
	syntax-superscript-number->number
	generic-superscript-number->number
	superscript-only?
	full-superscript-string)

  (begin


	



 ;; strings



;; note: under Linux and on a PC (french) keyboard superscript characters
;; can be generated with the keystroke sequence: ^ n where n is  a number or sign

;; under Aquamacs and in general use fonts of fixed size Menlo (not Monaco because the superscript chars are at various height!)



;; s7 : the characters of a string are bytes , a superscript is written on 2 or 3 bytes in UTF-8. (characters str) gives the
;; list of the characters of str , each one as a string of its bytes (a byte that begins no character is one alone).
(define (characters str)
  (define n (string-length str))
  (define (next? i) (and (< i n) (<= 128 (char->integer (string-ref str i)) 191)))
  (let loop ((i 0))
    (if (= i n)
	'()
	(let end ((j (+ i 1)))
	  (if (and (next? j) (>= (char->integer (string-ref str i)) 192))
	      (end (+ j 1))
	      (cons (substring str i j) (loop j)))))))

(define (only-characters-of? str authorized)
  (let ((authorized (characters authorized)))
    (and (not (string=? str "")) (every (lambda (c) (member c authorized)) (characters str)))))

(define superscript-string "⁻⁺⁰¹²³⁴⁵⁶⁷⁸⁹") ; super script numbers and signs


;; (superscript? '²)
;; '("²")
(def (superscript? ss-stx) ; test if a syntax (or not) object is a superscript expression of integers numbers positives or not ,alphabetic char existing in superscript
  ;;(display "superscript? : ss-stx=") (display ss-stx)(newline)
  (define sd ss-stx)
  (when (syntax? ss-stx) ; could also be something not syntax,example:  '¹²  
    (set! sd (syntax->datum ss-stx)))
  ;;(display "superscript? : sd=") (display sd) (newline)
  (when (not (symbol? sd)) ; can not remember an example!
    (return #f))
  (define str (symbol->string sd))
  ;;(display "superscript? : str=") (display str) (newline)
  ;;(regexp-match (regexp "^[⁻⁺]*[⁰¹²³⁴⁵⁶⁷⁸⁹]+$") str))
  (only-characters-of? str full-superscript-string))


;; NOT USED FOR NOW AND ERROR
(define (superscript-but-not-operator? ss-stx)
  (define sd ss-stx)
  (when (syntax? ss-stx) ; could also be something not syntax,example:  '¹²  
    (set! sd (syntax->datum ss-stx)))
  (and (superscript? sd)
       (not (member-in-postfix-lst sd)))) ; TODO ERROR: postfix? but operator? above


(def (superscript-only? ss-stx) ; test if a syntax (or not) object is a superscript expression, testing only alphabetic existing superscript
  ;;(display "superscript? : ss-stx=") (display ss-stx)(newline)
  (define sd ss-stx)
  (when (syntax? ss-stx) ; could also be something not syntax,example:  '¹²  
    (set! sd (syntax->datum ss-stx)))
  ;;(display "superscript? : sd=") (display sd) (newline)
  (when (not (symbol? sd)) ; can not remember an example!
    (return #f))
  (define str (symbol->string sd))
  ;;(display "superscript? : str=") (display str) (newline)
  ;;(regexp-match (regexp "^[⁻⁺]*[⁰¹²³⁴⁵⁶⁷⁸⁹]+$") str))
  (only-characters-of? str superscript-only-string))

;; like this with superscript
;; scheme@(guile-user)> (string-subscript-number->string-number "₁₂₃")
;; "123"
(define (string-superscript-number->string-number str)
  (string-replace-chars str superscript-string "-+0123456789"))

(define (syntax-superscript-number->number ss-stx) ; take a syntax as argument
  (string->number (string-superscript-number->string-number (symbol->string (syntax->datum ss-stx)))))

(define (generic-superscript-number->number ss-stx) ; take any argument (syntax or symbol)
  (define sd ss-stx)
  (when (syntax? ss-stx) ; could also be something not syntax,example:  ¹²  
    (set! sd (syntax->datum ss-stx))) ; convert it in datum (number,symbol,....)
  (string->number (string-superscript-number->string-number (symbol->string sd))))

(define (string-superscript-number->number str)
  (string->number (string-superscript-number->string-number str)))


;; scheme@(guile-user)> (string-replace-chars "₁₂₃" "₋₊₀₁₂₃₄₅₆₇₈₉" "-+0123456789")
;; "123"
(define (string-replace-chars str str-before str-after)
  (let ((before (characters str-before)) (after (characters str-after)))
    (apply string-append (map (lambda (c) (translate-char c before after)) (characters str)))))

;; c is a character , a string of one or more bytes ; before and after : lists of characters
(define (translate-char c before after)
  (cond ((or (null? before) (null? after)) c) ; if no match return unchanged the character c
	((string=? c (car before)) (car after))
	(else (translate-char c (cdr before) (cdr after)))))

(define (superscript->normal str)
     (string-replace-chars str full-superscript-string full-normal-string))

(define full-superscript-string (string-append superscript-string ; numbers and signs
                                               ; the commented string below is without ᵀ (once reserved for the transpose of a matrix) , ᵀ is now a superscript letter
					  #;"ᴬᵃᴮᵇᶜᴰᵈᴱᵉᶠᴳᵍᴴʰᴵᶦᴶʲᴷᵏᴸˡᴹᵐᴺⁿᴼᵒᴾᵖᴿʳˢᵗᵁᵘⱽᵛᵂʷˣʸᶻ" "ᴬᵃᴮᵇᶜᴰᵈᴱᵉᶠᴳᵍᴴʰᴵᶦᴶʲᴷᵏᴸˡᴹᵐᴺⁿᴼᵒᴾᵖᴿʳˢᵀᵗᵁᵘⱽᵛᵂʷˣʸᶻ" ; note all letters are not available (ex:C,Q,q...)
					  "⁽⁾"
					  "⸱" ; will be used as decimal separator
					  "*" ; multiplication
					  "·" ; another multiplication symbol
					  "⸍"; division
					  ))


(define full-normal-string (string-append "-+0123456789" ; numbers and signs
                                          ; the commented string below is without T (once reserved for the transpose of a matrix) , T is now used for ᵀ
					  #;"AaBbcDdEefGgHhIiJjKkLlMmNnOoPpRrstUuVvWwxyz" "AaBbcDdEefGgHhIiJjKkLlMmNnOoPpRrsTtUuVvWwxyz" ; note all letters are not available (ex:C,Q,q...)
					  "()"
					  "." ; will be used as decimal separator
					  "*" ; multiplication
					  "·" ; another multiplication symbol
					  "/"; division
					  ))

(define superscript-only-string (string-append superscript-string ; numbers and signs
                                               ; ᵀ is a superscript letter (it was once reserved for the transpose of a matrix)
					  "ᴬᵃᴮᵇᶜᴰᵈᴱᵉᶠᴳᵍᴴʰᴵᶦᴶʲᴷᵏᴸˡᴹᵐᴺⁿᴼᵒᴾᵖᴿʳˢᵀᵗᵁᵘⱽᵛᵂʷˣʸᶻ" ; note all letters are not available (ex:C,Q,q...)
					  "⁽⁾"
					  "⸱" ; will be used as decimal separator
					  ;; "*" ; multiplication is ambiguous (both super and normal script)
					  ;; "·" ; another multiplication symbol (but ambiguous too)
					  "⸍"; division
					  ))






 ; end of module

  ) ; end begin
) ; end library
