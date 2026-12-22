;; Translated from Scheme+ for Gauche (for-next-step.sld) for s7.
;; Translated from Scheme+ for CHICKEN (for-next-step.scm) for MIT Scheme.
;; Translated from Scheme+ for Racket (for-next-step.rkt) for Guile.

;; Copyright 2022-2024 Damien MATTEI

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


;; version 17



(define-library (Scheme+ for-next-step)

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
	(Scheme+ increment)
	(only (Scheme+ return) uses-symbol?)
	(only (Scheme+ return) uses-symbol? escape-syntax)
	(only (Scheme+ s7-names)
	      ir-macro-transformer strip-syntax))

  (export
	for
	continue
	break
	for-basic
	for-next
	for-basic/break
	for-basic/break-cont
	for/break-cont
	for-each-in
	register-scheme+-in-range! ; used by the module range
	scheme+-in-range?)

  (begin



  

  



;; > (for-basic ((k 5)) (display k) (newline))
;; 0
;; 1
;; 2
;; 3
;; 4
;; 5


;; > (for-basic (k 0 10) (display k) (newline))
;; 0
;; 1
;; 2
;; 3
;; 4
;; 5
;; 6
;; 7
;; 8
;; 9
;; 10
;; '()

;; > (for-basic (k 0 10 3) (display k) (newline) (newline) (for-basic (j 0 3) (display j) (newline)) (newline))
;; 0

;; 0
;; 1
;; 2
;; 3

;; 3

;; 0
;; 1
;; 2
;; 3

;; 6

;; 0
;; 1
;; 2
;; 3

;; 9

;; 0
;; 1
;; 2
;; 3

;; '()
;;

;; DEPRECATED
(define-syntax for-basic
  
  (syntax-rules ()

    ;; ((_ ((i to)) b1 ...) ;; for old compatibility
     
    ;;  (let loop ((i 0))
    ;;    (when (< i to)
    ;; 	     b1 ...
    ;; 	     (loop (incf i)))))
    
    ((_ (i to) b1 ...)
     
     (let loop ((i 0))
       (when (< i to)
	     b1 ...
	     (loop (incf i)))))

    
    
    ((_ (i from to) b1 ...)

     (let loop ((i from))
       (when (<= i to)
	     (let () ;; why only this one have let ?
	       b1 ...)
	     (loop (incf i)))))
    
    ((_ (i from to step) b1 ...)
     
     (let loop ((i from))
       (when (<= i to)
	     b1 ...
	     (loop (+ i step)))))))


;; (for-next k = 0 to 10  (display k) (newline))
;; 0
;; 1
;; 2
;; 3
;; 4
;; 5
;; 6
;; 7
;; 8
;; 9
;; 10
;; > (for-next k = 0 to 5 step 2 (display k) (newline))
;; 0
;; 2
;; 4
;; > (for-next (k = 0 to 5 step 2) (display k) (newline))
;; 0
;; 2
;; 4
;; > (for-next (k = 0 to 5) (display k) (newline))
;; 0
;; 1
;; 2
;; 3
;; 4
;; 5
;; > 
;; DEPRECATED
(define-syntax for-next
  
  (syntax-rules (= to step)


    ;; The patterns are matched top down (the one with step must be before others patterns)
    ((for-next i = start to finish step inc b1 ...)
     
     (let loop ((i start))
       (when (<= i finish)
	     b1 ...
	     (loop (+ i inc)))))

    
    ((for-next i = start to finish b1 ...)

     (let loop ((i start))
       (when (<= i finish)
	     b1 ...
	     (loop (incf i)))))
    
   
    
    ((for-next (i = start to finish) b1 ...)

     (let loop ((i start))
       (when (<= i finish)
	     b1 ...
	     (loop (incf i)))))
    
    ((for-next (i = start to finish step inc) b1 ...)
     
     (let loop ((i start))
       (when (<= i finish)
	     b1 ...
	     (loop (+ i inc)))))))

;; deprecated
;; (define-syntax for-next-step
;;   (syntax-rules (= to step)
    
;;     ((for-next-step i = start to finish step inc b1 ...)
     
;;      (let loop ((i start))
;;        (when (<= i finish)
;; 	     b1 ...
;; 	     (loop (+ i inc)))))))


;; > (for-basic/break breaky (i 1 4) (for-basic/break breakable (j 1 2) (display-nl i)))
;; 1
;; 1
;; 2
;; 2
;; 3
;; 3
;; 4
;; 4
;; > (for-basic/break breaky (i 1 4) (for-basic/break breakable (j 1 2) (display-nl i) (when (= i 2) (breakable))))
;; 1
;; 1
;; 2
;; 3
;; 3
;; 4
;; 4
;; > (for-basic/break breaky (i 1 4) (for-basic/break breakable (j 1 2) (display-nl i) (when (= i 2) (breaky))))
;; 1
;; 1
;; 2
;; >
;; > (define x 0)
;; > (for-basic/break breaky (i 1 3) (set! x i) )
;; > x
;; 3
;;
;;  (for-basic/break breaky (i 1 3) (if (= i 3)  (breaky i) '()) )
;; 3

;; (for-basic/break breaky (i 1 3) (display i) (newline) (if (= i 2)  (begin (breaky i)) '()) )
;; 1
;; 2
;; $3 = 2
;; DEPRECATED
(define-syntax for-basic/break
  (syntax-rules ()
    ((_ <break-id> (i from to) b1 ...)
     (call-with-exit (lambda (<break-id>)
		(let loop ((i from))
        	  (when (<= i to)
			;;(begin b1 ...
			b1 ...
			(loop (incf i)))))))));)

;; scheme@(guile-user)>  (for-basic/break-cont break continue (i 1 3) (display i) (newline) (if (= i 2)  (begin (continue) (break)) '()) )
;; 1
;; 2
;; 3
;; DEPRECATED
(define-syntax for-basic/break-cont
  (syntax-rules ()
    ((_ <break-id> <continue-id> (i from to) b1 ...)
     (call-with-exit (lambda (<break-id>)
		(let loop ((i from))
        	  (when (<= i to)
			(call-with-exit (lambda (<continue-id>) b1 ...))
			(loop (incf i)))))))))


;; scheme@(guile-user)> (for ({i <+ 0} {i < 5} (incf i)) (display i) (newline))
;; 0
;; 1
;; 2
;; 3
;; 4

;; scheme@(guile-user)> (for ({i <+ 0} {i < 5} {i <- {i + 1}}) (display i) (newline))
;; 0
;; 1
;; 2
;; 3
;; 4

;;  (for ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7} (display x) (newline))
;; 7
;; 7
;; 7
;; 7
;; 7
;; (define-syntax for
  
;;   (syntax-rules ()
    
;;     ((_ (init test incrmt) b1 ...)

;;        (let ()
;; 	 init
;; 	 (let loop ()
;; 	   (when test
;; 		 ;;(let ()
;; 		   b1 ...
;; 		   incrmt
;; 		   (loop)))))));)


;; scheme@(guile-user)> (for/break-cont break continue ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7} (display x) (newline))
;; 7
;; 7
;; 7
;; 7
;; 7

;; scheme@(guile-user)> (for/break-cont break continue ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7} (display x) (newline) (break))
;; 7

;; scheme@(guile-user)> (for/break-cont break continue ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7} (continue) (display x) (newline) (break))
;; perheaps not usefull DEPRECATED? but compatible with R6RS and R5RS
(define-syntax for/break-cont
  
  (syntax-rules ()
    
    ((_ <break-id> <continue-id> (init test incrmt) b1 ...)

     (call-with-exit (lambda (<break-id>)
		(let ()
		  init
		  (let loop ()
		    (when test
			  (call-with-exit (lambda (<continue-id>) b1 ...))
			  incrmt
			  (loop)))))))))



;; scheme@(guile-user)> (for ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7} (display x) (newline) (break))
;; 7
;; scheme@(guile-user)> (for ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7} (continue) (display x) (newline) (break))
;; scheme@(guile-user)>

;; (for ({k <+ 0} {k < 3} {k <- {k + 1}})
;;      (display k)
;;      (newline)
;;      (for ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7}
;; 	  (display x)
;; 	  (newline)
;; 	  (break))
;;      (newline))

;; 0
;; 7

;; 1
;; 7

;; 2
;; 7

;; does not works as expected (break is from srfi-1)
;; (for ({k <+ 0} {k < 3} {k <- {k + 1}})
;;      (display k)
;;      (break even? '(3 1 4 1 5 9))
;;      (newline)
;;      (continue)
;;      (for ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7}
;; 	  (display x)
;; 	  (newline)
;; 	  (break))
;;      (newline))

;; 0
;; 1
;; 2

;; (define-syntax for
  
;;   (lambda (stx)
;;     (syntax-case stx ()
;;       ((kwd (init test incrmt) body ...)
	  
;;        (with-syntax
;; 	((BREAK (datum->syntax #'kwd 'break))
;; 	 (CONTINUE (datum->syntax #'kwd 'continue)))

;; 	#`(call-with-exit
;; 	   (lambda (escape)
;; 	     (let-syntax
;; 		 ((BREAK (identifier-syntax (escape))))
;; 	       init
;; 	       (let loop ()
;; 		 (when test

;; 		       #,#'(call-with-exit
;; 			    (lambda (next)
;; 			      (let-syntax
;; 				  ((CONTINUE (identifier-syntax (next))))
;; 				body ...)))
			  
;; 		       incrmt
;; 		       (loop)))))))))))


;; note: may require the specific 'when (that allows inner definitions)

;; below syntax is incompatible with SRFI-105 implementation for Racket: not sure why ?!
;; (define-syntax for
;;   (lambda (stx)
;;     (syntax-case stx ()
;;       ((kwd (init test incrmt) body ...)
;;        (with-syntax ((BREAK (datum->syntax #'kwd 'break))
;; 		     (CONTINUE (datum->syntax #'kwd 'continue)))
;; 		    #'(call-with-exit
;; 		       (lambda (escape)
;; 			 (let-syntax ((BREAK (identifier-syntax (escape))))
;; 			   init
;; 			   (let loop ()
;; 			     (when test
;; 				   (call-with-exit
;; 				    (lambda (next)
;; 				      (let-syntax ((CONTINUE (identifier-syntax (next))))
;; 					body ...)))
;; 				   incrmt
;; 				   (loop)))))))))))




;; insert in header in Racket:
;; (require (for-syntax r6rs/private/base-for-syntax))

;; this version is used:
;; (for ({i <+ 0} {i < 5} {i <- {i + 1}}) {x <+ 7} (display i) (newline) )
;; 0
;; 1
;; 2
;; 3
;; 4

;; (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (newline) )
;; 0
;; 1
;; 2
;; 3
;; 4

;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (continue) (newline) )
;;012340

;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (newline) (break))
;;0

;; version that work but which dit useless job with res not returning something interesting !
;; (define-syntax for
;;    (lambda (stx)
;;      (syntax-case stx ()
;;        ((kwd (init test incrmt) body ...)
;;         (with-syntax ((BREAK (datum->syntax (syntax kwd) 'break))
;;                       (CONTINUE (datum->syntax (syntax kwd) 'continue)))
;; 		     (syntax
;; 		      (call-with-exit
;; 		       (lambda (escape)
;; 			 (let-syntax ((BREAK (identifier-syntax (escape))))
;; 			   init
;; 			   (let loop ((res 0)) ;; now we will return a result at the end if no break but if we continue? what happens?
;; 			     (if test
;; 				 (begin
;; 				   (call-with-exit
;; 				    (lambda (next)
;; 				      (set! res (let-syntax ((CONTINUE (identifier-syntax (next))))
;; 						  (let () ;; allow definitions
;; 						    body ...)))))
;; 				   incrmt
;; 				   (loop res)) ; end begin
;; 				 res) ; little problem: res = 0 is returned ,seems not modified ?!
;; 			     ))))
;; 		      ) ;; close syntax
		     
;; 		     )))))




;; Welcome to DrRacket, version 8.14 [cs].
;; Language: racket, with debugging; memory limit: 8192 MB.
;; > (require Scheme+/for-next-step)
;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (newline) (break i))
;; 0
;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (newline) (break))
;; 0
;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (continue) (newline) )
;; 01234
;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (newline) )
;; 0
;; 1
;; 2
;; 3
;; 4

;; this version no more try to return silly things !
;; (define-syntax for
;;    (lambda (stx)
;;      (syntax-case stx ()
;;        ((kwd (init test incrmt) body ...)
	
;;         (with-syntax ((BREAK (datum->syntax (syntax kwd) 'break))
;;                       (CONTINUE (datum->syntax (syntax kwd) 'continue)))
	  
;; 		     (syntax
;; 		      (call-with-exit
;; 		       (lambda (escape)
;; 			 (let-syntax ((BREAK (identifier-syntax (escape))))
;; 			   init
;; 			   (let loop ()
;; 			     (when test
;; 			       (call-with-exit
;; 				(lambda (next)
;; 				  (let-syntax ((CONTINUE (identifier-syntax (next))))
;; 				    (let () ;; allow definitions
;; 				      body ...)))) ; end call/cc
;; 			       incrmt
;; 			       (loop))) ; end let loop
;; 			   ))))) ;; close with-syntax
;; 	))))




;; Welcome to DrRacket, version 8.14 [cs].
;; Language: racket, with debugging; memory limit: 8192 MB.
;; > (require Scheme+/for-next-step)
;; > (define res (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (newline) (when (= i 2) (break i))))
;; 0
;; 1
;; 2
;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (newline) )
;; 0
;; 1
;; 2
;; 3
;; 4
;; > (for ((define i 0) (< i 5) (set! i (+ i 1))) (define x 7) (display i) (continue) (newline) )
;; 01234
;; > res
;; 2
;; > 
;; the call/cc of break and continue in every loop (6,5 times slower than a do) , replaced by the for below
#;(define-syntax for
  
  (lambda (stx)
    
    (syntax-case stx ()
      
      ((_ (init test incrmt) body ...)
       
       (with-syntax ((BREAK (datum->syntax stx 'break))
                     (CONTINUE (datum->syntax stx 'continue)))
     (syntax
      (call-with-exit
       (lambda (escape)
         (let ((BREAK escape))
           init
           (let loop ()
         (when test
           (call-with-exit
            (lambda (next)
              (let ((CONTINUE next))
            (let () ;; allow definitions
              body ...)))) ; end call/cc
           incrmt
           (loop))) ; end let loop
           ))))) ;; close with-syntax
       ))))



;; the symbol sym is written in the datum d (as in def.rkt) : the call/cc of break and continue are made only when
;; they are used (a break or a continue produced by another macro of the loop is not seen)
;; uses-symbol? (of (Scheme+ return)) runs at expansion time


;; (for (init test incrmt) body ...) : break and continue are bound (inject) in the loop , only when they are used ; the
;; call/cc of break and of continue are made only then
(define-syntax for
  (ir-macro-transformer
   (lambda (form inject compare)
     (let* ((head (cadr form))
	    (init (car head))
	    (test (cadr head))
	    (incrmt (caddr head))
	    (body (cddr form))
	    (break (inject 'break))
	    (continue (inject 'continue))
	    (body-code (if (uses-symbol? 'continue (strip-syntax body))
			   `(call-with-exit
			     (lambda (next)
			       (let-syntax (,(escape-syntax continue 'next))
				 (let () ;; allow definitions
				   ,@body))))
			   `(let () ;; allow definitions
			      ,@body))))
       (if (uses-symbol? 'break (strip-syntax (cons head body)))
	   `(call-with-exit
	     (lambda (escape)
	       (let-syntax (,(escape-syntax break 'escape))
		 ,init
		 (let loop ()
		   (when ,test
		     ,body-code
		     ,incrmt
		     (loop))))))
	   `(let ()
	      ,init
	      (let loop ()
		(when ,test
		  ,body-code
		  ,incrmt
		  (loop)))))))))

;; out of a for loop : an error at expansion time (a syntax parameter in Racket and Guile)
(define-syntax break
  (syntax-rules ()
    ((_ . args) (syntax-error "break: can only be used inside for"))))

(define-syntax continue
  (syntax-rules ()
    ((_ . args) (syntax-error "continue: can only be used inside for"))))


;; (for-each-in (i (in-range ...)) body ...) and (for-each-in (i (reversed (in-range a [b]))) body ...) are counting
;; loops : the list of the in-range of Scheme+ is not built (Guile , measured 2026-11-18 : in-range and reverse were the
;; first costs of the back propagation program , with the garbage collection of these lists). The arguments of in-range
;; are computed once , each turn has its own variable i (as with for-each) , and in-range must be the one of Scheme+
;; (a procedure in-range of the program is called as before). Any other sequence : for-each.
;;
;; CHICKEN (as Kawa) : the module range imports this module , and CHICKEN can not tell at expansion time which module
;; gives a name (Guile used syntax-local-binding and resolve-module) : the names in-range and reversed are recognized at
;; expansion time , and the procedures are checked at run time , once by loop : range records its in-range here when it
;; is loaded (register-scheme+-in-range!) , reversed is reverse. The body is one procedure , called by the counting loop
;; or given to for-each.

(define scheme+-in-range-cell (vector #f)) ; the in-range of Scheme+ , recorded by the module range

(define (register-scheme+-in-range! p) (vector-set! scheme+-in-range-cell 0 p))

(define (scheme+-in-range? p) (and p (eq? p (vector-ref scheme+-in-range-cell 0))))

(define-syntax for-each-in
  (ir-macro-transformer
   (lambda (form inject compare)
     (let* ((spec (cadr form))
	    (i (car spec))
	    (seq (cadr spec))
	    (stmts (cddr form))
	    (named? (lambda (x name) (and (symbol? x) (eq? (strip-syntax x) name)))))
       (cond
	;; (for-each-in (i (reversed (in-range . args))) stmt ...)
	((and (pair? seq) (named? (car seq) 'reversed) (pair? (cdr seq)) (pair? (cadr seq))
	      (named? (car (cadr seq)) 'in-range))
	 (let ((rev (car seq)) (r (car (cadr seq))) (args (cdr (cadr seq))))
	   `(let ((g ,rev) (f ,r) (vals (list ,@args)) (body (lambda (,i) ,@stmts)))
	      (if (and (eq? g reverse) (scheme+-in-range? f) (pair? vals) (<= (length vals) 2))
		  (let ((s (if (null? (cdr vals)) 0 (car vals)))
			(e (if (null? (cdr vals)) (car vals) (cadr vals))))
		    (let loop ((k (- e 1)))
		      (when (>= k s)
			(body k)
			(loop (- k 1)))))
		  (for-each body (g (apply f vals)))))))
	;; (for-each-in (i (in-range . args)) stmt ...)
	((and (pair? seq) (named? (car seq) 'in-range))
	 (let ((r (car seq)) (args (cdr seq)))
	   `(let ((f ,r) (vals (list ,@args)) (body (lambda (,i) ,@stmts)))
	      (if (and (scheme+-in-range? f) (pair? vals) (<= (length vals) 3))
		  (let* ((n (length vals))
			 (s (if (= n 1) 0 (car vals)))
			 (e (if (= n 1) (car vals) (cadr vals)))
			 (d (if (= n 3) (caddr vals) 1)))
		    (let loop ((k s))
		      (when (if (> d 0) (< k e) (> k e))
			(body k)
			(loop (+ k d)))))
		  (for-each body (apply f vals))))))
	(else
	 `(for-each (lambda (,i) ,@stmts) ,seq)))))))

 ; end library

  ) ; end begin
) ; end library
