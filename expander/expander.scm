;; expander.scm
;; s7 version , written for Scheme+ for s7 (not translated from Gauche)
;;
;; An expander of R7RS , with hygiene , written in s7. s7 has only define-macro : no hygiene , and the macro is expanded again at
;; each evaluation (1000 turns of a loop : 1000 expansions). The macros of Scheme+ can not stay in a program : this expander
;; reads the libraries (define-library) and the programs , expands all their macros , and gives plain s7 code :
;;
;; - an identifier is a symbol ; a name added by a macro is an alias , a new symbol kept in x:aliases with its name and the
;;   environment of the macro (the hygiene) ;
;; - an environment is a frame #(frame ((identifier . meaning) ...) next) or the top of a library or a program
;;   #(top table library-name counter) ; the meaning of an identifier is #(var name state environment) , #(special name procedure) ,
;;   #(macro transformer environment source) , or the symbol itself when it is not bound ;
;; - each local variable is a new symbol until the end , then x:finish gives it a name that hides no other name used in the form ;
;; (cond-expand is never written after a parenthesis here : the reader of s7 would expand it , in a datum too)
;; - the macros are syntax-rules and er-macro-transformer , and the syntax parameters of Racket : define-syntax-parameter ,
;;   syntax-parameterize (the return of def) ;
;; - a global variable of the library (a b) is a.b/name , the one of a program keeps its name , or is user:name when s7 or
;;   Scheme+ already defines this name (the procedures of s7 are never modified).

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

(define (x:error message . args) (apply error 'syntax-error (string-append "~A" (apply string-append (map (lambda (a) " ~S") args))) message (map x:strip args)))


;; ---------- identifiers and environments

(define x:locals (make-hash-table 4096 eq?)) ; the symbol of a local variable -> its name in the source

(define (x:alias symbol env)
  (let ((a (gensym (symbol->string (x:base symbol)))))
    (hash-table-set! x:aliases a (cons symbol env))
    a))

(define (x:top name) (vector 'top (make-hash-table 256 eq?) name 0))
(define (x:frame env) (vector 'frame () env))
(define (x:top? env) (eq? (vector-ref env 0) 'top))
(define (x:top-of env) (if (x:top? env) env (x:top-of (vector-ref env 2))))
(define (x:bind! env id meaning)
  (if (x:top? env)
      (hash-table-set! (vector-ref env 1) id meaning)
      (vector-set! env 1 (cons (cons id meaning) (vector-ref env 1)))))

;; the meaning of an identifier ; receiver gets it and the top where the search ended
(define (x:search id env receiver)
  (let loop ((id id) (e env))
    (if (x:top? e)
	(let ((m (hash-table-ref (vector-ref e 1) id)))
	  (if m
	      (receiver m id e)
	      (let ((a (hash-table-ref x:aliases id))) (if a (loop (car a) (cdr a)) (receiver id id e)))))
	(let ((p (assq id (vector-ref e 1)))) (if p (receiver (cdr p) id e) (loop id (vector-ref e 2)))))))
(define (x:lookup id env) (x:search id env (lambda (m id top) m)))

(define (x:same? a env-a b env-b) (and (symbol? a) (symbol? b) (eq? (x:lookup a env-a) (x:lookup b env-b))))

(define (x:kind m) (and (vector? m) (vector-ref m 0)))
(define (x:special? m name) (and (vector? m) (eq? (vector-ref m 0) 'special) (eq? (vector-ref m 1) name)))
(define (x:is? id name env) (and (symbol? id) (let ((m (x:lookup id env))) (if (symbol? m) (eq? m name) (x:special? m name)))))

;; a local variable , bound in the frame env ; gives its symbol
(define (x:local! id env)
  (if (not (symbol? id)) (x:error "not an identifier:" id))
  (let ((v (gensym "v")))
    (hash-table-set! x:locals v (x:base id))
    (x:bind! env id (vector 'var v 'local env))
    v))

;; the symbol of a global variable of the top env
(define (x:global-name id env)
  (let* ((library (vector-ref env 2)) (name (symbol->string (x:base id)))
	 (name (if (hash-table-ref x:aliases id) ; defined by a macro : another variable than the one of the user
		   (begin (vector-set! env 3 (+ (vector-ref env 3) 1)) (string-append name "%" (number->string (vector-ref env 3))))
		   name)))
    (cond (library
	   (let* ((s (string-append (x:library-prefix library) name)) (global (string->symbol s))) (if (keyword? global) (string->symbol (string-append s "%")) (x:readable global))))
	  ((or (keyword? (string->symbol name)) (defined? (string->symbol name) (rootlet))) (string->symbol (string-append "user:" name (if (char=? (name (- (length name) 1)) #\:) "%" ""))))
	  (else (x:readable (string->symbol name))))))
(define (x:library-prefix library)
  (string-append (r7:string-join (map (lambda (x) (if (symbol? x) (symbol->string x) (number->string x))) library) ".") "/"))

(define (x:global! id env) ; the variable id defined at the top env
  (let ((m (hash-table-ref (vector-ref env 1) id)))
    (if (and (eq? (x:kind m) 'var) (eq? (vector-ref m 3) env)) ; already defined , or used before (not imported)
	(begin (vector-set! m 2 'defined) (vector-ref m 1))
	(let ((name (x:global-name id env)))
	  (x:bind! env id (vector 'var name 'defined env))
	  name))))

;; a variable used : its symbol. A name that is not bound yet is a variable of the top , defined later
(define (x:reference id env)
  (x:search id env
    (lambda (m id top)
      (cond ((symbol? m)
	     (if (eq? (vector-ref top 2) 's7)
		 m
		 (let ((name (x:global-name id top))) (x:bind! top id (vector 'var name 'used top)) name)))
	    ((eq? (vector-ref m 0) 'var) (vector-ref m 1))
	    (else (x:error "a macro or a keyword used as a variable:" id))))))


;; ---------- the forms that the evaluator of s7 runs faster , written in place of others that give the same result (the local
;; variables have all different names here : no variable can hide another one)
;;  - the definitions of a body are written as nested let , as long as their value names neither the variable itself nor one
;;    defined later (a recursive procedure stays a definition) : 1.6 times faster in a loop
;;  - (let () e ...) without definition is written (begin e ...)
;;  - (cond (test e ...) (else e ...)) is written (if test (begin e ...) (begin e ...))
;;  - (let* ((v e) ...) ...) , where no value uses a variable of the let* and all the values are without effect , is written with let
;;  - (let ((v e)) (f ... v ...)) , where v is used once and all is made of operations without effect : (f ... e ...)

(define x:pure-operations
  '(+ - * / = < > <= >= quotient remainder modulo not zero? abs min max exact->inexact sqrt exp log sin cos atan vector-ref car cdr eq? even? odd? if))
(define (x:occurs v x) ; how many times
  (cond ((eq? x v) 1)
	((pair? x) (if (eq? (car x) 'quote) 0 (let loop ((x x) (n 0)) (cond ((pair? x) (loop (cdr x) (+ n (x:occurs v (car x))))) ((eq? x v) (+ n 1)) (else n)))))
	(else 0)))
(define (x:occurs? v x)
  (cond ((pair? x) (and (not (eq? (car x) 'quote)) (let loop ((x x)) (if (pair? x) (or (x:occurs? v (car x)) (loop (cdr x))) (eq? x v)))))
	(else (eq? x v))))
(define (x:pure? x)
  (or (not (pair? x))
      (eq? (car x) 'quote)
      (and (memq (car x) x:pure-operations) (r7:every1 x:pure? (cdr x)))))

(define (x:faster x)
  (if (or (not (pair? x)) (eq? (car x) 'quote))
      x
      (let ((x (let loop ((l x)) (if (pair? l) (cons (x:faster (car l)) (loop (cdr l))) l))))
	(case (car x)
	  ((lambda define let*)
	   (let ((x (if (and (pair? (cdr x)) (pair? (cddr x)) (pair? (cdddr x))) (x:faster-body x 2) x)))
	     (if (and (eq? (car x) 'let*) (x:independent? (cadr x))) (cons 'let (cdr x)) x)))
	  ((let)
	   (cond ((not (and (pair? (cdr x)) (pair? (cddr x)))) x)
		 ((and (symbol? (cadr x)) (not (null? (cadr x)))) (if (pair? (cdddr x)) (x:faster-body x 3) x))
		 (else
		  (let ((x (if (pair? (cdddr x)) (x:faster-body x 2) x)))
		    (cond ((and (null? (cadr x)) (null? (cdddr x))) (caddr x)) ; (let () e)
			  ((and (null? (cadr x)) (not (r7:any x:definition? (cddr x)))) (cons 'begin (cddr x))) ; 1.2 times faster in a loop
			  ((and (pair? (cadr x)) (null? (cdadr x)) (null? (cdddr x))) (x:faster-call x))
			  (else x))))))
	  ((cond)
	   (if (and (= (length x) 3) (pair? (cdadr x)) (not (eq? (cadadr x) '=>)) (eq? (car (caddr x)) 'else))
	       (list 'if (caadr x) (x:begin (cdadr x)) (x:begin (cdr (caddr x))))
	       x))
	  (else x)))))
(define (x:independent? bindings) ; of a let*
  (and (pair? bindings)
       (r7:every1 (lambda (b) (and (x:pure? (cadr b)) (not (r7:any (lambda (c) (x:occurs? (car c) (cadr b))) bindings)))) bindings)))
(define (x:definition? f) (and (pair? f) (memq (car f) '(define define* define-macro begin)) #t))
(define (x:begin forms) (if (null? (cdr forms)) (car forms) (cons 'begin forms)))
(define (x:faster-call x) ; (let ((v e)) (f ... v ...))
  (let ((v (caar (cadr x))) (e (cadar (cadr x))) (call (caddr x)))
    (if (and (pair? call) (symbol? (car call)) (hash-table-ref x:locals (car call)) (memq v (cdr call)) (x:pure? e) (r7:every1 x:pure? (cdr call)) (= (x:occurs v (cdr call)) 1))
	(map (lambda (a) (if (eq? a v) e a)) call)
	x)))
(define (x:faster-body x n) ; the n first elements , then the body
  (if (r7:any (lambda (f) (and (pair? f) (eq? (car f) 'define))) (list-tail x n))
      (append (let head ((l x) (n n)) (if (= n 0) () (cons (car l) (head (cdr l) (- n 1))))) (x:nested (list-tail x n) ()))
      x))
(define (x:nested forms outer) ; outer : the forms kept before in the bodies around this one
  (define (name f) (let ((v (cadr f))) (if (pair? v) (car v) v)))
  (define (value f) (if (pair? (cadr f)) (cons 'lambda (cons (cdadr f) (cddr f))) (caddr f)))
  (define (definition? f) (and (pair? f) (eq? (car f) 'define)))
  (let loop ((forms forms) (before ())) ; before : the forms kept , the last one first
    (cond ((null? forms) (reverse before))
	  ((and (definition? (car forms)) (pair? (cdr forms)))
	   (let* ((v (name (car forms))) (e (value (car forms))) (later (r7:filter definition? (cdr forms))))
	     (if (or (x:occurs? v e) (r7:any (lambda (f) (x:occurs? (name f) e)) later) (let ((names (cons v (map name later)))) ; a definition kept before that names a later one : both stay in the same body
		       (define (names-one? f) (r7:any (lambda (v) (x:occurs? v f)) names))
		       (or (r7:any names-one? before) (r7:any names-one? outer))))
		 (loop (cdr forms) (cons (car forms) before))
		 (append (reverse before) (list (let ((inside (cons 'let (cons (list (list v e)) (x:nested (cdr forms) (append before outer)))))) (if (null? (cdddr inside)) (x:faster-call inside) inside)))))))
	  (else (loop (cdr forms) (cons (car forms) before))))))


;; ---------- the loops of the annotation (SRFI-105/loops) :
;;   (let ((sum 0.0)) (let loop (($sum$ sum) (k 0)) (if (< k n) (loop ... ...) (set! sum $sum$))) rest ...)
;; is written (let ((sum (let loop (($sum$ 0.0) (k 0)) (if (< k n) (loop ... ...) $sum$)))) rest ...) : without the assignment , 1.2
;; to 1.3 times faster. A loop is (let name (binding ...) (if test then else)) , where one branch is the exit , that only assigns
;; variables , and the other one calls the loop in tail positions.
;;  - x:dead-stores : an assignment of the exit to a variable that is not used any more is taken away ;
;;  - x:direct-loops : the exit gives the value of its only variable ; (if (not c) a b) is written (if c b a) ;
;;  - x:when-loop : a loop without result is written with when ;
;;  - x:stores-outside : the only assignment of the exit , when it is still there , is written around the loop

(define (x:loop-exit x) ; (exit . other branch) of a loop , or #f
  (and (pair? x) (eq? (car x) 'let) (pair? (cdr x)) (symbol? (cadr x)) (not (null? (cadr x))) (= (length x) 4)
       (let ((name (cadr x)) (body (cadddr x)))
	 (define (stores? e)
	   (and (pair? e)
		(or (and (eq? (car e) 'set!) (symbol? (caddr e)))
		    (and (eq? (car e) 'begin) (pair? (cdr e)) (r7:every1 (lambda (e) (and (pair? e) (eq? (car e) 'set!) (symbol? (caddr e)))) (cdr e))))))
	 (and (pair? body) (eq? (car body) 'if) (= (length body) 4) (not (x:occurs? name (cadr body)))
	      (cond ((and (stores? (cadddr body)) (x:tail-calls? name (caddr body))) (cons (cadddr body) (caddr body)))
		    ((and (stores? (caddr body)) (x:tail-calls? name (cadddr body))) (cons (caddr body) (cadddr body)))
		    (else #f))))))
(define (x:tail-calls? name x) ; is name only called , in tail positions , and is each end of x a call of name ?
  (define (absent? x) (not (x:occurs? name x)))
  (define (all-but-last l) (or (null? (cdr l)) (and (absent? (car l)) (all-but-last (cdr l)))))
  (define (last l) (if (null? (cdr l)) (car l) (last (cdr l))))
  (and (pair? x)
       (cond ((eq? (car x) name) (absent? (cdr x)))
	     ((eq? (car x) 'if) (and (= (length x) 4) (absent? (cadr x)) (x:tail-calls? name (caddr x)) (x:tail-calls? name (cadddr x))))
	     ((eq? (car x) 'begin) (and (pair? (cdr x)) (all-but-last (cdr x)) (x:tail-calls? name (last (cdr x)))))
	     ((eq? (car x) 'let) (and (pair? (cdr x)) (pair? (cadr x)) (pair? (cddr x)) (absent? (cadr x)) (all-but-last (cddr x)) (x:tail-calls? name (last (cddr x)))))
	     (else #f))))
(define (x:stores exit) (if (eq? (car exit) 'begin) (cdr exit) (list exit)))
(define (x:with-exit loop exit new) ; the loop with an other exit
  (let ((body (cadddr loop)))
    (list 'let (cadr loop) (caddr loop) (cons 'if (cons (cadr body) (map (lambda (e) (if (eq? e exit) new e)) (cddr body)))))))

;; body : a list of forms , where v is bound ; the loop that assigns v is searched where it runs once for each v
(define (x:drop-store v body)
  (define total (x:occurs v body))
  (define (search x) ; the new x , or #f
    (and (pair? x) (x:occurs? v x)
	 (let ((e (x:loop-exit x)))
	   (if e
	       (let* ((stores (x:stores (car e))) (rest (r7:filter (lambda (s) (not (eq? (cadr s) v))) stores)))
		 (and (pair? rest) (= (length rest) (- (length stores) 1)) (= total (+ 1 (x:occurs v (caddr x))))
		      (r7:every1 (lambda (b) (or (x:pure? (cadr b)) (not (x:occurs? v (cadr b))))) (caddr x)) ; not kept by a lambda
		      (x:with-exit x (car e) (x:begin rest))))
	       (case (car x)
		 ((begin) (let ((l (search-one (cdr x)))) (and l (cons 'begin l))))
		 ((let) (and (pair? (cdr x)) (pair? (cadr x)) (let ((l (search-one (cddr x)))) (and l (cons 'let (cons (cadr x) l))))))
		 (else #f))))))
  (define (search-one l) ; in one form of a list
    (and (pair? l) (let ((y (search (car l)))) (if y (cons y (cdr l)) (let ((r (search-one (cdr l)))) (and r (cons (car l) r)))))))
  (or (search-one body) body))
(define (x:dead-stores x assigned)
  (define (drop vs body) (if (pair? vs) (drop (cdr vs) (if (and (symbol? (car vs)) (hash-table-ref assigned (car vs))) (x:drop-store (car vs) body) body)) body))
  (if (or (not (pair? x)) (eq? (car x) 'quote))
      x
      (let ((x (case (car x)
		 ((lambda) (if (and (pair? (cdr x)) (pair? (cddr x))) (cons 'lambda (cons (cadr x) (drop (cadr x) (cddr x)))) x))
		 ((define) (if (and (pair? (cdr x)) (pair? (cadr x))) (cons 'define (cons (cadr x) (drop (cdadr x) (cddr x)))) x))
		 ((let) (if (and (pair? (cdr x)) (pair? (cadr x)) (r7:every1 pair? (cadr x))) (cons 'let (cons (cadr x) (drop (map car (cadr x)) (cddr x)))) x))
		 (else x))))
	(let loop ((l x)) (if (pair? l) (cons (x:dead-stores (car l) assigned) (loop (cdr l))) l)))))

(define (x:direct-loops x assigned)
  (if (or (not (pair? x)) (eq? (car x) 'quote))
      x
      (let ((x (let loop ((l x)) (if (pair? l) (cons (x:direct-loops (car l) assigned) (loop (cdr l))) l))))
	(case (car x)
	  ((if)
	   (if (and (= (length x) 4) (pair? (cadr x)) (eq? (caadr x) 'not) (pair? (cdadr x)) (null? (cddadr x)))
	       (list 'if (cadadr x) (cadddr x) (caddr x))
	       x))
	  ((let)
	   (cond ((and (pair? (cdr x)) (pair? (cadr x)) (null? (cdadr x)) (pair? (cddr x)))
		  (if (null? (cdddr x)) (x:first-call x assigned) (x:direct-loop x)))
		 ((and (pair? (cdr x)) (symbol? (cadr x))) (x:when-loop x))
		 (else x)))
	  (else x)))))
;; a loop without result : (let L (...) (if test (begin e ... (L step ...)))) -> (let L (...) (when test e ... (L step ...))) ;
;; s7 has an instruction for this shape of loop (check_tc_when in s7.c) , not for the first one : about twice as fast
(define (x:when-loop x)
  (let* ((e (and (= (length x) 4) (cadddr x)))
	 (turn (and (pair? e) (eq? (car e) 'if) (= (length e) 3) (pair? (caddr e)) (caddr e)))
	 (forms (and turn (proper-list? turn)
		     (case (car turn)
		       ((begin) (cdr turn))
		       ((let) (and (null? (cadr turn)) (cddr turn))) ; (let () e ...)
		       (else #f)))))
    (if (and (pair? forms) (pair? (cdr forms))
	     (let ((last (list-ref forms (- (length forms) 1)))) (and (pair? last) (eq? (car last) (cadr x))))
	     (r7:every1 (lambda (f) (not (and (pair? f) (memq (car f) '(define define* define-macro begin))))) forms)) ; no definition
	(list 'let (cadr x) (caddr x) (cons 'when (cons (cadr e) forms)))
	x)))
(define (x:direct-loop x) ; (let ((v e)) loop rest ...)
  (let* ((v (caar (cadr x))) (e (cadar (cadr x))) (loop (caddr x)) (rest (cdddr x)) (exit (x:loop-exit loop)))
    (if (and exit (eq? (caar exit) 'set!) (eq? (cadar exit) v) (= (x:occurs v loop) 2) ; the first value , the exit
	     (r7:any (lambda (b) (eq? (cadr b) v)) (caddr loop)))
	(let* ((new (x:with-exit loop (car exit) (caddar exit)))
	       (pure? (and (x:pure? e) (r7:every1 (lambda (b) (x:pure? (cadr b))) (caddr loop)))) ; else e is computed first , as before
	       (new (if pure? (list 'let (cadr new) (map (lambda (b) (if (eq? (cadr b) v) (list (car b) e) b)) (caddr new)) (cadddr new)) new))
	       (new (if (and (eq? (car rest) v) (null? (cdr rest))) new (cons 'let (cons (list (list v new)) rest)))))
	  (if pure? new (list 'let (list (list v e)) new)))
	x)))
(define (x:first-call x assigned) ; (let ((v e)) (f a ... v b ...)) , v used once , a ... never assigned : (f a ... e b ...)
  (let ((v (caar (cadr x))) (e (cadar (cadr x))) (call (caddr x)))
    (if (and (pair? call) (symbol? (car call)) (hash-table-ref x:locals (car call)) (proper-list? call) (= (x:occurs v call) 1)
	     (let loop ((l call)) ; f itself is never assigned
	       (and (pair? l)
		    (or (eq? (car l) v)
			(and (not (pair? (car l))) (or (not (symbol? (car l))) (and (hash-table-ref x:locals (car l)) (not (hash-table-ref assigned (car l))))) (loop (cdr l)))))))
	(map (lambda (a) (if (eq? a v) e a)) call)
	x)))
(define (x:assigned x) ; the table of the variables assigned
  (let ((t (make-hash-table 16 eq?)))
    (let walk ((x x))
      (if (and (pair? x) (not (eq? (car x) 'quote)))
	  (begin (if (and (eq? (car x) 'set!) (pair? (cdr x)) (symbol? (cadr x))) (hash-table-set! t (cadr x) #t))
		 (let loop ((l x)) (if (pair? l) (begin (walk (car l)) (loop (cdr l))))))))
    t))
;; (let L (...) (if test (L ...) (set! v e))) -> (set! v (let L (...) (if test (L ...) e))) : with an assignment inside , s7 has no
;; instruction for the loop , and analyses its body again each time the loop is entered (op_unknown_na in s7.c)
(define (x:stores-outside x)
  (if (or (not (pair? x)) (eq? (car x) 'quote))
      x
      (let* ((x (let loop ((l x)) (if (pair? l) (cons (x:stores-outside (car l)) (loop (cdr l))) l))) (exit (x:loop-exit x)))
	(if (and exit (eq? (caar exit) 'set!))
	    (list 'set! (cadar exit) (x:with-exit x (car exit) (caddar exit)))
	    x))))
(define (x:loops x)
  (let ((assigned (x:assigned x)))
    (if (> (hash-table-entries assigned) 0)
	(x:stores-outside (x:direct-loops (x:dead-stores x assigned) assigned))
	(x:direct-loops x assigned))))


;; ---------- the names of the local variables in the code given

(define (x:finish form)
  (let ((used (make-hash-table 64 eq?)) (names (make-hash-table 64 eq?)))
    (let collect ((x form)) ; the names that are not local variables
      (cond ((pair? x) (if (not (eq? (car x) 'quote)) (begin (collect (car x)) (collect (cdr x)))))
	    ((symbol? x) (if (not (hash-table-ref x:locals x)) (hash-table-set! used x #t)))))
    (let ((name-of (lambda (v)
		     (or (hash-table-ref names v)
			 (let* ((base (x:readable (hash-table-ref x:locals v)))
				(name (let loop ((n 1))
					(let ((s (if (= n 1) base (string->symbol (string-append (symbol->string base) "_" (number->string n))))))
					  (if (or (hash-table-ref used s) (constant? s)) (loop (+ n 1)) s)))))
			   (hash-table-set! used name #t)
			   (hash-table-set! names v name)
			   name)))))
      (let walk ((x form))
	(cond ((pair? x) (if (eq? (car x) 'quote) x (cons (walk (car x)) (walk (cdr x)))))
	      ((and (symbol? x) (hash-table-ref x:locals x)) (name-of x))
	      (else x))))))

;; a name that s7 accepts for a variable , and can read : not a keyword (:x x:) , no space nor parenthesis
(define (x:readable symbol)
  (let* ((s (symbol->string symbol))
	 (t (r7:string-map (lambda (c) (if (memv c '(#\space #\( #\) #\" #\' #\` #\, #\; #\| #\newline #\tab)) #\_ c)) s))
	 (t (if (or (string->number t) (memv (t 0) '(#\# #\:)) (char=? (t (- (length t) 1)) #\:)) (string-append "%" t "%") t)))
    (if (string=? s t) symbol (string->symbol t))))


;; ---------- expressions

(define (x:macro-use m e env) ; one step of expansion
  ((vector-ref m 1) e env (vector-ref m 2)))

(define (x:expr e env)
  (cond ((symbol? e) (x:reference e env))
	((pair? e)
	 (if (symbol? (car e))
	     (let ((m (x:lookup (car e) env)))
	       (case (x:kind m)
		 ((macro) (x:expr (x:macro-use m e env) env))
		 ((special) ((vector-ref m 2) e env))
		 (else (x:application e env))))
	     (x:application e env)))
	((null? e) (x:error "() is not an expression"))
	((vector? e) (x:strip e))
	(else e)))

(define (x:application e env)
  (if (not (proper-list? e)) (x:error "bad call:" e))
  (let loop ((l e)) (if (null? l) () (let ((x (x:expr (car l) env))) (cons x (loop (cdr l)))))))
(define (x:exprs l env) (let loop ((l l)) (if (pair? l) (let ((x (x:expr (car l) env))) (cons x (loop (cdr l)))) ())))

(define (x:params ps env) ; binds the parameters in the frame env
  (cond ((pair? ps) (let ((v (x:local! (car ps) env))) (cons v (x:params (cdr ps) env))))
	((null? ps) ())
	(else (x:local! ps env))))


;; ---------- bodies : the definitions are found first , then the expressions are expanded in order

(define (x:body forms env0)
  (if (null? forms) (x:error "a body without expression"))
  (let ((env (x:frame env0)))
    (let scan ((forms forms) (items ())) ; items : procedures that give a list of forms , the last one first
      (if (pair? forms)
	  (let* ((f (car forms)) (m (and (pair? f) (symbol? (car f)) (x:lookup (car f) env))))
	    (case (x:kind m)
	      ((macro) (scan (cons (x:macro-use m f env) (cdr forms)) items))
	      ((special)
	       (case (vector-ref m 1)
		 ((begin) (scan (append (cdr f) (cdr forms)) items))
		 ((define)
		  (x:definition f
		    (lambda (id rhs)
		      (let ((v (let ((p (assq id (vector-ref env 1)))) (if p (vector-ref (cdr p) 1) (x:local! id env)))))
			(scan (cdr forms) (cons (lambda () (list (x:make-define v (rhs env)))) items))))))
		 ((define-values)
		  (let ((vars (x:params (cadr f) env)))
		    (scan (cdr forms) (cons (lambda () (x:define-values vars (x:expr (caddr f) env))) items))))
		 ((define-record-type) (scan (cons (x:record-definitions f) (cdr forms)) items))
		 ((define-syntax define-syntax-parameter) (x:bind! env (cadr f) (x:transformer (caddr f) env)) (scan (cdr forms) items))
		 ((include) (scan (append (x:include f) (cdr forms)) items))
		 ((#f cond-expand) (scan (append (x:cond-expand f env) (cdr forms)) items))
		 (else (scan (cdr forms) (cons (lambda () (list (x:expr f env))) items)))))
	      (else (scan (cdr forms) (cons (lambda () (list (x:expr f env))) items)))))
	  (let loop ((l (reverse items))) (if (pair? l) (let ((x ((car l)))) (append x (loop (cdr l)))) ()))))))

;; (define id expr) , (define (id . params) body ...) , (define ((id ...) ...) body ...) : receiver gets the identifier and a
;; procedure that expands the value in an environment
(define (x:definition f receiver)
  (if (not (and (pair? (cdr f)) (proper-list? f))) (x:error "bad define:" f))
  (let loop ((target (cadr f)) (rhs (lambda (env) (if (pair? (cddr f)) (x:expr (caddr f) env) '(if #f #f)))) (body (cddr f)))
    (cond ((symbol? target) (receiver target rhs))
	  ((pair? target)
	   (if (pair? (car target)) ; curried
	       (let ((inner (cons (x:alias 'lambda x:core) (cons (cdr target) body)))) (loop (car target) #f (list inner)))
	       (receiver (car target) (lambda (env) (x:lambda (cdr target) body env)))))
	  (else (x:error "bad define:" f)))))

(define (x:make-define v value)
  (if (and (pair? value) (eq? (car value) 'lambda) (pair? (cdr value)))
      (cons 'define (cons (cons v (cadr value)) (cddr value)))
      (list 'define v value)))

(define (x:define-values vars value) ; vars : the symbols of the variables , a list maybe improper
  (let* ((names (let flat ((v vars)) (cond ((pair? v) (cons (car v) (flat (cdr v)))) ((null? v) ()) (else (list v)))))
	 (temps (map (lambda (v) (let ((t (gensym "v"))) (hash-table-set! x:locals t 'tmp) t)) names))
	 (formals (let walk ((v vars) (ts temps)) (cond ((pair? v) (cons (car ts) (walk (cdr v) (cdr ts)))) ((null? v) ()) (else (car ts))))))
    (append (map (lambda (v) (list 'define v #f)) names)
	    (list (list 'r7:call-with-values (list 'lambda () value) (cons 'lambda (cons formals (append (map (lambda (v t) (list 'set! v t)) names temps) '((if #f #f))))))))))

(define (x:lambda params body env)
  (let* ((e (x:frame env)) (ps (x:params params e)))
    (cons 'lambda (cons ps (x:body body e)))))

(define (x:has-definition? forms) (r7:any (lambda (f) (and (pair? f) (eq? (car f) 'define))) forms))
;; the body as the end of a clause (cond , when ...) : a list of forms , in a (let () ...) when it has definitions
(define (x:sequence forms env)
  (let ((b (x:body forms env))) (if (x:has-definition? b) (list (cons 'let (cons () b))) b)))
(define (x:one forms env) ; the same , one form
  (let ((b (x:sequence forms env))) (if (null? (cdr b)) (car b) (cons 'begin b))))


;; ---------- the special forms

(define x:core (x:top 's7)) ; the names of the special forms ; a name not bound here is the one of s7
(define (x:core-alias s) (x:alias s x:core))
(define (x:special! name proc) (x:bind! x:core name (vector 'special name proc)))
(define (x:definition-only f env) (x:error "a definition out of a body:" f))
(for-each (lambda (n) (x:special! n x:definition-only)) '(define define-values define-record-type define-syntax define-syntax-parameter))
(for-each (lambda (n) (x:special! n (lambda (f env) (x:error "used out of a macro definition:" f)))) '(syntax-rules er-macro-transformer))

(x:special! 'quote
  (lambda (f env)
    (let ((d (x:strip (cadr f))))
      (if (or (symbol? d) (pair? d) (null? d) (vector? d)) (list 'quote d) d))))
(x:special! 'lambda (lambda (f env) (x:lambda (cadr f) (cddr f) env)))
(x:special! 'if
  (lambda (f env)
    (if (not (memv (length f) '(3 4))) (x:error "bad if:" f))
    (cons 'if (x:exprs (cdr f) env))))
(x:special! 'set!
  (lambda (f env)
    (if (not (and (pair? (cdr f)) (symbol? (cadr f)) (pair? (cddr f)) (null? (cdddr f)))) (x:error "bad set!:" f))
    (list 'set! (x:reference (cadr f) env) (x:expr (caddr f) env))))
(x:special! 'begin (lambda (f env) (if (null? (cdr f)) '(if #f #f) (x:one (cdr f) env))))
(x:special! 'and (lambda (f env) (cons 'and (x:exprs (cdr f) env))))
(x:special! 'or (lambda (f env) (cons 'or (x:exprs (cdr f) env))))
(x:special! 'when (lambda (f env) (list 'if (x:expr (cadr f) env) (x:one (cddr f) env))))
(x:special! 'unless (lambda (f env) (list 'if (list 'not (x:expr (cadr f) env)) (x:one (cddr f) env))))

(define (x:check-bindings f bs) (if (not (and (proper-list? bs) (r7:every1 (lambda (b) (and (pair? b) (pair? (cdr b)) (null? (cddr b)))) bs))) (x:error "bad bindings:" f)))
(x:special! 'let
  (lambda (f env)
    (if (and (pair? (cdr f)) (symbol? (cadr f)))
	(let* ((bs (caddr f)) (inits (begin (x:check-bindings f bs) (x:exprs (map cadr bs) env)))
	       (e1 (x:frame env)) (name (x:local! (cadr f) e1)) (e (x:frame e1)) (vars (x:params (map car bs) e)))
	  (cons 'let (cons name (cons (map list vars inits) (x:body (cdddr f) e)))))
	(let* ((bs (cadr f)) (inits (begin (x:check-bindings f bs) (x:exprs (map cadr bs) env))) (e (x:frame env)) (vars (x:params (map car bs) e)))
	  (cons 'let (cons (map list vars inits) (x:body (cddr f) e)))))))
(x:special! 'let*
  (lambda (f env)
    (x:check-bindings f (cadr f))
    (let loop ((bs (cadr f)) (e env) (out ()))
      (if (pair? bs)
	  (let* ((value (x:expr (cadar bs) e)) (e2 (x:frame e)) (v (x:local! (caar bs) e2))) (loop (cdr bs) e2 (cons (list v value) out)))
	  (cons 'let* (cons (reverse out) (x:body (cddr f) e)))))))
(define (x:letrec name)
  (lambda (f env)
    (x:check-bindings f (cadr f))
    (let* ((bs (cadr f)) (e (x:frame env)) (vars (x:params (map car bs) e)))
      (cons name (cons (map list vars (x:exprs (map cadr bs) e)) (x:body (cddr f) e))))))
(x:special! 'letrec (x:letrec 'letrec))
(x:special! 'letrec* (x:letrec 'letrec*))

(x:special! 'cond
  (lambda (f env)
    (cons 'cond
	  (map (lambda (c)
		 (cond ((not (pair? c)) (x:error "bad cond:" f))
		       ((x:is? (car c) 'else env) (cons 'else (x:sequence (cdr c) env)))
		       ((null? (cdr c)) (list (x:expr (car c) env)))
		       ((x:is? (cadr c) '=> env) (list (x:expr (car c) env) '=> (x:expr (caddr c) env)))
		       (else (let ((test (x:expr (car c) env))) (cons test (x:sequence (cdr c) env))))))
	       (cdr f)))))
(x:special! 'case
  (lambda (f env)
    (let ((key (x:expr (cadr f) env)))
      (cons 'case
	    (cons key
		  (map (lambda (c)
			 (cons (if (x:is? (car c) 'else env) 'else (x:strip (car c)))
			       (if (and (pair? (cdr c)) (x:is? (cadr c) '=> env)) (list '=> (x:expr (caddr c) env)) (x:sequence (cdr c) env))))
		       (cddr f)))))))

(define (x:makes-procedure? x) ; does the code make a procedure (that can keep a variable of the loop) ?
  (and (pair? x) (not (eq? (car x) 'quote)) (or (eq? (car x) 'lambda) (and (eq? (car x) 'define) (pair? (cdr x)) (pair? (cadr x))) (x:makes-procedure? (car x)) (x:makes-procedure? (cdr x)))))
(x:special! 'do
  (lambda (f env)
    (let* ((specs (cadr f)) (inits (x:exprs (map cadr specs) env)) (e (x:frame env)) (vars (x:params (map car specs) e))
	   (steps (map (lambda (s v) (if (pair? (cddr s)) (x:expr (caddr s) e) v)) specs vars))
	   (test (x:expr (car (caddr f)) e))
	   (result (if (pair? (cdr (caddr f))) (x:sequence (cdr (caddr f)) e) '((if #f #f))))
	   (body (if (pair? (cdddr f)) (x:sequence (cdddr f) e) ())))
      (if (or (x:makes-procedure? steps) (x:makes-procedure? body)) ; s7 keeps the same variable at each turn : a loop with arguments
	  (let ((loop (gensym "v")))
	    (hash-table-set! x:locals loop 'loop)
	    (list 'let loop (map list vars inits) (list 'if test (if (null? (cdr result)) (car result) (cons 'begin result)) (cons 'begin (append body (list (cons loop steps)))))))
	  (cons 'do (cons (map (lambda (s v i step) (if (pair? (cddr s)) (list v i step) (list v i))) specs vars inits steps)
			  (cons (cons test result) body)))))))

(define (x:quasi x depth env)
  (define (head? name) (and (pair? x) (x:is? (car x) name env) (pair? (cdr x)) (null? (cddr x))))
  (define (constant? c) (or (and (pair? c) (eq? (car c) 'quote)) (not (or (pair? c) (symbol? c)))))
  (define (value c) (if (pair? c) (cadr c) c))
  (define (make a b) (if (and (constant? a) (constant? b)) (list 'quote (cons (value a) (value b))) (list 'cons a b)))
  (cond ((head? 'unquote) (if (= depth 1) (x:expr (cadr x) env) (list 'list ''unquote (x:quasi (cadr x) (- depth 1) env))))
	((head? 'quasiquote) (list 'list ''quasiquote (x:quasi (cadr x) (+ depth 1) env)))
	((pair? x)
	 (if (and (pair? (car x)) (x:is? (caar x) 'unquote-splicing env) (pair? (cdar x)))
	     (let ((tail (x:quasi (cdr x) depth env)))
	       (if (= depth 1)
		   (if (equal? tail ''()) (x:expr (cadar x) env) (list 'append (x:expr (cadar x) env) tail))
		   (list 'cons (list 'list ''unquote-splicing (x:quasi (cadar x) (- depth 1) env)) tail)))
	     (make (x:quasi (car x) depth env) (x:quasi (cdr x) depth env))))
	((vector? x) (let ((l (x:quasi (vector->list x) depth env))) (if (constant? l) (list 'quote (apply vector (value l))) (list 'list->vector l))))
	((or (symbol? x) (null? x)) (list 'quote (x:strip x)))
	(else x)))
(x:special! 'quasiquote (lambda (f env) (x:quasi (cadr f) 1 env)))

(define (x:nested-values clauses e body) ; clauses : ((parameters . value) ...)
  (if (null? clauses)
      (body)
      (let ((ps (caar clauses)) (inner (x:nested-values (cdr clauses) e body)))
	(list (list (if (pair? ps) 'call-with-values 'r7:call-with-values) (list 'lambda () (cdar clauses)) (cons 'lambda (cons ps inner)))))))
(x:special! 'let-values
  (lambda (f env)
    (let* ((vals (x:exprs (map cadr (cadr f)) env)) (e (x:frame env)) (ps (map (lambda (b) (x:params (car b) e)) (cadr f)))
	   (r (x:nested-values (map cons ps vals) e (lambda () (x:body (cddr f) e)))))
      (if (and (null? (cdr r)) (not (x:has-definition? r))) (car r) (cons 'let (cons () r))))))
(x:special! 'let*-values
  (lambda (f env)
    (if (or (null? (cadr f)) (null? (cdadr f)))
	(x:expr (cons (x:core-alias 'let-values) (cdr f)) env)
	(x:expr (list (x:core-alias 'let-values) (list (caadr f)) (cons (x:core-alias 'let*-values) (cons (cdadr f) (cddr f)))) env))))
(x:special! 'receive
  (lambda (f env) (x:expr (cons (x:core-alias 'let-values) (cons (list (list (cadr f) (caddr f))) (cdddr f))) env)))

(x:special! 'case-lambda
  (lambda (f env)
    (cons 'r7:case-lambda
	  (map (lambda (c)
		 (let count ((p (car c)) (n 0))
		   (if (pair? p) (count (cdr p) (+ n 1)) (list 'cons (list 'quote (cons n (null? p))) (x:lambda (car c) (cdr c) env)))))
	       (cdr f)))))
(x:special! 'parameterize
  (lambda (f env)
    (list 'r7:call-with-parameters (cons 'list (x:exprs (map car (cadr f)) env)) (cons 'list (x:exprs (map cadr (cadr f)) env)) (x:lambda () (cddr f) env))))
(x:special! 'guard ; (guard (e clause ...) body ...)
  (lambda (f env)
    (let* ((e (caadr f)) (clauses (cdadr f)) (last (and (pair? clauses) (car (r7:last-pair clauses)))))
      (list 'r7:guard (x:lambda () (cddr f) env)
	    (x:lambda (list e)
		      (list (cons (x:core-alias 'cond)
				  (if (and (pair? last) (x:is? (car last) 'else env))
				      clauses
				      (append clauses (list (list (x:core-alias 'else) (list (x:core-alias 'r7:raise-continuable) e)))))))
		      env)))))
(x:special! 'delay (lambda (f env) (list 'r7:promise #f (list 'lambda () (list 'r7:make-promise (x:expr (cadr f) env))))))
(x:special! 'delay-force (lambda (f env) (list 'r7:promise #f (list 'lambda () (x:expr (cadr f) env)))))
(x:special! 'make-promise-lazy (lambda (f env) (x:expr (cons (x:core-alias 'delay-force) (cdr f)) env)))
(x:special! 'assert (lambda (f env) (list 'if (x:expr (cadr f) env) #t (list 'r7:error "assertion failed" (list 'quote (x:strip (cadr f)))))))
(x:special! 'syntax-error (lambda (f env) (apply x:error (cadr f) (cddr f))))
(x:special! 'include (lambda (f env) (x:one (x:include f) env)))
(x:special! 'cond-expand (lambda (f env) (let ((l (x:cond-expand f env))) (if (null? l) '(if #f #f) (x:one l env)))))

(define (x:local-syntax recursive?)
  (lambda (f env)
    (let ((e (x:frame env)))
      (for-each (lambda (b) (x:bind! e (car b) (x:transformer (cadr b) (if recursive? e env)))) (cadr f))
      (x:one (cddr f) e))))
(x:special! 'let-syntax (x:local-syntax #f))
(x:special! 'letrec-syntax (x:local-syntax #t))

;; (syntax-parameterize ((name transformer) ...) body ...) : the macro name has another transformer while the body is expanded ,
;; in the templates of the other macros too
(x:special! 'syntax-parameterize
  (lambda (f env)
    (let* ((ms (map (lambda (b) (let ((m (x:lookup (car b) env))) (if (eq? (x:kind m) 'macro) m (x:error "not a syntax parameter:" (car b))))) (cadr f)))
	   (new (map (lambda (b) (x:transformer (cadr b) env)) (cadr f)))
	   (exchange (lambda () (for-each (lambda (m n) (let ((old (copy m))) (copy n m) (copy old n))) ms new))))
      (dynamic-wind exchange (lambda () (x:one (cddr f) env)) exchange))))

(define (x:record-definitions f) ; (define-record-type name (constructor field ...) predicate (field accessor [modifier]) ...)
  (let* ((c x:core-alias) (name (if (pair? (cadr f)) (caadr f) (cadr f))) (constructor (caddr f)) (predicate (cadddr f))
	 (fields (map (lambda (s) (if (pair? s) s (list s))) (cddddr f))) (names (map (lambda (s) (x:strip (car s))) fields))
	 (q (lambda (x) (list (c 'quote) x))) (define! (c 'define)))
    (define (make id args)
      (list define! (cons id args)
	    (cons (c 'inlet) (cons (q 'r7:type) (cons name (r7:append-map (lambda (s) (list (q (x:strip (car s))) (if (memq (car s) args) (car s) #f))) fields))))))
    (cons (c 'begin)
	  (append
	   (list (list define! name (list (c 'r7:make-rtd) (q (x:strip name)) (q names))))
	   (cond ((not constructor) ()) ((symbol? constructor) (list (make constructor (map car fields)))) (else (list (make (car constructor) (cdr constructor)))))
	   (if predicate (list (list define! (list predicate 'x) (list (c 'r7:record-is?) 'x name))) ())
	   (r7:append-map
	    (lambda (s)
	      (let ((field (q (x:strip (car s)))))
		(define (check who use) (list (c 'if) (list (c 'r7:record-is?) 'r name) use (list (c 'r7:wrong-record) (q (x:strip who)) 'r)))
		(append (if (pair? (cdr s)) (list (list define! (list (cadr s) 'r) (check (cadr s) (list (c 'let-ref) 'r field)))) ())
			(if (and (pair? (cdr s)) (pair? (cddr s)))
			    (list (list define! (list (caddr s) 'r 'v) (check (caddr s) (list (c 'let-set!) 'r field 'v))))
			    ()))))
	    fields)))))

(define x:directory (r7:make-parameter ".")) ; of the file being expanded , for include
(define (x:read-file file)
  (call-with-input-file file
    (lambda (port) (let loop ((l ())) (let ((x (r7:read port))) (if (eof-object? x) (reverse l) (loop (cons x l))))))))
(define (x:include f) (r7:append-map (lambda (file) (x:read-file (if (char=? (file 0) #\/) file (string-append (x:directory) "/" file)))) (cdr f)))

(define (x:cond-expand f env)
  (define (true? r)
    (cond ((symbol? r) (or (x:is? r 'else env) (eq? (x:strip r) 'else) (and (memq (x:strip r) (r7:features)) #t)))
	  (else (case (x:strip (car r))
		  ((and) (r7:every1 true? (cdr r))) ((or) (r7:any true? (cdr r))) ((not) (not (true? (cadr r))))
		  ((library) (and (x:find-library (x:strip (cadr r))) #t)) (else (x:error "bad cond-expand:" f))))))
  (let ((c (r7:find (lambda (c) (true? (car c))) (cdr f)))) (if c (cdr c) ())))


;; ---------- the transformers

;; the macro given by the expression of a define-syntax : #(macro transformer environment source) , source is written in the
;; compiled libraries : (rules ellipsis (literal ...) rule ...) or (procedure code)
(define (x:transformer spec env)
  (if (symbol? spec)
      (let ((m (x:lookup spec env))) (if (memq (x:kind m) '(macro special)) m (x:error "not a macro:" spec)))
      (let ((m (and (pair? spec) (symbol? (car spec)) (x:lookup (car spec) env))))
	(cond ((eq? (x:kind m) 'macro) (x:transformer (x:macro-use m spec env) env))
	      ((x:special? m 'syntax-rules)
	       (x:make-macro (if (symbol? (cadr spec)) (cons 'rules (cdr spec)) (cons 'rules (cons #f (cdr spec)))) env))
	      ((x:special? m 'er-macro-transformer) (x:make-macro (list 'procedure (x:finish (x:expr (cadr spec) env))) env))
	      ((x:special? m 'begin) (x:transformer (cadr spec) env))
	      (else (x:error "not a transformer (syntax-rules , er-macro-transformer):" spec))))))

(define (x:make-macro source env)
  (vector 'macro
	  (if (eq? (car source) 'rules)
	      (let ((rules #f)) ; compiled when the macro is used the first time
		(lambda (form use-env env)
		  (if (not rules) (set! rules (x:compile-rules (cadr source) (caddr source) (cdddr source))))
		  (x:apply-rules rules form use-env env)))
	      (let ((proc #f)) ; evaluated when the macro is used the first time
		(lambda (form use-env env)
		  (if (not proc) (begin (x:evaluate-pending!) (set! proc (x:procedure-transformer (eval (cadr source) (rootlet))))))
		  (proc form use-env env))))
	  env
	  source))

(define (x:procedure-transformer proc)
  (lambda (form use-env env)
    (let ((renamed ()))
      (proc form
	    (lambda (s) (let ((p (assq s renamed))) (if p (cdr p) (let ((a (x:alias s env))) (set! renamed (cons (cons s a) renamed)) a))))
	    (lambda (a b) (x:same? a use-env b use-env))))))

;; ---------- syntax-rules : a pattern becomes a procedure (m x values use-env env) that puts the values of its variables in the
;; vector values , a template a procedure (t values rename) ; the variables of a pattern : ((name index . depth) ...)

(define (x:compile-rules ellipsis literals rules)
  (define (ellipsis? x) (and (symbol? x) (if ellipsis (eq? x ellipsis) (eq? (x:base x) '...)) (not (memq x literals))))
  (define count 0)
  (define vars ())
  (define (pattern p depth)
    (cond ((symbol? p)
	   (cond ((memq p literals) (lambda (x v use env) (and (symbol? x) (x:same? x use p env))))
		 ((eq? (x:base p) '_) (lambda (x v use env) #t))
		 (else (let ((i count))
			 (set! count (+ count 1))
			 (set! vars (cons (cons p (cons i depth)) vars))
			 (lambda (x v use env) (vector-set! v i x) #t)))))
	  ((and (pair? p) (pair? (cdr p)) (ellipsis? (cadr p)))
	   (let* ((from count) (one (pattern (car p) (+ depth 1))) (to count) (n-rest (r7:proper-length (cddr p))) (rest (pattern (cddr p) depth)))
	     (lambda (x v use env)
	       (let ((n (- (r7:proper-length x) n-rest)))
		 (and (>= n 0)
		      (let loop ((k n) (x x) (found ())) ; found : the vectors of the elements , the last one first
			(if (> k 0)
			    (let ((w (make-vector (vector-length v) #f))) (and (one (car x) w use env) (loop (- k 1) (cdr x) (cons w found))))
			    (begin
			      (do ((i from (+ i 1))) ((= i to))
				(vector-set! v i (let collect ((l found) (acc ())) (if (pair? l) (collect (cdr l) (cons (vector-ref (car l) i) acc)) acc))))
			      (rest x v use env)))))))))
	  ((pair? p)
	   (let* ((a (pattern (car p) depth)) (d (pattern (cdr p) depth)))
	     (lambda (x v use env) (and (pair? x) (a (car x) v use env) (d (cdr x) v use env)))))
	  ((null? p) (lambda (x v use env) (null? x)))
	  ((vector? p) (let ((l (pattern (vector->list p) depth))) (lambda (x v use env) (and (vector? x) (l (vector->list x) v use env)))))
	  (else (lambda (x v use env) (equal? x p)))))
  (define (template t vars escaped?) ; vars : the depth of a variable goes down inside an ellipsis
    (cond ((symbol? t)
	   (let ((p (assq t vars)))
	     (cond ((not p) (lambda (v rename) (rename t)))
		   ((= (cddr p) 0) (let ((i (cadr p))) (lambda (v rename) (vector-ref v i))))
		   (else (x:error "syntax-rules: a variable without its ellipsis:" t)))))
	  ((and (pair? t) (not escaped?) (ellipsis? (car t)) (pair? (cdr t))) (template (cadr t) vars #t))
	  ((and (pair? t) (not escaped?) (pair? (cdr t)) (ellipsis? (cadr t)))
	   (let loop ((rest (cddr t)) (k 1))
	     (if (and (pair? rest) (ellipsis? (car rest)))
		 (loop (cdr rest) (+ k 1))
		 (let ((many (repeat (car t) vars k)) (rest (template rest vars #f))) (lambda (v rename) (append (many v rename) (rest v rename)))))))
	  ((pair? t) (let ((a (template (car t) vars escaped?)) (d (template (cdr t) vars escaped?))) (lambda (v rename) (cons (a v rename) (d v rename)))))
	  ((vector? t) (let ((l (template (vector->list t) vars escaped?))) (lambda (v rename) (apply vector (l v rename)))))
	  (else (lambda (v rename) t))))
  (define (names t) (cond ((symbol? t) (list t)) ((pair? t) (append (names (car t)) (names (cdr t)))) ((vector? t) (names (vector->list t))) (else ())))
  (define (repeat t vars k) ; the list of the elements of t followed by k ellipses
    (let* ((used (names t))
	   (turning (r7:filter (lambda (p) (and (> (cddr p) 0) (memq (car p) used))) vars))
	   (indexes (map cadr turning))
	   (inner (map (lambda (p) (if (memq p turning) (cons (car p) (cons (cadr p) (- (cddr p) 1))) p)) vars)))
      (if (null? turning) (x:error "syntax-rules: no variable before an ellipsis:" t))
      (if (> k 1)
	  (let ((lists (repeat t inner (- k 1)))) (each indexes (lambda (v rename) (lists v rename)) (lambda (ls) (apply append ls))))
	  (each indexes (template t inner #f) values))))
  (define (each indexes one end)
    (lambda (v rename)
      (let loop ((ls (map (lambda (i) (vector-ref v i)) indexes)) (acc ()))
	(if (r7:every1 pair? ls)
	    (let ((w (copy v)))
	      (for-each (lambda (i l) (vector-set! w i (car l))) indexes ls)
	      (loop (map cdr ls) (cons (one w rename) acc)))
	    (end (reverse acc))))))
  (map (lambda (rule)
	 (set! count 0)
	 (set! vars ())
	 (let* ((p (pattern (cdar rule) 0)) (t (template (cadr rule) vars #f))) (vector p count t)))
       rules))

(define (x:apply-rules rules form use-env env)
  (let loop ((l rules))
    (if (null? l)
	(x:error "no rule for:" form)
	(let* ((r (car l)) (v (make-vector (vector-ref r 1) #f)))
	  (if ((vector-ref r 0) (cdr form) v use-env env)
	      (let ((renamed ()))
		((vector-ref r 2) v
		 (lambda (s) (let ((p (assq s renamed))) (if p (cdr p) (let ((a (x:alias s env))) (set! renamed (cons (cons s a) renamed)) a))))))
	      (loop (cdr l)))))))


;; ---------- the forms of the top of a library or of a program : emit receives each form of s7 code

(define (x:toplevel form env emit)
  (let* ((f form) (m (and (pair? f) (symbol? (car f)) (x:lookup (car f) env))) (out (lambda (code) (emit (x:finish (x:loops (x:faster code)))))))
    (case (x:kind m)
      ((macro) (x:toplevel (x:macro-use m f env) env emit))
      ((special)
       (case (vector-ref m 1)
	 ((begin) (for-each (lambda (f) (x:toplevel f env emit)) (cdr f)))
	 ((define) (x:definition f (lambda (id rhs) (let* ((name (x:global! id env)) (value (rhs env))) (out (x:make-define name value))))))
	 ((define-values)
	  (let ((vars (let walk ((v (cadr f))) (cond ((pair? v) (let ((a (x:global! (car v) env))) (cons a (walk (cdr v))))) ((null? v) ()) (else (x:global! v env))))))
	    (for-each out (x:define-values vars (x:expr (caddr f) env)))))
	 ((define-record-type) (x:toplevel (x:record-definitions f) env emit))
	 ((define-syntax define-syntax-parameter) (x:bind! env (cadr f) (x:transformer (caddr f) env)))
	 ((include) (for-each (lambda (f) (x:toplevel f env emit)) (x:include f)))
	 ((#f cond-expand) (for-each (lambda (f) (x:toplevel f env emit)) (x:cond-expand f env)))
	 (else (out (x:expr f env)))))
      (else (out (x:expr f env))))))

(define (x:undefined env) ; the names used and never defined
  (r7:filter-map (lambda (p) (let ((m (cdr p))) (and (vector? m) (eq? (vector-ref m 0) 'var) (eq? (vector-ref m 2) 'used) (car p)))) (vector-ref env 1)))


;; ---------- the libraries : name -> #(library name top exports code imports) ; exports : ((name . meaning) ...) , code : the forms of s7

(define x:libraries (make-hash-table 256 equal?))
(define x:library-path (list ".")) ; the directories of the libraries that are not loaded
(define x:verbose #f)

;; a standard library : (name ...) of expander/standard.scm , the meanings are made when it is imported
(define x:standard-names (make-hash-table 64 equal?))
(define x:meanings (make-hash-table 1024 eq?)) ; a name of R7RS -> its meaning , the same in all the standard libraries
(define x:auxiliary '(else => ... _ unquote unquote-splicing unsyntax unsyntax-splicing))
(define x:s7-variables (make-hash-table 1024 eq?))
(define (x:s7-variable symbol) ; the meaning of a variable of s7 or of r7rs.scm , only one for each variable
  (or (hash-table-ref x:s7-variables symbol)
      (let ((m (vector 'var symbol 's7 #f))) (hash-table-set! x:s7-variables symbol m) m)))
(define (x:standard-meaning name)
  (or (hash-table-ref x:meanings name)
      (let* ((special (hash-table-ref (vector-ref x:core 1) name))
	     (r7 (string->symbol (string-append "r7:" (symbol->string name))))
	     (m (cond (special special)
		      ((assq name r7:aliases) => (lambda (p) (x:s7-variable (if (defined? r7 (rootlet)) r7 (cdr p)))))
		      ((defined? r7 (rootlet)) (x:s7-variable r7))
		      ((defined? name (rootlet)) (x:s7-variable name))
		      (else #f))))
	(if m (hash-table-set! x:meanings name m))
	m)))
(define x:s7-base '(s7 base)) ; the library of all the names of s7 and of expander/ , each one asked for by only
(define (x:standard-library name)
  (if (equal? name x:s7-base) (hash-table-set! x:libraries name (vector 'library name #f () () ())))
  (let ((names (hash-table-ref x:standard-names name)))
    (and names
	 (let ((l (vector 'library name #f (r7:filter-map (lambda (n) (and (not (memq n x:auxiliary)) (let ((m (x:standard-meaning n))) (and m (cons n m))))) names) () ())))
	   (hash-table-set! x:libraries name l)
	   l))))

(define (x:library-exports l) (vector-ref l 3))
(define (x:find-library name)
  (or (hash-table-ref x:libraries name) (x:standard-library name) (hash-table-ref x:libraries name) (x:load-library name)))

(define (x:library-file name directory)
  (string-append directory "/" (r7:string-join (map (lambda (x) (if (symbol? x) (symbol->string x) (number->string x))) name) "/") ".sld"))
(define (x:load-library name) ; expanded from its source
  (let ((file (r7:find file-exists? (map (lambda (d) (x:library-file name d)) x:library-path))))
    (and file
	 (let ((forms (x:read-file file)))
	   (if x:verbose (format *stderr* "expanding ~A~%" file))
	   (r7:call-with-parameters (list x:directory) (list (x:file-directory file)) (lambda () (for-each x:define-library forms)))
	   (hash-table-ref x:libraries name)))))
(define (x:file-directory file)
  (let loop ((i (- (length file) 1))) (cond ((< i 0) ".") ((char=? (file i) #\/) (substring file 0 (max i 1))) (else (loop (- i 1))))))

(define (x:import-set s) ; ((name . meaning) ...)
  (define (the name l)
    (or (assq name l)
	(and (equal? (cadr s) x:s7-base)
	     (cond ((hash-table-ref (vector-ref x:core 1) name) => (lambda (m) (cons name m)))
		   ((defined? name (rootlet)) (cons name (x:s7-variable name)))
		   (else #f)))
	(x:error "a name that the library does not export:" name s)))
  (if (and (pair? (cdr s)) (pair? (cadr s)))
      (let ((l (x:import-set* (cadr s))) (names (cddr s)))
	(case (car s)
	  ((only) (map (lambda (n) (if (memq n x:auxiliary) (cons n n) (the n l))) names))
	  ((except) (r7:filter (lambda (p) (not (memq (car p) names))) l))
	  ((prefix) (let ((prefix (symbol->string (caddr s)))) (map (lambda (p) (cons (string->symbol (string-append prefix (symbol->string (car p)))) (cdr p))) l)))
	  ((rename)
	   (for-each (lambda (r) (the (car r) l)) names)
	   (map (lambda (p) (let ((r (assq (car p) names))) (if r (cons (cadr r) (cdr p)) p))) l))
	  (else (x:import-library s))))
      (x:import-library s)))
(define (x:import-set* s)
  (if (and (memq (car s) '(only except prefix rename)) (pair? (cdr s)) (pair? (cadr s))) (x:import-set s) (x:import-library s)))
(define (x:import-library name)
  (let ((l (x:find-library name)))
    (if (not l) (x:error "unknown library:" name))
    (vector-ref l 3)))

(define (x:import! sets env)
  (for-each (lambda (s) (for-each (lambda (p) (if (vector? (cdr p)) (x:bind! env (car p) (cdr p)))) (x:import-set* s))) sets))

;; a name defined by a program or a library hides the imported one everywhere in it , before its definition too (as in a module of
;; Racket) : its import is removed ; x:imported gives its meaning (the original of an overloaded operator). Before its definition
;; the name has its imported value : (define user:+ +) is given to emit , for an operator to overload and for a name used before.
(define x:current #f) ; the top of the library or of the program being expanded
(define x:hidden (make-hash-table 64 eq?)) ; top -> ((name . meaning) ...)
(define x:defining-heads ; the forms (head name ...) or (head (name ...) ...) that define name
  '(define def defun defvar define-overload-existing-operator define-overload-existing-procedure define-overload-operator
     define-overload-procedure define-overloaded-operator overload-operator overload-unary-operator overload-procedure))
(define x:overloading-heads
  '(define-overload-existing-operator define-overload-existing-procedure overload-operator overload-unary-operator overload-procedure))
(define (x:hide! forms env emit)
  (define before ()) ; the forms seen
  (for-each
   (lambda (f)
     (if (and (pair? f) (pair? (cdr f)))
	 (if (memq (car f) '(begin begin-def))
	     (x:hide! (cdr f) env emit)
	     (if (memq (car f) x:defining-heads)
		 (let* ((name (let loop ((x (cadr f))) (if (pair? x) (loop (car x)) x))) (m (and (symbol? name) (hash-table-ref (vector-ref env 1) name))))
		   (if (and m (eq? (x:kind m) 'var) (not (eq? (vector-ref m 3) env)))
		       (begin
			 (hash-table-set! x:hidden env (cons (cons name m) (or (hash-table-ref x:hidden env) ())))
			 (hash-table-set! (vector-ref env 1) name #f)
			 (if (or (memq (car f) x:overloading-heads) (r7:any (lambda (f) (x:occurs? name f)) before)) (emit (list 'define (x:global! name env) (vector-ref m 1))))))))))
     (set! before (cons f before)))
   forms))
(define (x:imported name env) ; the meaning of the imported variable name , or #f
  (let ((hidden (assq name (or (hash-table-ref x:hidden env) ()))))
    (if hidden
	(cdr hidden)
	(let ((m (hash-table-ref (vector-ref env 1) name))) (and (eq? (x:kind m) 'var) (not (eq? (vector-ref m 3) env)) m)))))
;; an identifier that has the meaning m
(define (x:identifier-of name m) (let ((env (x:top 's7))) (x:bind! env name m) (x:alias name env)))

(define (x:exports specs env)
  (map (lambda (e)
	 (let* ((id (if (pair? e) (cadr e) e)) (m (x:lookup id env)))
	   (if (and (symbol? m) (not (memq m x:auxiliary))) (x:error "exported but not defined:" id (vector-ref env 2)))
	   (cons (if (pair? e) (caddr e) e) m)))
       specs))

;; the code of a library is evaluated as it is expanded , for the procedures used by its macros (make) ; x:evaluate? is #f in a
;; converter : the code of a library of the user is evaluated only if one of its macros made by er-macro-transformer is used
(define x:evaluate? #t)
(define x:pending ()) ; the code not evaluated , the last form first
(define (x:evaluate-pending!) (let ((code (reverse x:pending))) (set! x:pending ()) (for-each (lambda (c) (eval c (rootlet))) code)))

(define (x:library-name l) (vector-ref l 1))
(define (x:library-code l) (vector-ref l 4))
(define (x:compiled? l) (symbol? (vector-ref l 4))) ; runtime (in lib/scheme+.scm) or parser (in lib/parser.scm)
(define (set-library-path! directories) (set! x:library-path directories))
(define (x:imports-of forms) ; the names of the libraries imported by a program , and of the ones that it contains
  (r7:append-map (lambda (f)
		   (cond ((not (pair? f)) ())
			 ((eq? (car f) 'import) (map x:library-of (cdr f)))
			 ((eq? (car f) 'define-library) (list (cadr f)))
			 (else ())))
		 forms))

(define (x:define-library form)
  (if (not (and (pair? form) (eq? (car form) 'define-library))) (x:error "a file of library contains only define-library:" form))
  (let* ((name (cadr form)) (env (x:top name)) (exports ()) (code ()) (imports ()))
    (define (emit c)
      (if x:evaluate? (eval c (rootlet)) (set! x:pending (cons c x:pending)))
      (set! code (cons c code)))
    (define (declarations ds)
      (for-each
       (lambda (d)
	 (case (car d)
	   ((export) (set! exports (append exports (cdr d))))
	   ((import) (set! imports (append imports (cdr d))) (x:import! (cdr d) env))
	   ((begin) (for-each (lambda (f) (x:toplevel f env emit)) (cdr d)))
	   ((include include-ci) (for-each (lambda (f) (x:toplevel f env emit)) (x:include d)))
	   ((include-library-declarations) (declarations (x:include d)))
	   ((#f cond-expand) (declarations (x:cond-expand d x:core)))
	   (else (x:error "bad declaration of library:" d))))
       ds))
    (let ((outer x:current))
      (dynamic-wind
       (lambda () (set! x:current env))
       (lambda ()
	 (declarations (r7:filter (lambda (d) (memq (car d) '(import cond-expand))) (cddr form))) ; the imports before the code
	 (for-each (lambda (d) (if (eq? (car d) 'begin) (x:hide! (cdr d) env emit))) (cddr form))
	 (declarations (r7:filter (lambda (d) (not (memq (car d) '(import cond-expand)))) (cddr form))))
       (lambda () (set! x:current outer))))
    (let ((l (vector 'library name env (x:exports exports env) (reverse code) imports)) (undefined (x:undefined env)))
      (if (pair? undefined) (format *stderr* "warning : ~A : not defined : ~A~%" name undefined))
      (hash-table-set! x:libraries name l)
      l)))

;; ---------- a program : the forms given to emit

(define (x:program forms emit)
  (let ((env (x:top #f)))
    (define (import? f) (and (pair? f) (eq? (car f) 'import)))
    (dynamic-wind
     (lambda () (set! x:current env))
     (lambda ()
       (for-each (lambda (f) (if (and (pair? f) (eq? (car f) 'define-library)) (x:define-library f))) forms)
       (for-each (lambda (f) (if (import? f) (x:import! (cdr f) env))) forms)
       (x:hide! forms env emit)
       (for-each (lambda (f) (if (not (or (import? f) (and (pair? f) (eq? (car f) 'define-library)))) (x:toplevel f env emit))) forms))
     (lambda () (set! x:current #f)))
    (let ((undefined (x:undefined env))) (if (pair? undefined) (format *stderr* "warning : not defined : ~A~%" undefined)))
    env))

;; the libraries imported by env , with those they import , each one after the libraries it needs
(define (x:needed names)
  (let ((seen (make-hash-table 128 equal?)) (order ()))
    (let visit ((names names))
      (for-each
       (lambda (n)
	 (if (not (hash-table-ref seen n))
	     (let ((l (x:find-library n)))
	       (hash-table-set! seen n #t)
	       (visit (map x:library-of (vector-ref l 5)))
	       (if (vector-ref l 2) (set! order (cons l order))))))
       names))
    (reverse order)))
(define (x:library-of s) (if (and (memq (car s) '(only except prefix rename)) (pair? (cdr s)) (pair? (cadr s))) (x:library-of (cadr s)) s))
