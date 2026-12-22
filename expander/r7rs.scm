;; r7rs.scm
;; s7 version , written for Scheme+ for s7 (not translated from Gauche)
;;
;; The procedures of R7RS , and those of SRFI 1 , 13 and 69 used by Scheme+ , that s7 does not have , or has with another
;; meaning. The name of R7RS f is here r7:f : a program can define f , and the procedures of s7 are not modified. The expander
;; (expander.scm) writes r7:f for the f of (scheme base) ... when r7:f exists , the s7 name given by r7:aliases , or f itself.
;; This file is plain s7 code , loaded before every program converted by Scheme+ for s7.
;;
;; The strings and the characters are those of s7 : bytes (UTF-8) , (string-length "é") is 2.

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


;; s7 compiled with GMP computes many flonums (sqrt 2) , 1e300 , with numbers of 128 bits : 53 bits here , the precision of a flonum
(if (provided? 'gmp) (set! (*s7* 'bignum-precision) 53))

;; the names of R7RS that are other names of s7 procedures (the evaluator of s7 knows them : faster than a procedure r7:f)
(define r7:aliases
  '((inexact . exact->inexact) (exact . inexact->exact) (exact-integer? . integer?)
    (truncate-quotient . quotient) (truncate-remainder . remainder) (floor-remainder . modulo)
    (char-foldcase . char-downcase) (string-foldcase . string-downcase)
    (bytevector . byte-vector) (bytevector? . byte-vector?) (make-bytevector . make-byte-vector)
    (bytevector-u8-ref . byte-vector-ref) (bytevector-u8-set! . byte-vector-set!) (bytevector-length . length)
    (open-binary-input-file . open-input-file) (open-binary-output-file . open-output-file)
    (read-u8 . read-byte) (write-u8 . write-byte) (peek-u8 . peek-char) (u8-ready? . char-ready?)
    (write-shared . write) (get-environment-variable . getenv)
    (string-for-each . for-each) (vector-for-each . for-each)
    (map-in-order . map) (first . car) (second . cadr) (third . caddr) (append! . append)
    (hash-table-size . hash-table-entries)))


;; ---------- numbers

;; floor ... of s7 give an exact integer for a flonum , R7RS a flonum
(define (r7:rounding f)
  (lambda (x)
    (if (and (float? x) (not (nan? x)) (not (infinite? x)) (< -9e18 x 9e18))
	(let ((r (exact->inexact (f x))))
	  (if (and (= r 0.0) (< x 0.0)) -0.0 r))
	(if (float? x) x (f x)))))
(define r7:floor (r7:rounding floor))
(define r7:ceiling (r7:rounding ceiling))
(define r7:round (r7:rounding round))
(define r7:truncate (r7:rounding truncate))

;; the result is a flonum when an argument is one
(define (r7:max x . r) (let ((m (apply max x r))) (if (and (not (float? m)) (or (float? x) (r7:any float? r))) (exact->inexact m) m)))
(define (r7:min x . r) (let ((m (apply min x r))) (if (and (not (float? m)) (or (float? x) (r7:any float? r))) (exact->inexact m) m)))

(define (r7:square x) (* x x))
(define (r7:finite? x) (not (or (nan? x) (infinite? x))))
(define (r7:integer? x) (or (integer? x) (and (float? x) (r7:finite? x) (= x (r7:floor x)))))
(define (r7:rational? x) (and (real? x) (r7:finite? x)))
(define (r7:exact-integer-sqrt n)
  (let loop ((r (let ((s (sqrt n))) (if (integer? s) s (inexact->exact (floor (exact->inexact s)))))))
    (cond ((> (* r r) n) (loop (- r 1)))
	  ((<= (* (+ r 1) (+ r 1)) n) (loop (+ r 1)))
	  (else (values r (- n (* r r)))))))
(define (r7:floor-quotient a b) (quotient (- a (modulo a b)) b))
(define (r7:floor/ a b) (values (r7:floor-quotient a b) (modulo a b)))
(define (r7:truncate/ a b) (values (quotient a b) (remainder a b)))
(define (r7:digit-value c) (and (char-numeric? c) (- (char->integer c) 48)))


;; ---------- booleans , symbols

(define (r7:all-same? type?)
  (lambda (x y . r) (and (type? x) (let loop ((l (cons y r))) (or (null? l) (and (eq? x (car l)) (loop (cdr l))))))))
(define r7:boolean=? (r7:all-same? boolean?))
(define r7:symbol=? (r7:all-same? symbol?))


;; ---------- strings , vectors , bytevectors

(define (r7:list-copy l) (if (pair? l) (cons (car l) (r7:list-copy (cdr l))) l))
(define (r7:end x end) (if (pair? end) (car end) (length x)))
(define* (r7:vector-copy v (start 0) end) (let ((end (or end (length v)))) (copy v (make-vector (- end start)) start end)))
(define* (r7:bytevector-copy v (start 0) end)
  (let ((end (or end (length v)))) (copy v (make-byte-vector (- end start)) start end)))
(define* (r7:string-copy s (start 0) end) (substring s start (or end (length s))))
(define* (r7:vector->list v (start 0) end) (vector->list v start (or end (length v))))
(define* (r7:vector->string v (start 0) end) (apply string (vector->list v start (or end (length v)))))
(define* (r7:string->vector s (start 0) end) (apply vector (string->list s start (or end (length s)))))
(define* (r7:copy! to at from (start 0) end) ; the two sequences can be the same one
  (let ((end (or end (length from))))
    (if (and (eq? to from) (< start at))
	(do ((i (- end 1) (- i 1)) (k (+ at (- end start 1)) (- k 1))) ((< i start) to) (set! (to k) (from i)))
	(do ((i start (+ i 1)) (k at (+ k 1))) ((>= i end) to) (set! (to k) (from i))))))
(define r7:vector-copy! r7:copy!)
(define r7:string-copy! r7:copy!)
(define r7:bytevector-copy! r7:copy!)
(define (r7:vector-append . vs) (apply vector (apply append (map vector->list vs))))
(define (r7:bytevector-append . vs) (apply byte-vector (apply append (map (lambda (v) (map values v)) vs))))
(define (r7:vector-map f v . vs) (apply vector (apply map (lambda args (apply f args)) v vs)))
(define (r7:string-map f s . ss) (apply string (apply map f s ss)))
(define* (r7:utf8->string b (start 0) end) (substring (byte-vector->string b) start (or end (length b))))
(define* (r7:string->utf8 s (start 0) end) (string->byte-vector (substring s start (or end (length s)))))


;; ---------- values , promises , parameters

(define (r7:call-with-values producer consumer) ; (values) of s7 is one unspecified value : no value here
  (call-with-values producer (lambda args (if (and (pair? args) (null? (cdr args)) (eq? (car args) (values))) (consumer) (apply consumer args)))))

(define r7:promise-tag (list 'promise))
(define (r7:promise done? value) (inlet 'r7:type r7:promise-tag 'state (cons done? value)))
(define (r7:promise? x) (and (let? x) (eq? (let-ref x 'r7:type) r7:promise-tag)))
(define (r7:make-promise x) (if (r7:promise? x) x (r7:promise #t x)))
(define (r7:force p)
  (if (not (r7:promise? p))
      p
      (let loop ()
	(let ((state (let-ref p 'state)))
	  (if (car state)
	      (cdr state)
	      (let ((q ((cdr state))) (state (let-ref p 'state)))
		(if (not (car state))
		    (let ((new (let-ref q 'state))) ; the promise q takes the place of p , without recursion
		      (set-car! state (car new))
		      (set-cdr! state (cdr new))
		      (let-set! q 'state state)))
		(loop)))))))

;; a parameter : a procedure , its cell (value . converter) is found by the procedure itself
(define r7:parameters (make-weak-hash-table 64 eq?))
(define (r7:make-parameter init . converter)
  (let* ((convert (if (pair? converter) (car converter) #f))
	 (cell (cons (if convert (convert init) init) convert))
	 (parameter (lambda () (car cell))))
    (hash-table-set! r7:parameters parameter cell)
    parameter))
(define (r7:call-with-parameters parameters vals thunk)
  (let* ((cells (map (lambda (p) (or (hash-table-ref r7:parameters p) (error 'wrong-type-arg "parameterize: ~S is not a parameter" p))) parameters))
	 (new (map (lambda (c v) (if (cdr c) ((cdr c) v) v)) cells vals)))
    (define (swap!) (set! new (map (lambda (c v) (let ((old (car c))) (set-car! c v) old)) cells new)))
    (dynamic-wind swap! thunk swap!)))


;; ---------- errors : an error of R7RS is an error of s7 , of type r7:error (message irritants object) or r7:raise (object)

(define r7:error-tag (list 'error-object))
(define (r7:make-error-object type message irritants) (inlet 'r7:type r7:error-tag 'type type 'message message 'irritants irritants))
(define (r7:error-object? x) (and (let? x) (eq? (let-ref x 'r7:type) r7:error-tag)))
(define (r7:error-object-message e) (let-ref e 'message))
(define (r7:error-object-irritants e) (let-ref e 'irritants))
(define (r7:read-error? e) (and (r7:error-object? e) (eq? (let-ref e 'type) 'read-error)))
(define (r7:file-error? e) (and (r7:error-object? e) (memq (let-ref e 'type) '(io-error file-error)) #t))

(define (r7:error-text e)
  (call-with-output-string
   (lambda (port)
     (let ((m (let-ref e 'message)))
       (if (string? m) (display m port) (write m port))
       (for-each (lambda (x) (write-char #\space port) (write x port)) (let-ref e 'irritants))))))

(define r7:handlers ()) ; the handlers of with-exception-handler , the innermost first

(define (r7:raise-to-handler obj)
  (let ((handlers r7:handlers))
    (dynamic-wind
     (lambda () (set! r7:handlers (cdr handlers)))
     (lambda () ((car handlers) obj))
     (lambda () (set! r7:handlers handlers)))))

(define (r7:signal obj)
  (if (r7:error-object? obj)
      (error 'r7:error "~A~*" (r7:error-text obj) obj)
      (error 'r7:raise "uncaught raise: ~S" obj)))
(define (r7:raise obj)
  (if (pair? r7:handlers)
      (begin (r7:raise-to-handler obj) (error 'r7:handler-returned "the handler of raise has returned: ~S" obj))
      (r7:signal obj)))
(define (r7:raise-continuable obj) (if (pair? r7:handlers) (r7:raise-to-handler obj) (r7:signal obj)))
(define (r7:error message . irritants) (r7:raise (r7:make-error-object 'error message irritants)))

;; the object of an error of s7 (type and info of its catch)
(define (r7:condition type info)
  (case type
    ((r7:raise) (cadr info))
    ((r7:error) (caddr info))
    (else
     (r7:make-error-object type
			   (catch #t
			     (lambda () (if (and (pair? info) (string? (car info))) (apply format #f info) (object->string (cons type info))))
			     (lambda ignored (object->string (cons type info))))
			   ()))))

;; (guard (e clause ...) body ...) : (r7:guard thunk handler) , handler is called with the object after the exit of the body
(define (r7:guard thunk handler)
  (let ((handlers r7:handlers))
    (catch #t
      (lambda ()
	(dynamic-wind (lambda () (set! r7:handlers ())) thunk (lambda () (set! r7:handlers handlers))))
      (lambda (type info) (set! r7:handlers handlers) (handler (r7:condition type info))))))

(define (r7:with-exception-handler handler thunk)
  (let ((handlers r7:handlers) (direct #f))
    (catch #t
      (lambda ()
	(dynamic-wind
	 (lambda () (set! r7:handlers (cons (lambda (obj) (handler obj)) handlers)))
	 thunk
	 (lambda () (set! r7:handlers handlers))))
      (lambda (type info) ; an error of s7 itself : the handler is called after the exit of the thunk
	(set! r7:handlers handlers)
	(if (memq type '(r7:raise r7:error r7:handler-returned))
	    (apply error type info)
	    (let ((obj (r7:condition type info))) (handler obj) (r7:signal obj)))))))


;; ---------- records : a let with the field r7:type (vector? pair? and procedure? are false)

(define r7:rtd-tag (list 'record-type))
(define (r7:make-rtd name fields) (inlet 'r7:type r7:rtd-tag 'name name 'fields fields))
(define (r7:rtd? x) (and (let? x) (eq? (let-ref x 'r7:type) r7:rtd-tag)))
(define (r7:record-rtd x) (let ((t (let-ref x 'r7:type))) (and (r7:rtd? t) t)))
(define (r7:record? x) (and (let? x) (r7:record-rtd x) #t))
(define (r7:rtd-name rtd) (let-ref rtd 'name))
(define (r7:rtd-field-names rtd) (let-ref rtd 'fields))
(define (r7:record-is? x rtd) (and (let? x) (eq? (let-ref x 'r7:type) rtd)))
(define (r7:wrong-record who x) (error 'wrong-type-arg "~A argument, ~A, is a record of another type or not a record" who (if (let? x) "a record" x)))
(define (r7:rtd-accessor rtd field)
  (lambda (x) (if (r7:record-is? x rtd) (let-ref x field) (r7:wrong-record field x))))
(define (r7:rtd-mutator rtd field)
  (lambda (x v) (if (r7:record-is? x rtd) (let-set! x field v) (r7:wrong-record field x))))


;; ---------- input and output

(define (r7:eof-object) #<eof>)
(define (r7:input-port-open? p) (not (port-closed? p)))
(define (r7:output-port-open? p) (not (port-closed? p)))
(define (r7:port? p) (or (input-port? p) (output-port? p)))
(define r7:binary-port? r7:port?)
(define r7:textual-port? r7:port?)
(define (r7:close-port p) (if (input-port? p) (close-input-port p) (close-output-port p)))
(define (r7:call-with-port port proc) (r7:call-with-values (lambda () (proc port)) (lambda vals (r7:close-port port) (apply values vals))))
(define* (r7:write-string s (port (current-output-port)) (start 0) end) (display (substring s start (or end (length s))) port))
(define* (r7:write-bytevector b (port (current-output-port)) (start 0) end)
  (do ((i start (+ i 1))) ((>= i (or end (length b)))) (write-byte (b i) port)))
(define* (r7:read-string k (port (current-input-port)))
  (let ((c (peek-char port)))
    (if (eof-object? c)
	c
	(call-with-output-string
	 (lambda (out) (do ((i 0 (+ i 1))) ((or (>= i k) (eof-object? (peek-char port)))) (write-char (read-char port) out)))))))
(define (r7:open-input-bytevector b) (open-input-string (byte-vector->string b)))
(define (r7:open-output-bytevector) (open-output-string))
(define (r7:get-output-bytevector p) (string->byte-vector (get-output-string p)))
(define* (r7:read-bytevector k (port (current-input-port)))
  (let ((s (r7:read-string k port))) (if (string? s) (string->byte-vector s) s)))
(define (r7:cons* x . l) (if (null? l) x (cons x (apply r7:cons* l))))
(define (r7:write-simple x . port) (apply r7:write x port))
(define (r7:write-shared x . port) (apply r7:write x port))
(define (r7:set-port-position! port position) (set! (port-position port) position))
(define (r7:newline . port) (apply newline port))


;; ---------- the process , the time , the environments

(define r7:command-line (r7:make-parameter (if (defined? 'r7:arguments) r7:arguments ()))) ; given by the script s7+ (tools/run.scm)
(define (r7:get-environment-variables) ())
(define (r7:current-jiffy) (inexact->exact (floor (* 1e6 (*s7* 'cpu-time)))))
(define (r7:jiffies-per-second) 1000000)
(define (r7:current-second) (exact->inexact (real-time)))
(define (r7:features) '(r7rs exact-closed ratios s7 scheme+))
(define r7:exit exit)


;; ---------- SRFI 1

(define (r7:xcons a b) (cons b a))
(define (r7:any pred l . ls)
  (if (null? ls)
      (let loop ((l l)) (and (pair? l) (if (null? (cdr l)) (pred (car l)) (or (pred (car l)) (loop (cdr l))))))
      (let loop ((ls (cons l ls))) (and (r7:every1 pair? ls) (or (apply pred (map car ls)) (loop (map cdr ls)))))))
(define (r7:every1 pred l) (or (null? l) (and (pred (car l)) (r7:every1 pred (cdr l)))))
(define (r7:every pred l . ls)
  (if (null? ls)
      (let loop ((l l)) (or (not (pair? l)) (if (null? (cdr l)) (pred (car l)) (and (pred (car l)) (loop (cdr l))))))
      (let loop ((ls (cons l ls)) (last #t))
	(if (r7:every1 pair? ls) (let ((v (apply pred (map car ls)))) (and v (loop (map cdr ls) v))) last))))
(define (r7:fold f acc l . ls)
  (if (null? ls)
      (let loop ((l l) (acc acc)) (if (pair? l) (loop (cdr l) (f (car l) acc)) acc))
      (let loop ((ls (cons l ls)) (acc acc))
	(if (r7:every1 pair? ls) (loop (map cdr ls) (apply f (append (map car ls) (list acc)))) acc))))
(define (r7:fold-right f acc l . ls)
  (if (null? ls)
      (let loop ((l (reverse l)) (acc acc)) (if (pair? l) (loop (cdr l) (f (car l) acc)) acc))
      (let loop ((ls (cons l ls)))
	(if (r7:every1 pair? ls) (apply f (append (map car ls) (list (loop (map cdr ls))))) acc))))
(define (r7:reduce f default l) (if (null? l) default (r7:fold f (car l) (cdr l))))
(define (r7:reduce-right f default l)
  (if (null? l) default (let loop ((l l)) (if (pair? (cdr l)) (f (car l) (loop (cdr l))) (car l)))))
(define (r7:unfold stop? mapper successor seed . tail)
  (let loop ((seed seed) (acc ()))
    (if (stop? seed) (append (reverse acc) (if (pair? tail) ((car tail) seed) ())) (loop (successor seed) (cons (mapper seed) acc)))))
(define (r7:unfold-right stop? mapper successor seed . tail)
  (let loop ((seed seed) (acc (if (pair? tail) (car tail) ()))) (if (stop? seed) acc (loop (successor seed) (cons (mapper seed) acc)))))
(define (r7:filter pred l) (let loop ((l l) (acc ())) (if (pair? l) (loop (cdr l) (if (pred (car l)) (cons (car l) acc) acc)) (reverse acc))))
(define (r7:remove pred l) (r7:filter (lambda (x) (not (pred x))) l))
(define (r7:partition pred l) (values (r7:filter pred l) (r7:remove pred l)))
(define (r7:filter-map f l . ls) (r7:filter values (apply map (lambda args (apply f args)) l ls)))
(define (r7:append-map f l . ls) (apply append (apply map (lambda args (apply f args)) l ls)))
(define (r7:find-tail pred l) (let loop ((l l)) (and (pair? l) (if (pred (car l)) l (loop (cdr l))))))
(define (r7:find pred l) (let ((t (r7:find-tail pred l))) (and t (car t))))
(define (r7:list-index pred l . ls)
  (let loop ((ls (cons l ls)) (i 0)) (and (r7:every1 pair? ls) (if (apply pred (map car ls)) i (loop (map cdr ls) (+ i 1))))))
(define (r7:count pred l . ls)
  (let loop ((ls (cons l ls)) (n 0)) (if (r7:every1 pair? ls) (loop (map cdr ls) (if (apply pred (map car ls)) (+ n 1) n)) n)))
(define (r7:iota n . r)
  (let ((start (if (pair? r) (car r) 0)) (step (if (and (pair? r) (pair? (cdr r))) (cadr r) 1)))
    (do ((i (- n 1) (- i 1)) (l () (cons (+ start (* i step)) l))) ((< i 0) l))))
(define (r7:last-pair l) (if (pair? (cdr l)) (r7:last-pair (cdr l)) l))
(define (r7:last l) (car (r7:last-pair l)))
(define (r7:take l k) (let loop ((l l) (k k) (acc ())) (if (= k 0) (reverse acc) (loop (cdr l) (- k 1) (cons (car l) acc)))))
(define (r7:drop l k) (if (= k 0) l (r7:drop (cdr l) (- k 1))))
(define (r7:proper-length l) (let loop ((l l) (n 0)) (if (pair? l) (loop (cdr l) (+ n 1)) n)))
(define (r7:take-right l k) (r7:drop l (- (r7:proper-length l) k)))
(define (r7:drop-right l k) (r7:take l (- (r7:proper-length l) k)))
(define (r7:split-at l k) (values (r7:take l k) (r7:drop l k)))
(define (r7:take-while pred l) (let loop ((l l) (acc ())) (if (and (pair? l) (pred (car l))) (loop (cdr l) (cons (car l) acc)) (reverse acc))))
(define (r7:drop-while pred l) (let loop ((l l)) (if (and (pair? l) (pred (car l))) (loop (cdr l)) l)))
(define (r7:span pred l) (values (r7:take-while pred l) (r7:drop-while pred l)))
(define (r7:break pred l) (r7:span (lambda (x) (not (pred x))) l))
(define (r7:delete x l . same) (let ((same? (if (pair? same) (car same) equal?))) (r7:remove (lambda (y) (same? x y)) l)))
(define (r7:delete-duplicates l . same)
  (let ((same? (if (pair? same) (car same) equal?)))
    (let loop ((l l) (acc ()))
      (if (pair? l) (loop (cdr l) (if (r7:any (lambda (y) (same? y (car l))) acc) acc (cons (car l) acc))) (reverse acc)))))
(define (r7:concatenate ls) (apply append ls))
(define (r7:append-reverse a b) (if (pair? a) (r7:append-reverse (cdr a) (cons (car a) b)) b))
(define (r7:alist-cons a b l) (cons (cons a b) l))
(define (r7:alist-copy l) (map (lambda (p) (if (pair? p) (cons (car p) (cdr p)) p)) l))
(define (r7:alist-delete x l . same) (let ((same? (if (pair? same) (car same) equal?))) (r7:remove (lambda (p) (same? x (car p))) l)))
(define (r7:list-tabulate n f) (map f (r7:iota n)))
(define (r7:make-initialized-list n f) (r7:list-tabulate n f))
(define (r7:proper-list? x) (or (null? x) (and (pair? x) (proper-list? x))))
(define (r7:list? x) (r7:proper-list? x)) ; list? of s7 is true for an improper list
(define (r7:dotted-list? x) (cond ((pair? x) (r7:dotted-list? (cdr x))) (else (not (null? x)))))
(define (r7:null-list? x) (null? x))
(define (r7:not-pair? x) (not (pair? x)))
(define (r7:fourth l) (list-ref l 3))
(define (r7:fifth l) (list-ref l 4))
(define (r7:unzip1 l) (map car l))
(define (r7:zip l . ls) (apply map list l ls))
(define (r7:lset-adjoin same? l . xs) (r7:fold (lambda (x l) (if (r7:any (lambda (y) (same? y x)) l) l (cons x l))) l xs))
(define (r7:lset-union same? . ls)
  (r7:reduce (lambda (l acc) (r7:fold (lambda (x acc) (if (r7:any (lambda (y) (same? y x)) acc) acc (cons x acc))) acc l)) () ls))
(define (r7:lset-intersection same? l . ls) (r7:filter (lambda (x) (r7:every1 (lambda (m) (r7:any (lambda (y) (same? x y)) m)) ls)) l))
(define (r7:lset-difference same? l . ls)
  (r7:filter (lambda (x) (r7:every1 (lambda (m) (not (r7:any (lambda (y) (same? x y)) m))) ls)) l))

;; ---------- hash tables (SRFI 69 and Gauche) : a value #f of s7 is an absent key , it is kept here under another object

(define r7:false (list #f))
(define (r7:in v) (or v r7:false))
(define (r7:out v) (and (not (eq? v r7:false)) v))
(define (r7:make-hash-table . args)
  (let ((same? (cond ((null? args) equal?) ((procedure? (car args)) (car args)) (else (case (car args) ((eq?) eq?) ((eqv?) eqv?) (else equal?))))))
    (if (memq same? (list eq? eqv? equal?)) (make-hash-table 8 same?) (make-hash-table 8 equal?))))
(define (r7:hash-table-set! h k v) (hash-table-set! h k (r7:in v)) (values))
(define (r7:hash-table-ref h k . r)
  (let ((v (hash-table-ref h k)))
    (cond (v (if (and (pair? r) (pair? (cdr r))) ((cadr r) (r7:out v)) (r7:out v)))
	  ((pair? r) ((car r)))
	  (else (r7:error "hash-table-ref: no value for the key" k)))))
(define (r7:hash-table-ref/default h k default) (let ((v (hash-table-ref h k))) (if v (r7:out v) default)))
(define (r7:hash-table-exists? h k) (and (hash-table-ref h k) #t))
(define r7:hash-table-contains? r7:hash-table-exists?)
(define (r7:hash-table-delete! h k) (hash-table-set! h k #f) (values))
(define (r7:hash-table->alist h) (map (lambda (p) (cons (car p) (r7:out (cdr p)))) h))
(define (r7:hash-table-keys h) (map car h))
(define (r7:hash-table-values h) (map (lambda (p) (r7:out (cdr p))) h))
(define (r7:hash-table-walk h f) (for-each (lambda (p) (f (car p) (r7:out (cdr p)))) (map values h)))
(define (r7:hash-table-fold h f acc) (r7:fold (lambda (p acc) (f (car p) (cdr p) acc)) acc (r7:hash-table->alist h)))
(define (r7:hash-table-update! h k f . r) (r7:hash-table-set! h k (f (apply r7:hash-table-ref h k r))))
(define (r7:hash-table-update!/default h k f default) (r7:hash-table-set! h k (f (r7:hash-table-ref/default h k default))))
(define (r7:hash-table-copy h . ignored) (copy h))
(define (r7:alist->hash-table l . args)
  (let ((h (apply r7:make-hash-table args))) (for-each (lambda (p) (if (not (hash-table-ref h (car p))) (r7:hash-table-set! h (car p) (cdr p)))) l) h))
(define (r7:hash x . bound) (let ((n (abs (hash-code x)))) (if (pair? bound) (modulo n (car bound)) n)))
(define r7:string-hash r7:hash)


;; ---------- SRFI 13 , a part

(define (r7:string-null? s) (= (length s) 0))
(define (r7:string-prefix? p s) (and (<= (length p) (length s)) (string=? p (substring s 0 (length p)))))
(define (r7:string-suffix? p s) (let ((n (length s)) (m (length p))) (and (<= m n) (string=? p (substring s (- n m))))))
(define (r7:string-join l . r)
  (let ((sep (if (pair? r) (car r) " ")))
    (if (null? l) "" (apply string-append (car l) (r7:append-map (lambda (s) (list sep s)) (cdr l))))))
(define (r7:string-contains s p) (string-position p s))
(define (r7:string-take s n) (substring s 0 n))
(define (r7:string-drop s n) (substring s n))
(define (r7:string-take-right s n) (substring s (- (length s) n)))
(define (r7:string-drop-right s n) (substring s 0 (- (length s) n)))


;; ---------- used by the code that the expander writes

(define (r7:case-lambda . clauses) ; (minimum . exact?) procedure ...
  (lambda args
    (let ((n (length args)))
      (let loop ((cs clauses))
	(cond ((null? cs) (error 'wrong-number-of-args "case-lambda: no clause for ~D arguments: ~S" n args))
	      ((if (cdaar cs) (= n (caaar cs)) (>= n (caaar cs))) (apply (cdar cs) args))
	      (else (loop (cdr cs))))))))

(define (r7:unspecified) (if #f #f))


;; ---------- the numbers read
;; string->number of s7 does not know +i , -i , 1+i , and gives 0.0 for the smallest flonums ; the symbols + - ... are not numbers
(define (r7:string->number s . radix+)
  (define radix (if (equal? radix+ '(10)) () radix+))
  (let ((n (length s)))
    (define (real t) (let ((x (r7:string->real t radix))) (and x (real? x) x)))
    (cond ((= n 0) #f)
	  ((and (> n 2) (char=? (s 0) #\#)) ; #e #i #b #o #d #x
	   (let ((next (lambda radix (apply r7:string->number (substring s 2) radix))))
	     (case (s 1)
	       ((#\e #\E) (let ((x (apply next radix))) (and x (inexact->exact x))))
	       ((#\i #\I) (let ((x (apply next radix))) (and x (exact->inexact x))))
	       ((#\b #\B) (next 2))
	       ((#\o #\O) (next 8))
	       ((#\d #\D) (next 10))
	       ((#\x #\X) (next 16))
	       (else #f))))
	  ((and (> n 1) (char=? (s (- n 1)) #\i)) ; a+bi : the last sign that is not the one of an exponent begins the imaginary part
	   (let loop ((i (- n 2)))
	     (cond ((< i 0) #f)
		   ((and (memv (s i) '(#\+ #\-)) (not (and (> i 1) (memv (s (- i 1)) '(#\e #\E)) (char-numeric? (s (- i 2))))))
		    (let ((re (if (= i 0) 0 (real (substring s 0 i))))
			  (im (if (= i (- n 2)) (if (char=? (s i) #\+) 1 -1) (real (substring s i (- n 1))))))
		      (and re im (complex re im))))
		   (else (loop (- i 1))))))
	  (else (r7:string->real s radix)))))
;; s7 reads some decimal numbers with an error on the last bits (6225956612965e-4 , 0.00012345678901234567) : their value is computed
;; here , with pairs of flonums (high . low) , of 106 bits : the flonum is the one of the reader of Racket ; s7 is kept for the
;; numbers smaller than 1e-270 or greater than 1e290
(define (r7:string->real s radix)
  (if (null? radix) (r7:decimal s) (apply string->number s radix)))

(define (r7:two-sum a b) (let* ((s (+ a b)) (t (- s a))) (cons s (+ (- a (- s t)) (- b t)))))
(define (r7:two-product a b)
  (let* ((p (* a b))
	 (t (* a 134217729.0)) (a1 (- t (- t a))) (a2 (- a a1))
	 (t (* b 134217729.0)) (b1 (- t (- t b))) (b2 (- b b1)))
    (cons p (+ (- (* a1 b1) p) (* a1 b2) (* a2 b1) (* a2 b2)))))
(define (r7:pair+ x y) (let ((s (r7:two-sum (car x) (car y)))) (r7:two-sum (car s) (+ (cdr s) (cdr x) (cdr y)))))
(define (r7:pair* x y) (let ((p (r7:two-product (car x) (car y)))) (r7:two-sum (car p) (+ (cdr p) (* (car x) (cdr y)) (* (cdr x) (car y))))))
(define (r7:pair/ x y)
  (let* ((q (/ (car x) (car y))) (p (r7:pair* (cons q 0.0) y)) (d (r7:pair+ x (cons (- (car p)) (- (cdr p))))) (q2 (/ (car d) (car y)))
	 (p2 (r7:pair* (cons q2 0.0) y)) (d2 (r7:pair+ d (cons (- (car p2)) (- (cdr p2))))))
    (r7:pair+ (r7:two-sum q q2) (cons (/ (car d2) (car y)) 0.0))))
(define (r7:integer->pair n) (cons (exact->inexact n) 0.0)) ; n of 15 digits at most
(define r7:powers-of-ten
  (let ((v (make-vector 311)))
    (do ((i 0 (+ i 1))) ((> i 310) v)
      (set! (v i) (if (<= i 22) (cons (exact->inexact (let loop ((k i) (n 1)) (if (or (= k 0) (>= n 1000000000000000000)) (if (= k 0) n (* (exact->inexact n) (loop k 1))) (loop (- k 1) (* n 10))))) 0.0)
		      (if (<= i 308) (r7:pair* (v (- i 22)) (v 22)) #f))))))

;; [+-]digits[.digits][e[+-]digits] ; the other texts are read by s7
(define (r7:decimal s)
  (define n (length s))
  (define (finish i m1 m2 count2 e digits negative? float?) ; (m1 10^count2 + m2) 10^e
    (let* ((x (cond ((= i n) 0) ((= (+ i 1) n) #f) (else (string->number (substring s (if (and (char=? (s (+ i 1)) #\+) (< (+ i 2) n)) (+ i 2) (+ i 1))))))) (float? (or float? (< i n))))
      (cond ((or (= digits 0) (not (integer? x)) (> (abs x) 100000)) (string->number s))
	    ((and (not float?) (or (= digits 1) (string->number s)) (<= n 18)) (string->number s)) ; an integer
	    ((and (not float?) (or (provided? 'gmp) (not (r7:big-integer? s)))) (string->number s))
	    ((= m1 m2 0) (if negative? -0.0 0.0))
	    (else
	     (let ((e (+ e x)))
	       (if (<= -270 (+ e count2) 270)
		   (let* ((m (r7:integer->pair m1))
			  (m (if (= count2 0) m (r7:pair+ (r7:pair* m (r7:powers-of-ten count2)) (r7:integer->pair m2))))
			  (y (car (cond ((= e 0) m) ((< -309 e 0) (r7:pair/ m (r7:powers-of-ten (- e)))) ((< 0 e 309) (r7:pair* m (r7:powers-of-ten e))) (else '(#f))))))
		     (if y (if negative? (- y) y) (string->number s)))
		   (let ((y (string->number s))) (if (integer? y) (exact->inexact y) y))))))))
  (define start (if (and (> n 0) (memv (s 0) '(#\+ #\-))) 1 0))
  (let loop ((i start) (m1 0) (c1 0) (m2 0) (c2 0) (e 0) (point? #f) (digits 0))
    (if (or (= i n) (memv (s i) '(#\e #\E)))
	(finish i m1 m2 c2 e digits (and (= start 1) (char=? (s 0) #\-)) point?)
	(let ((c (s i)))
	  (cond ((char=? c #\.) (if point? (string->number s) (loop (+ i 1) m1 c1 m2 c2 e #t digits)))
		((not (char-numeric? c)) (string->number s))
		(else
		 (let ((d (- (char->integer c) 48)) (e2 (if point? (- e 1) e)))
		   (cond ((and (= m1 0) (= d 0)) (loop (+ i 1) 0 0 0 0 e2 point? (+ digits 1))) ; the zeros at the beginning
			 ((< c1 15) (loop (+ i 1) (+ (* m1 10) d) (+ c1 1) 0 0 e2 point? (+ digits 1)))
			 ((< c2 15) (loop (+ i 1) m1 c1 (+ (* m2 10) d) (+ c2 1) e2 point? (+ digits 1)))
			 (else (loop (+ i 1) m1 c1 m2 c2 (if point? e (+ e 1)) point? (+ digits 1)))))))))))

(define (r7:big-integer? s) ; an integer of more than 64 bits : without GMP a flonum , as the operations of s7 give
  (let* ((digits (substring s (if (memv (s 0) '(#\+ #\-)) 1 0))) (digits (let loop ((k 0)) (if (and (< k (- (length digits) 1)) (char=? (digits k) #\0)) (loop (+ k 1)) (substring digits k)))) (n (length digits)))
    (or (> n 19) (and (= n 19) (string>? digits "9223372036854775807")))))

;; the numbers #~0.12345678901234568 of the converted code : those that s7 reads with an error
(set! *#readers* (cons (cons #\~ (lambda (s) (r7:string->number (substring s 1)))) *#readers*))


;; ---------- the identifiers renamed by the macros (expander.scm) : syntax->datum of Scheme+ takes away the renaming

(define x:aliases (make-hash-table 4096 eq?)) ; alias -> (symbol . environment)
(define (x:base id) (let ((a (hash-table-ref x:aliases id))) (if a (x:base (car a)) id)))

(define (x:strip x) ; a datum without alias ; the same object when there is none
  (cond ((symbol? x) (x:base x))
	((pair? x) (let ((a (x:strip (car x))) (d (x:strip (cdr x)))) (if (and (eq? a (car x)) (eq? d (cdr x))) x (cons a d))))
	((vector? x) (let ((l (map x:strip x))) (if (r7:every eq? l (vector->list x)) x (apply vector l))))
	(else x)))
