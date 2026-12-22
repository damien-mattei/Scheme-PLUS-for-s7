;; a library that gives names of s7 with another value : the converter excludes them from the other imports ; it
;; overloads also the · of a library of Scheme+ , given by its name
(define-library (my lib)
  (import (scheme base) (except (Scheme+) ·))
  (export · squares sum-below twice max (rename my-quotient quotient))
  (begin
    (define (twice x) {x * 2})
    (define (max a b) {a + b})            ; not the max of s7
    (define (my-quotient a b) (list 'q a b))
    (define (dot a b) (apply + (map * a b)))
    (overload-operator · (Scheme+ multiply) dot (list? list?))
    ;; for-each-in after this overload : its expansion failed when the compiler and the overload loaded each one (Scheme+ multiply)
    (define (sum-below n)
      {s <+ 0}
      (for-each-in (i (in-range n)) {s <- s + i})
      s)
    ANNOTATION-ON
    (define (squares n)
      (type vector? v)
      (type ℕ i n)
      {v <+ (make-vector n 0)}
      (for-each-in (i (in-range n)) {v[i] <- i * i})
      v)))
