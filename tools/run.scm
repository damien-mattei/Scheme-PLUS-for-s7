;; run.scm
;; s7 version , written for Scheme+ for s7
;;
;; runs a program : the script s7+ gives its name and its arguments in the environment , s7 accepts only one argument. An error
;; that the program does not catch is displayed on the standard error , the exit code is 1 (s7 alone gives 0).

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


(define r7:arguments ; one on each line of the variable
  (let ((text (getenv "SCHEME_PLUS_S7_ARGUMENTS")))
    (let loop ((i 0) (start 0) (l ()))
      (if (= i (length text)) (reverse l) (if (char=? (text i) #\newline) (loop (+ i 1) (+ i 1) (cons (substring text start i) l)) (loop (+ i 1) start l))))))
(define r7:program (car r7:arguments))

(catch #t
  (lambda () (load r7:program))
  (lambda (type info)
    (let ((line (let-ref (owlet) 'error-line)) (file (let-ref (owlet) 'error-file)))
      (flush-output-port)
      (display "error : " *stderr*)
      (display (cond ((defined? 'r7:condition) (r7:error-text (r7:condition type info)))
		     ((and (pair? info) (string? (car info))) (apply format #f info))
		     (else (list type info)))
	       *stderr*)
      (if (and (string? file) (integer? line)) (format *stderr* " (~A , line ~A)" file line))
      (newline *stderr*)
      (exit 1))))
(exit 0)
