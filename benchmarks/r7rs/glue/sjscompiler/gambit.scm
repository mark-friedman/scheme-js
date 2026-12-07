;;; gambit.scm -- what sjscompiler.scm needs that R7RS-small lacks, for
;;; Gambit's interpreter and Gambit compiled to JavaScript: its own SRFI 1 and SRFI 13's string procedures, and SRFI 151's built in. It has no SRFI 152, and SRFI 13 has no string-contains-right, so that one is Scheme-JS's. Its compiler has no let-values or let*-values, so those are given by its receive.
;;;
;;; Made by benchmarks/r7rs/sjscompiler/make.scm, which says where each
;;; procedure comes from and why. The harness inserts it after the program's
;;; import declaration.

(import (only (srfi 1) cons* iota take drop drop-right last count fold fold-right append-map filter-map map-in-order filter remove find any every list-index take-while delete delete-duplicates lset-union)
        (only (srfi 13) string-concatenate-reverse string-every string-join))
(define-syntax let-values
  (syntax-rules ()
    ((_ ((formals expression)) body ...) (receive formals expression body ...))))
(define-syntax let*-values
  (syntax-rules ()
    ((_ () body ...) (let () body ...))
    ((_ ((formals expression) binding ...) body ...)
     (receive formals expression (let*-values (binding ...) body ...)))))

;; string-contains-right string-concatenate:
;; Scheme-JS's, from src/extras/scheme/.

;; /**
;;  * The start and end indices a procedure was given, defaulting to the whole
;;  * string, after checking them.
;;  * @param {string} who - The procedure checking, for the message.
;;  * @param {string} s - The string.
;;  * @param {list} range - The optional arguments: '(), (start) or (start end).
;;  * @returns {pair} (start . end).
;;  */
(define (string-range who s range)
  (if (not (string? s)) (error (string-append who ": expected a string") s))
  (let* ((n (string-length s))
         (start (if (pair? range) (car range) 0))
         (end (if (and (pair? range) (pair? (cdr range))) (cadr range) n)))
    (if (not (and (exact-integer? start) (exact-integer? end) (<= 0 start end n)))
        (error (string-append who ": index out of range") start end))
    (cons start end)))

;; /**
;;  * The ranges of two strings a procedure was given, from its optional
;;  * arguments start1 end1 start2 end2.
;;  * @param {string} who - The procedure, for messages.
;;  * @param {string} s1 - The first string.
;;  * @param {string} s2 - The second.
;;  * @param {list} range - The optional arguments.
;;  * @returns {list} (start1 end1 start2 end2).
;;  */
(define (two-ranges who s1 s2 range)
  (let ((r1 (string-range who s1 (if (pair? range) range '())))
        (r2 (string-range who s2 (if (and (pair? range) (pair? (cdr range))) (cddr range) '()))))
    (list (car r1) (cdr r1) (car r2) (cdr r2))))

;; /**
;;  * Whether s2[start2, end2) occurs in s1 at index i.
;;  * @param {string} s1 - The string searched.
;;  * @param {integer} i - Where in it.
;;  * @param {string} s2 - The string sought.
;;  * @param {integer} start2 - Where its range begins.
;;  * @param {integer} end2 - Where it ends.
;;  * @returns {boolean}
;;  */
(define (occurs-at? s1 i s2 start2 end2)
  (let loop ((k 0))
    (or (= (+ start2 k) end2)
        (and (char=? (string-ref s1 (+ i k)) (string-ref s2 (+ start2 k)))
             (loop (+ k 1))))))

;; /**
;;  * The index in s1 at which a range of s2 last occurs within a range of s1.
;;  * @param {string} s1 - The string searched.
;;  * @param {string} s2 - The string sought.
;;  * @param {...integer} range - start1 end1 start2 end2, all optional.
;;  * @returns {integer|boolean} The index, or #f.
;;  */
(define (string-contains-right s1 s2 . range)
  (let* ((r (two-ranges "string-contains-right" s1 s2 range))
         (start1 (car r)) (end1 (cadr r)) (start2 (caddr r)) (end2 (cadddr r)))
    (let loop ((i (- end1 (- end2 start2))))
      (cond ((< i start1) #f)
            ((occurs-at? s1 i s2 start2 end2) i)
            (else (loop (- i 1)))))))

;; /**
;;  * The strings in a list, appended. Built one at a time: that is linear, not
;;  * quadratic, because a JavaScript engine joins strings as a rope and
;;  * flattens it once, when it is read.
;;  * @param {list} strings - The strings.
;;  * @returns {string} The result.
;;  */
(define (string-concatenate strings)
  (let loop ((strings strings) (acc ""))
    (if (null? strings) acc (loop (cdr strings) (string-append acc (car strings))))))
