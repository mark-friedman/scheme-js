;;; chibi.scm -- what sjscompiler.scm needs that R7RS-small lacks, for
;;; Chibi: its own SRFI 1 and 151, and SRFI 130's string procedures, whose string-contains-right gives a cursor. Its string-every answers #f whenever it is given a start, so that one is Scheme-JS's.
;;;
;;; Made by benchmarks/r7rs/sjscompiler/make.scm, which says where each
;;; procedure comes from and why. The harness inserts it after the program's
;;; import declaration.

(import (only (srfi 1) cons* iota take drop drop-right last count fold fold-right append-map filter-map map-in-order filter remove find any every list-index take-while delete delete-duplicates lset-union)
        (only (srfi 151) bitwise-not bitwise-and bitwise-ior arithmetic-shift bit-set?)
        (only (srfi 130) string-concatenate-reverse string-join string-cursor->index)
        (rename (only (srfi 130) string-contains-right)
                (string-contains-right srfi-130-string-contains-right)))
(define (string-contains-right s1 s2)
  (let ((cursor (srfi-130-string-contains-right s1 s2)))
    (and cursor (string-cursor->index s1 cursor))))

;; string-every string-concatenate:
;; Scheme-JS's, from src/extras/scheme/.

;; /**
;;  * Signals an error unless an argument is a procedure.
;;  * @param {string} who - The procedure checking, for the message.
;;  * @param {*} f - The argument.
;;  * @returns {unspecified}
;;  */
(define (string-check-procedure who f)
  (if (not (procedure? f))
      (error (string-append who ": expected a procedure") f)))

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
;;  * Whether a predicate holds for every character of a range: #f at the first
;;  * failure, else the last result, or #t for an empty range.
;;  * @param {procedure} pred - Takes a character.
;;  * @param {string} s - The string.
;;  * @param {integer} [start] - Where to begin.
;;  * @param {integer} [end] - Where to stop.
;;  * @returns {*} The result.
;;  */
(define (string-every pred s . range)
  (string-check-procedure "string-every" pred)
  (let* ((r (string-range "string-every" s range)) (end (cdr r)))
    (let loop ((i (car r)) (last #t))
      (if (>= i end)
          last
          (let ((v (pred (string-ref s i))))
            (and v (loop (+ i 1) v)))))))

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
