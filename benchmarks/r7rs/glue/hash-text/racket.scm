;;; racket.scm -- what hash-text.scm needs that R7RS-small lacks, for
;;; Racket: its own hash tables and SRFI 13's procedures of strings. Its SRFI 1,
;;; and SRFI 13's string-join, take Racket's immutable pairs, and the pairs of
;;; its R7RS are mutable, so those are Scheme-JS's.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

(import (only (racket base) make-hasheq make-hash hash-set! hash-ref)
        (only (srfi 13) string-contains string-prefix? string-hash))

;; iota, and what it calls:
;; Scheme-JS's, from src/extras/scheme/list_lib.scm.

;; /**
;;  * Signals an error unless an argument is a non-negative exact integer.
;;  * @param {string} who - The procedure checking, for the message.
;;  * @param {*} k - The argument.
;;  * @returns {unspecified}
;;  */
(define (check-count who k)
  (if (not (and (exact-integer? k) (>= k 0)))
      (error (string-append who ": expected a non-negative exact integer") k)))

;; /**
;;  * The numbers start, start+step, ... -- count of them.
;;  * @param {integer} count - How many.
;;  * @param {number} [start=0] - The first.
;;  * @param {number} [step=1] - The difference between successive numbers.
;;  * @returns {list} The numbers.
;;  */
(define (iota count . options)
  (check-count "iota" count)
  (let ((start (if (pair? options) (car options) 0))
        (step (if (and (pair? options) (pair? (cdr options))) (cadr options) 1)))
    (let loop ((i (- count 1)) (acc '()))
      (if (< i 0) acc (loop (- i 1) (cons (+ start (* i step)) acc))))))

;; make-comparator make-eq-comparator make-default-comparator:
;; written for this glue.

;; SRFI 128's comparators, as far as the program uses them: a table is made
;; from one, and needs only its equality, so here a comparator is its
;; equality predicate.

;; /**
;;  * A comparator of a type test, an equality, an ordering and a hash.
;;  * @returns {procedure} The equality.
;;  */
(define (make-comparator type-test equality ordering hash) equality)

;; /**
;;  * The comparator of `eq?`.
;;  * @returns {procedure}
;;  */
(define (make-eq-comparator) eq?)

;; /**
;;  * The default comparator, whose equality is `equal?`'s.
;;  * @returns {procedure}
;;  */
(define (make-default-comparator) equal?)

;; make-hash-table hash-table-set! hash-table-ref/default:
;; SRFI 125's, as far as the program uses them, over Racket's own hash tables: make-hash's equal? takes strings.

;; /**
;;  * A hash table keyed by a comparator's equality.
;;  * @param {procedure} comparator - The comparator: its equality.
;;  * @returns {*} The table.
;;  */
(define (make-hash-table comparator)
  (if (eq? comparator eq?) (make-hasheq) (make-hash)))

;; /**
;;  * Associates a value with a key in a table.
;;  */
(define (hash-table-set! table key value) (hash-set! table key value))

;; /**
;;  * The value a table holds for a key, or a default.
;;  */
(define (hash-table-ref/default table key default) (hash-ref table key default))

;; string-search, which string-split calls:
;; written for this glue.

;; /**
;;  * Where a string first occurs in another at or after a position, or #f.
;;  * @param {string} s - The string searched.
;;  * @param {string} pattern - What is looked for.
;;  * @param {integer} from - Where to begin.
;;  * @returns {integer|boolean} The index, or #f.
;;  */
(define (string-search s pattern from)
  (let ((n (string-length s))
        (m (string-length pattern)))
    (let search ((i from))
      (and (<= (+ i m) n)
           (let compare ((j 0))
             (cond ((= j m) i)
                   ((char=? (string-ref s (+ i j)) (string-ref pattern j)) (compare (+ j 1)))
                   (else (search (+ i 1)))))))))

;; string-split:
;; written for this glue.

;; /**
;;  * SRFI 152's string-split, with its default grammar, infix, and no limit:
;;  * the pieces of a string between occurrences of a delimiter.
;;  * @param {string} s - The string.
;;  * @param {string} delimiter - What separates the pieces; not empty.
;;  * @returns {list} The pieces, in order: none for an empty string.
;;  */
(define (string-split s delimiter)
  (let ((n (string-length s))
        (m (string-length delimiter)))
    (if (= n 0)
        '()
        (let loop ((start 0) (pieces '()))
          (let ((at (string-search s delimiter start)))
            (if at
                (loop (+ at m) (cons (substring s start at) pieces))
                (reverse (cons (substring s start n) pieces))))))))

;; string-join:
;; Scheme-JS's, from src/extras/scheme/string_lib.scm.

;; /**
;;  * Strings joined by a delimiter. The grammar says where delimiters go:
;;  * `infix` between the strings, `strict-infix` the same but refusing an
;;  * empty list, `prefix` before each and `suffix` after each.
;;  * @param {list} strings - The strings.
;;  * @param {string} [delimiter=" "] - The delimiter.
;;  * @param {symbol} [grammar='infix] - Where it goes.
;;  * @returns {string} The result.
;;  */
(define (string-join strings . options)
  (let ((delimiter (if (pair? options) (car options) " "))
        (grammar (if (and (pair? options) (pair? (cdr options))) (cadr options) 'infix)))
    (cond ((and (null? strings) (eq? grammar 'strict-infix))
           (error "string-join: an empty list cannot be joined with a strict-infix grammar"))
          ((null? strings) "")
          ((eq? grammar 'prefix)
           (let loop ((xs strings) (acc ""))
             (if (null? xs) acc (loop (cdr xs) (string-append acc delimiter (car xs))))))
          ((eq? grammar 'suffix)
           (let loop ((xs strings) (acc ""))
             (if (null? xs) acc (loop (cdr xs) (string-append acc (car xs) delimiter)))))
          ((memq grammar '(infix strict-infix))
           (let loop ((xs (cdr strings)) (acc (car strings)))
             (if (null? xs) acc (loop (cdr xs) (string-append acc delimiter (car xs))))))
          (else (error "string-join: unknown grammar" grammar)))))
