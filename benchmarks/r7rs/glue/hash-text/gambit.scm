;;; gambit.scm -- what hash-text.scm needs that R7RS-small lacks, for
;;; Gambit's interpreter and Gambit compiled to JavaScript: its own tables, iota
;;; built in and SRFI 13's strings. Its compiler has no let-values.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

(import (only (srfi 13) string-join string-contains string-prefix?))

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
;; SRFI 125's, as far as the program uses them, over Gambit's own tables, whose hash make-table chooses from the equality.

;; /**
;;  * A hash table keyed by a comparator's equality.
;;  * @param {procedure} comparator - The comparator: its equality.
;;  * @returns {*} The table.
;;  */
(define (make-hash-table comparator)
  (make-table test: comparator))

;; /**
;;  * Associates a value with a key in a table.
;;  */
(define (hash-table-set! table key value) (table-set! table key value))

;; /**
;;  * The value a table holds for a key, or a default.
;;  */
(define (hash-table-ref/default table key default) (table-ref table key default))

(define string-hash string=?-hash)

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

;; Gambit's compiler, unlike its interpreter, has no let-values or
;; let*-values: it compiles either as a call to an unbound variable. Both are
;; given here by its receive; let-values only with one binding, where it and
;; let*-values agree.
(define-syntax let-values
  (syntax-rules ()
    ((_ ((formals expression)) body ...) (receive formals expression body ...))))
(define-syntax let*-values
  (syntax-rules ()
    ((_ () body ...) (let () body ...))
    ((_ ((formals expression) binding ...) body ...)
     (receive formals expression (let*-values (binding ...) body ...)))))
