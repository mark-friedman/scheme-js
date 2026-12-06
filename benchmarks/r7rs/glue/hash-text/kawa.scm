;;; kawa.scm -- what hash-text.scm needs that R7RS-small lacks, for
;;; Kawa: its own SRFI 1 and 69, and SRFI 13's and 152's strings built in.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

(import (only (srfi 1) iota)
        (rename (only (srfi 69) make-hash-table hash-table-set! hash-table-ref/default hash-by-identity string-hash hash)
                (make-hash-table srfi-69-make-hash-table)
                (hash-table-set! srfi-69-hash-table-set!)
                (hash-table-ref/default srfi-69-hash-table-ref/default)
                (hash srfi-69-hash)))
(define srfi-69-string-hash string-hash)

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
;; SRFI 125's, as far as the program uses them, over SRFI 69's tables, which take an equality and a hash.

;; /**
;;  * A hash table keyed by a comparator's equality.
;;  * @param {procedure} comparator - The comparator: its equality.
;;  * @returns {*} The table.
;;  */
(define (make-hash-table comparator)
  (cond ((eq? comparator eq?) (srfi-69-make-hash-table eq? hash-by-identity))
        ((eq? comparator string=?) (srfi-69-make-hash-table string=? srfi-69-string-hash))
        (else (srfi-69-make-hash-table equal? srfi-69-hash))))

;; /**
;;  * Associates a value with a key in a table.
;;  */
(define (hash-table-set! table key value) (srfi-69-hash-table-set! table key value))

;; /**
;;  * The value a table holds for a key, or a default.
;;  */
(define (hash-table-ref/default table key default) (srfi-69-hash-table-ref/default table key default))
