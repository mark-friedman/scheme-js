;;; biwascheme.scm -- what hash-text.scm needs that R7RS-small lacks, for
;;; BiwaScheme: R6RS's hashtables, and iota, string-split and string-join, built
;;; in.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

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
;; SRFI 125's, as far as the program uses them, over R6RS's hashtables.

;; /**
;;  * A hash table keyed by a comparator's equality.
;;  * @param {procedure} comparator - The comparator: its equality.
;;  * @returns {*} The table.
;;  */
(define (make-hash-table comparator)
  (cond ((eq? comparator eq?) (make-eq-hashtable))
        ((eq? comparator string=?) (make-hashtable string-hash string=?))
        (else (make-hashtable equal-hash equal?))))

;; /**
;;  * Associates a value with a key in a table.
;;  */
(define (hash-table-set! table key value) (hashtable-set! table key value))

;; /**
;;  * The value a table holds for a key, or a default.
;;  */
(define (hash-table-ref/default table key default) (hashtable-ref table key default))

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

;; string-contains string-prefix?:
;; written for this glue.

;; /**
;;  * SRFI 152's string-contains, without its ranges: where the second string
;;  * first occurs in the first, or #f.
;;  * @param {string} s - The string searched.
;;  * @param {string} pattern - What is looked for.
;;  * @returns {integer|boolean}
;;  */
(define (string-contains s pattern)
  (string-search s pattern 0))

;; /**
;;  * SRFI 152's string-prefix?, without its ranges: whether the first string
;;  * begins the second.
;;  * @param {string} prefix - What it may begin with.
;;  * @param {string} s - The string.
;;  * @returns {boolean}
;;  */
(define (string-prefix? prefix s)
  (let ((m (string-length prefix)))
    (and (<= m (string-length s))
         (let compare ((j 0))
           (or (= j m)
               (and (char=? (string-ref prefix j) (string-ref s j))
                    (compare (+ j 1))))))))
