;;; chibi.scm -- what hash-text.scm needs that R7RS-small lacks, for
;;; Chibi: its own SRFI 1, 125 and 128, and SRFI 130's strings. It has no SRFI
;;; 152's string-split.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

(import (only (srfi 1) iota)
        (only (srfi 125) make-hash-table hash-table-set! hash-table-ref/default)
        (only (srfi 128) make-comparator make-eq-comparator make-default-comparator string-hash)
        (only (srfi 130) string-join string-contains string-prefix?))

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
