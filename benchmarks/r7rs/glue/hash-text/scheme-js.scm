;;; scheme-js.scm -- what hash-text.scm needs that R7RS-small lacks, for
;;; Scheme-JS in every configuration but main's interpreter: its own SRFI 1,
;;; 125, 128 and 152. The harness inserts it after the program's import
;;; declaration.

(import (only (srfi 1) iota)
        (only (srfi 125) make-hash-table hash-table-set! hash-table-ref/default)
        (only (srfi 128) make-comparator make-eq-comparator make-default-comparator string-hash)
        (only (srfi 152) string-split string-join string-contains string-prefix?))
