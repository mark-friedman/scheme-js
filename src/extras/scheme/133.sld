;; (srfi 133) library
;;
;; Vector library (R7RS-compatible), matching SRFI 133 / (scheme vector).
;; R7RS-small vector procedures whose signatures and behavior match SRFI 133 are
;; re-exported from (scheme base); `vector-for-each` is defined locally so
;; unequal vector lengths terminate at the shortest vector as SRFI 133 specifies.
;;
;; The file is `133.sld` because every library resolver finds a library's file
;; by the last part of its name.

(define-library (srfi 133)
  (import (except (scheme base) vector-for-each)
          (scheme case-lambda))
  (export
    ;; Constructors
    make-vector vector vector-unfold vector-unfold-right
    vector-copy vector-reverse-copy vector-append vector-concatenate
    vector-append-subvectors
    ;; Predicates
    vector? vector-empty? vector=
    ;; Selectors
    vector-ref vector-length
    ;; Iteration
    vector-fold vector-fold-right vector-map vector-map!
    vector-for-each vector-count vector-cumulate
    ;; Searching
    vector-index vector-index-right vector-skip vector-skip-right
    vector-binary-search vector-any vector-every vector-partition
    ;; Mutators
    vector-set! vector-swap! vector-fill! vector-reverse!
    vector-copy! vector-reverse-copy!
    vector-unfold! vector-unfold-right!
    ;; Conversion
    vector->list reverse-vector->list list->vector reverse-list->vector
    vector->string string->vector)
  (include "vector_lib.scm"))
