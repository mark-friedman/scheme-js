;;; scheme-js.scm -- what sjscompiler.scm needs that R7RS-small lacks, for
;;; Scheme-JS, in every configuration but main's interpreter: its own SRFI 1, 151 and 152.
;;;
;;; Made by benchmarks/r7rs/sjscompiler/make.scm, which says where each
;;; procedure comes from and why. The harness inserts it after the program's
;;; import declaration.

(import (only (srfi 1) cons* iota take drop drop-right last count fold fold-right append-map filter-map map-in-order filter remove find any every list-index take-while delete delete-duplicates lset-union)
        (only (srfi 151) bitwise-not bitwise-and bitwise-ior arithmetic-shift bit-set?)
        (only (srfi 152) string-every string-contains-right string-concatenate string-concatenate-reverse string-join))
