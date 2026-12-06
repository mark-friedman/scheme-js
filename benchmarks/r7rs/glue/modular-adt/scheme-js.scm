;;; scheme-js.scm -- what modular-adt.scm needs that R7RS-small lacks, for
;;; Scheme-JS in every configuration but main's interpreter: its own SRFI 133.
;;; The harness inserts it after the program's import declaration.

(import (only (srfi 133) vector-unfold vector-fold))
