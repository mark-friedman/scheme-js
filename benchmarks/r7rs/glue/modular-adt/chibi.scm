;;; chibi.scm -- what modular-adt.scm needs that R7RS-small lacks, for
;;; Chibi: its own SRFI 133.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

(import (only (srfi 133) vector-unfold vector-fold))
