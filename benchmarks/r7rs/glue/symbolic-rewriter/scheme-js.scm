;;; scheme-js.scm -- what symbolic-rewriter.scm needs that R7RS-small lacks,
;;; for Scheme-JS in every configuration but main's interpreter: its own SRFI
;;; 2, 26 and 241. The harness inserts it after the program's import
;;; declaration.

(import (srfi 2) (srfi 26) (srfi 241))
