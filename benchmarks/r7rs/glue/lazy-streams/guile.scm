;;; guile.scm -- what lazy-streams.scm needs that R7RS-small lacks, for
;;; Guile, whose own delay and force have no delay-force: R7RS's (scheme lazy).
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

(use-modules ((scheme lazy) #:select (delay delay-force force)))
