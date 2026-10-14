;;; Kawa's prelude for the canonical R7RS suite -- written for this project, not
;;; upstream's: the wrappers vendored from ecraven/r7rs-benchmarks in `../src/`
;;; are those of the Schemes first compared, and a Kawa prelude, if upstream has
;;; one, is not among them.
;;;
;;; Kawa takes a program as upstream's runner gives one -- its imports kept, its
;;; input read from standard input -- and has every procedure `common.scm`
;;; calls, so this only names it.

(define (this-scheme-implementation-name)
  (string-append "kawa-" (scheme-implementation-version)))
