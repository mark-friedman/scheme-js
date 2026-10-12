;;; LIPS's prelude for the canonical R7RS suite -- written for this project,
;;; not upstream's: ecraven/r7rs-benchmarks does not run LIPS.
;;;
;;; LIPS has every procedure `common.scm` calls, so this only names it. Its
;;; `import` does not know R7RS's libraries, whose names it has at its top level
;;; anyway, so a program is given without its `(import ...)`.
;;;
;;; The program's input is given as data by the harness, after this prelude
;;; (`assembleEmbedded` in benchmarks/lib/r7rs_protocol.js): LIPS's `read` of
;;; standard input gives the first datum and then ends the program.

(define (this-scheme-implementation-name) "lips")
