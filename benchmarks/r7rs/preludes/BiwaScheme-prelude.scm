;;; BiwaScheme's prelude for the canonical R7RS suite -- written for this
;;; project, not upstream's: ecraven/r7rs-benchmarks does not run BiwaScheme.
;;;
;;; BiwaScheme 0.7.5 has none of R7RS's clock procedures, `inexact` or
;;; `flush-output-port`, which `common.scm` calls to time and report a run, so
;;; they are defined here, and nothing else: a name a program needs and
;;; BiwaScheme lacks is a result about BiwaScheme. The clock is JavaScript's
;;; `performance.now`, in microseconds. Every BiwaScheme number is a double, so
;;; `inexact` has nothing to do.
;;;
;;; The program's input is given as data by the harness, after this prelude
;;; (`assembleEmbedded` in benchmarks/lib/r7rs_protocol.js): BiwaScheme's `read`
;;; of a string port gives that string's first datum every time.

(define (this-scheme-implementation-name) "biwascheme")
(define (current-jiffy) (js-eval "Math.round(performance.now() * 1000)"))
(define (jiffies-per-second) 1000000)
(define (current-second) (/ (js-eval "Date.now()") 1000))
(define (inexact x) x)
(define (flush-output-port . port) #f)
