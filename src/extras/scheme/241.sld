;; (srfi 241) library
;;
;; Match: simple hygienic pattern-matching syntax with guards, ellipsis
;; repetitions, vector patterns, and implicit/explicit catamorphisms.
;; Implements SRFI 241 using `(er-macro-transformer ...)` in `match.scm`.
;;
;; Note that this Scheme reader enforces R7RS parentheses `(...)` rather than
;; square brackets `[...]`, so catamorphism patterns are written `,(x ...)`
;; and `,(proc -> x ...)`.
;;
;; The file is `241.sld` because every library resolver finds a library's file
;; by the last part of its name.

(define-library (srfi 241)
  (import (scheme base)
          (only (scheme primitives) syntax-object? syntax->datum)
          (scheme-js procedural-macros))
  (export match unquote unquote-splicing ... _ guard ->)
  (include "match.scm"))
