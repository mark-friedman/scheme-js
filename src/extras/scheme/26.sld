;; (srfi 26) library
;;
;; Notation for specializing parameters without currying (`cut` and `cute`),
;; implemented purely in Scheme syntax-rules (`cut.scm`).
;;
;; The file is `26.sld` because every library resolver finds a library's file
;; by the last part of its name.

(define-library (srfi 26)
  (import (scheme base))
  (export cut cute)
  (include "cut.scm"))
