;; (srfi 2) library
;;
;; Guarded sequential binding (`and-let*`), implemented purely in Scheme
;; syntax-rules (`and_let.scm`).
;;
;; The file is `2.sld` because every library resolver finds a library's file
;; by the last part of its name.

(define-library (srfi 2)
  (import (scheme base))
  (export and-let*)
  (include "and_let.scm"))
