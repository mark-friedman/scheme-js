;; (scheme-js interop) library
;;
;; JavaScript interoperability primitives for Scheme.
;; Provides js-eval, js-ref (property access), js-set! (property mutation), and
;; js-opaque, which takes a Scheme value through JavaScript unchanged.

(define-library (scheme-js interop)
  (import (scheme base)
          (only (scheme primitives) js-eval js-ref js-set! js-invoke js-obj js-obj-merge
                js-typeof js-undefined js-undefined? js-null js-null? js-new
                js-opaque js-opaque?))
  (export
    js-eval
    js-ref
    js-set!
    js-invoke
    js-obj
    js-obj-merge
    js-typeof
    js-undefined
    js-undefined?
    js-null
    js-null?
    js-new
    js-opaque
    js-opaque?))
