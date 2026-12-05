;; (scheme-js interop) library
;;
;; JavaScript interoperability primitives for Scheme.
;; Provides js-eval, js-ref (property access), js-set! (property mutation), and
;; js-opaque, which takes a Scheme value through JavaScript unchanged. Dot
;; notation is written as calls of js-ref, js-set!, js-invoke and, for a super
;; call in a `define-class` method, class-super-call, which are found where it
;; is written, so this library exports them all.

(define-library (scheme-js interop)
  (import (scheme base)
          (only (scheme primitives) js-eval js-ref js-set! js-invoke js-obj js-obj-merge
                js-typeof js-undefined js-undefined? js-null js-null? js-new
                js-opaque js-opaque? class-super-call))
  (export
    js-eval
    js-ref
    js-set!
    js-invoke
    class-super-call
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
