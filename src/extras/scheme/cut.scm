;; SRFI 26: Notation for Specializing Parameters without Currying

;; ===========================================================================
;; Helper transformers
;; ===========================================================================

;; /**
;;  * Rewrites `cut` slot-or-expr operands from left to right into parameter names
;;  * and call positions, re-evaluating non-slot expressions on each call.
;;  */
(define-syntax %srfi-26-cut
  (syntax-rules (<> <...>)
    ((%srfi-26-cut () ())
     (syntax-error "cut: empty cut expression"))
    ((%srfi-26-cut (slot-name ...) (proc arg ...))
     (lambda (slot-name ...) (proc arg ...)))
    ((%srfi-26-cut () () <...>)
     (syntax-error "cut: <...> requires a procedure expression"))
    ((%srfi-26-cut (slot-name ...) (proc arg ...) <...>)
     (lambda (slot-name ... . rest) (apply proc arg ... rest)))
    ((%srfi-26-cut (slot-name ...) (arg ...) <...> more . rest)
     (syntax-error "cut: <...> may only appear as the last argument"))
    ((%srfi-26-cut (slot-name ...) (arg ...) <> . rest)
     (%srfi-26-cut (slot-name ... x) (arg ... x) . rest))
    ((%srfi-26-cut (slot-name ...) (arg ...) expr . rest)
     (%srfi-26-cut (slot-name ...) (arg ... expr) . rest))))

;; /**
;;  * Rewrites `cute` slot-or-expr operands from left to right, binding every
;;  * non-slot expression eagerly once when the specialized procedure is created.
;;  */
(define-syntax %srfi-26-cute
  (syntax-rules (<> <...>)
    ((%srfi-26-cute () () ())
     (syntax-error "cute: empty cute expression"))
    ((%srfi-26-cute (binding ...) (slot-name ...) (proc arg ...))
     (let (binding ...)
       (lambda (slot-name ...) (proc arg ...))))
    ((%srfi-26-cute () () () <...>)
     (syntax-error "cute: <...> requires a procedure expression"))
    ((%srfi-26-cute (binding ...) (slot-name ...) (proc arg ...) <...>)
     (let (binding ...)
       (lambda (slot-name ... . rest) (apply proc arg ... rest))))
    ((%srfi-26-cute (binding ...) (slot-name ...) (arg ...) <...> more . rest)
     (syntax-error "cute: <...> may only appear as the last argument"))
    ((%srfi-26-cute (binding ...) (slot-name ...) (arg ...) <> . rest)
     (%srfi-26-cute (binding ...) (slot-name ... x) (arg ... x) . rest))
    ((%srfi-26-cute (binding ...) (slot-name ...) (arg ...) expr . rest)
     (%srfi-26-cute (binding ... (tmp expr)) (slot-name ...) (arg ... tmp) . rest))))

;; ===========================================================================
;; Public syntax
;; ===========================================================================

;; /**
;;  * Creates a procedure specialized with fixed arguments and `<>` / `<...>` slots.
;;  * Non-slot expressions are evaluated each time the resulting procedure runs.
;;  *
;;  * @syntax (cut slot-or-expr ...)
;;  * @returns {procedure}
;;  */
(define-syntax cut
  (syntax-rules ()
    ((cut . slots-or-exprs)
     (%srfi-26-cut () () . slots-or-exprs))))

;; /**
;;  * Like `cut`, except non-slot expressions are evaluated eagerly once when the
;;  * specialized procedure is constructed rather than on each call.
;;  *
;;  * @syntax (cute slot-or-expr ...)
;;  * @returns {procedure}
;;  */
(define-syntax cute
  (syntax-rules ()
    ((cute . slots-or-exprs)
     (%srfi-26-cute () () () . slots-or-exprs))))
