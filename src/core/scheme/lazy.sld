;; (scheme lazy) library
;;
;; R7RS lazy evaluation procedures and derived syntax.

(define-library (scheme lazy)
  (import (scheme base))
  (export delay force make-promise promise? delay-force)
  (include "lazy.scm")
  (begin
    ;; /**
    ;;  * Creates a promise that evaluates `expr` on first `force`.
    ;;  * @syntax (delay expr)
    ;;  */
    (define-syntax delay
      (syntax-rules ()
        ((delay expr)
         (%make-promise (cons 'value (lambda () expr))))))

    ;; /**
    ;;  * Creates an iterative lazy promise whose `expr` yields a promise.
    ;;  * @syntax (delay-force expr)
    ;;  */
    (define-syntax delay-force
      (syntax-rules ()
        ((delay-force expr)
         (%make-promise (cons 'lazy (lambda () expr))))))))
