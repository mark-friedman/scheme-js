;; (scheme-js promise) library
;;
;; JavaScript Promise interoperability for Scheme: the promise primitives,
;; procedures composing promises, and `async-lambda`, procedures whose bodies
;; wait for promises with `await`. (scheme lazy) and (scheme case-lambda) are
;; imported only for the transformer to know their forms by.

(define-library (scheme-js promise)
  (import (scheme base)
          (only (scheme lazy) delay delay-force)
          (only (scheme case-lambda) case-lambda)
          (only (scheme primitives) js-promise? make-js-promise js-promise-resolve
                js-promise-reject js-promise-then js-promise-catch js-promise-finally
                js-promise-all js-promise-race js-promise-all-settled
                %async-then %async-catch syntax-object? syntax->datum)
          (scheme-js procedural-macros))
  (export 
    ;; Predicates
    js-promise?
    ;; Constructors
    make-js-promise
    js-promise-resolve
    js-promise-reject
    ;; Combinators
    js-promise-then
    js-promise-catch
    js-promise-finally
    js-promise-all
    js-promise-race
    js-promise-all-settled
    ;; Scheme utilities
    js-promise-map
    js-promise-chain
    ;; Procedures that wait for promises
    async-lambda
    await)
  (include "promise.scm"))
