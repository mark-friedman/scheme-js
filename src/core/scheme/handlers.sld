;; (scheme-js handlers) library
;;
;; Re-exports `with-exception-handler`, `raise`, and `raise-continuable` from
;; `(scheme core)` for backwards compatibility; they are now included directly
;; in `(scheme core)` over the runtime's `handlerList` so compiled and
;; interpreted code share one handler stack.

(define-library (scheme-js handlers)
  (import (scheme core))
  (export with-exception-handler raise raise-continuable))
