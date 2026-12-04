;; (scheme-js winds) library
;;
;; Re-exports `dynamic-wind` from `(scheme core)` for backwards compatibility;
;; `dynamic-wind` is now included directly in `(scheme core)` over the
;; runtime's `windList` so compiled and interpreted code share one wind stack.

(define-library (scheme-js winds)
  (import (scheme core))
  (export dynamic-wind))
