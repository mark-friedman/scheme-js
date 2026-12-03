;; (modern vec2) -- 2D vector library for the modular-adt benchmark.

(define-library (modern vec2)
  (import (scheme base)
          (scheme case-lambda))
  (export make-vec2 vec2? vec2-x vec2-y
          vec2+ vec2-sub vec2-scale vec2-dot vec2-norm2)
  (include "vec2.scm"))
