;; (modern shape) -- geometric shapes library over (modern vec2).

(define-library (modern shape)
  (import (scheme base)
          (scheme case-lambda)
          (modern vec2))
  (export make-circle circle? circle-center circle-radius
          make-rect rect? rect-min rect-max
          shape-area shape-contains?)
  (include "shape.scm"))
