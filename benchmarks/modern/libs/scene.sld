;; (modern scene) -- vector scene aggregation over (modern shape).

(define-library (modern scene)
  (import (scheme base)
          (srfi 133)
          (modern vec2)
          (modern shape))
  (export build-scene scene-query-score)
  (include "scene.scm"))
