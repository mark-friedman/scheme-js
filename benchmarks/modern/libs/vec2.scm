;; 2D immutable vector record and operations.

(define-record-type <vec2>
  (%make-vec2 x y)
  vec2?
  (x vec2-x)
  (y vec2-y))

;; /**
;;  * Constructs a 2D vector from `(x, y)` or a uniform diagonal `(v, v)`.
;;  */
(define make-vec2
  (case-lambda
    ((v) (%make-vec2 v v))
    ((x y) (%make-vec2 x y))))

(define (vec2+ a b)
  (%make-vec2 (+ (vec2-x a) (vec2-x b))
              (+ (vec2-y a) (vec2-y b))))

(define (vec2-sub a b)
  (%make-vec2 (- (vec2-x a) (vec2-x b))
              (- (vec2-y a) (vec2-y b))))

(define (vec2-scale a s)
  (%make-vec2 (* (vec2-x a) s)
              (* (vec2-y a) s)))

(define (vec2-dot a b)
  (+ (* (vec2-x a) (vec2-x b))
     (* (vec2-y a) (vec2-y b))))

(define (vec2-norm2 a)
  (vec2-dot a a))
