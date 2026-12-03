;; Geometric shape records and queries.

(define-record-type <circle>
  (%make-circle center radius)
  circle?
  (center circle-center)
  (radius circle-radius))

(define-record-type <rect>
  (%make-rect min max)
  rect?
  (min rect-min)
  (max rect-max))

;; /**
;;  * Constructs a circle, defaulting its center to the origin if omitted.
;;  */
(define make-circle
  (case-lambda
    ((r) (%make-circle (make-vec2 0.0) r))
    ((center r) (%make-circle center r))))

;; /**
;;  * Constructs an axis-aligned rectangle from square width, `(min-pt max-pt)`,
;;  * or four scalar coordinates `(x1 y1 x2 y2)`.
;;  */
(define make-rect
  (case-lambda
    ((w)
     (%make-rect (make-vec2 0.0 0.0) (make-vec2 w w)))
    ((min-pt max-pt)
     (%make-rect min-pt max-pt))
    ((x1 y1 x2 y2)
     (%make-rect (make-vec2 x1 y1) (make-vec2 x2 y2)))))

(define (shape-area s)
  (cond ((circle? s)
         (let ((r (circle-radius s)))
           (* 3 r r)))
        ((rect? s)
         (let ((d (vec2-sub (rect-max s) (rect-min s))))
           (* (vec2-x d) (vec2-y d))))
        (else 0)))

(define (shape-contains? s pt)
  (cond ((circle? s)
         (let ((d (vec2-sub pt (circle-center s)))
               (r (circle-radius s)))
           (<= (vec2-norm2 d) (* r r))))
        ((rect? s)
         (let ((mn (rect-min s))
               (mx (rect-max s))
               (x (vec2-x pt))
               (y (vec2-y pt)))
           (and (>= x (vec2-x mn)) (<= x (vec2-x mx))
                (>= y (vec2-y mn)) (<= y (vec2-y mx)))))
        (else #f)))
