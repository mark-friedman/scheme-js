;;; MODULAR-ADT -- R7RS records, case-lambda, and vector folds over three small
;;; abstract data types: 2D vectors, the shapes built of them, and a scene of
;;; shapes queried point by point.
;;;
;;; One of the suite's modern programs, written for Scheme-JS
;;; (benchmarks/modern/modular_adt.scm) in the idioms R7RS added, and put in the
;;; suite's form here: it reads its size and expected result as the others do,
;;; and run-r7rs-benchmark times and checks it. There each type is a library of
;;; its own (benchmarks/modern/libs/); here their definitions are the program's,
;;; in the same order, since no two Schemes are told where to find a program's
;;; own libraries the same way. vector-unfold and vector-fold are SRFI 133's,
;;; which each Scheme's glue gives.

(import (scheme base) (scheme case-lambda) (scheme read) (scheme write) (scheme time))

;; ---------------------------------------------------------------------------
;; From benchmarks/modern/libs/vec2.scm
;; ---------------------------------------------------------------------------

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

;; ---------------------------------------------------------------------------
;; From benchmarks/modern/libs/shape.scm
;; ---------------------------------------------------------------------------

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

;; ---------------------------------------------------------------------------
;; From benchmarks/modern/libs/scene.scm
;; ---------------------------------------------------------------------------

;; Scene construction and batch point-in-shape scoring.

(define (build-scene n)
  (vector-unfold
   (lambda (i)
     (let ((c (make-vec2 (modulo (* i 3) 17) (modulo (* i 5) 17))))
       (if (even? i)
           (make-circle c (+ 2 (modulo i 5)))
           (make-rect c (vec2+ c (make-vec2 4 3))))))
   n))

(define (scene-query-score scene queries)
  (let loop ((q 0) (acc 0))
    (if (= q queries)
        acc
        (let* ((pt (make-vec2 (modulo (* q 7) 21) (modulo (* q 11) 21)))
               (hits (vector-fold
                      (lambda (s sh)
                        (if (shape-contains? sh pt)
                            (+ s 1 (shape-area sh))
                            s))
                      0
                      scene)))
          (loop (+ q 1) (modulo (+ acc hits) 1000000007))))))

;; ---------------------------------------------------------------------------
;; The benchmark
;; ---------------------------------------------------------------------------

(define (scene-score n)
  (let ((scene (build-scene 24)))
    (scene-query-score scene n)))

(define (run-benchmark)
  (let* ((count (read))
         (input1 (read))
         (output (read))
         (s2 (number->string count))
         (s1 (number->string input1))
         (name "modular-adt"))
    (run-r7rs-benchmark
     (string-append name ":" s1 ":" s2)
     count
     (lambda () (scene-score (hide count input1)))
     (lambda (result) (equal? result output)))))
