;; raw_entry_tests.scm -- procedures with entries on raw doubles, in either tier.
;;
;; A procedure that only computes -- it reads vectors and pairs, does
;; arithmetic, builds vectors and lists, and calls itself and other such
;; procedures -- and that works on inexact reals has an entry on raw doubles
;; ("Procedures on raw doubles" in src/compiler/raw.scm). There its inexact
;; values are JavaScript numbers, never boxes, and a value it reads that is not
;; one where it wanted one -- an exact integer, a complex number, a symbol --
;; sends the call back to the procedure's compiled form, from the start, which
;; nothing the entry did can be seen to have begun. These check that the
;; answers, and their exactness, are the interpreter's wherever the two ways
;; could part: arguments exact, inexact, mixed, complex or of the wrong type;
;; -0.0 and NaN; a callee that answers #f or an exact integer; a recursion
;; deeper than the stack has room for; a callee redefined after its callers
;; were compiled.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * A point of three coordinates.
;;  * @param {number} x - The first.
;;  * @param {number} y - The second.
;;  * @param {number} z - The third.
;;  * @returns {vector}
;;  */
(define (point x y z) (vector x y z))
(define (px p) (vector-ref p 0))
(define (py p) (vector-ref p 1))
(define (pz p) (vector-ref p 2))

;; /**
;;  * The lesser root of a x^2 + b x + c, or #f where there is none, as
;;  * `minroot` in benchmarks/r7rs/src/ray.scm.
;;  * @param {number} a - The square's coefficient.
;;  * @param {number} b - The linear one.
;;  * @param {number} c - The constant.
;;  * @returns {number|boolean}
;;  */
(define (root a b c)
  (if (zero? a)
      (/ (- c) b)
      (let ((disc (- (* b b) (* 4. a c))))
        (if (negative? disc)
            #f
            (let ((d (sqrt disc)) (two-a (* 2. a)))
              (min (/ (- d b) two-a) (/ (- (- b) d) two-a)))))))

;; /**
;;  * Where a ray from pt along dir first meets the sphere of radius r about
;;  * c, or #f, as `sphere-intersect` in benchmarks/r7rs/src/ray.scm.
;;  * @param {vector} c - The sphere's centre.
;;  * @param {number} r - Its radius.
;;  * @param {vector} pt - Where the ray starts.
;;  * @param {vector} dir - Its direction.
;;  * @returns {vector|boolean}
;;  */
(define (hit c r pt dir)
  (let* ((dx (px dir)) (dy (py dir)) (dz (pz dir))
         (n (root (+ (* dx dx) (* dy dy) (* dz dz))
                  (* 2. (+ (* (- (px pt) (px c)) dx) (* (- (py pt) (py c)) dy) (* (- (pz pt) (pz c)) dz)))
                  (+ (* (- (px pt) (px c)) (- (px pt) (px c)))
                     (* (- (py pt) (py c)) (- (py pt) (py c)))
                     (* (- (pz pt) (pz c)) (- (pz pt) (pz c)))
                     (- (* r r))))))
    (if n
        (point (+ (px pt) (* n dx)) (+ (py pt) (* n dy)) (+ (pz pt) (* n dz)))
        #f)))

;; /**
;;  * A point's distance from the origin.
;;  * @param {vector} v - The point.
;;  * @returns {number}
;;  */
(define (norm v) (sqrt (+ (* (px v) (px v)) (* (py v) (py v)) (* (pz v) (pz v)))))

;; /**
;;  * The sum of the products of two vectors' elements from index i on, by a
;;  * recursion as deep as the vectors are long.
;;  * @param {vector} a - One vector.
;;  * @param {vector} b - The other, as long.
;;  * @param {integer} i - Where to start.
;;  * @returns {number}
;;  */
(define (dot-from a b i)
  (if (= i (vector-length a))
      0.
      (+ (* (vector-ref a i) (vector-ref b i)) (dot-from a b (+ i 1)))))

;; /**
;;  * One of a vector's first two elements, as it is, by a test on x.
;;  * @param {vector} v - The vector.
;;  * @param {number} x - The test's value.
;;  * @returns {*}
;;  */
(define (choose v x) (if (> x .5) (vector-ref v 0) (vector-ref v 1)))

;; /**
;;  * 1.5 more than what `choose` answers.
;;  * @param {vector} v - The vector.
;;  * @param {number} x - The test's value.
;;  * @returns {number}
;;  */
(define (more v x) (+ 1.5 (choose v x)))

;; /**
;;  * x tripled, to be redefined once its callers are compiled.
;;  * @param {number} x - The value.
;;  * @returns {number}
;;  */
(define (scale x) (* x 3.))

;; /**
;;  * The sum of a and b, each scaled by `scale`.
;;  * @param {number} a - One.
;;  * @param {number} b - The other.
;;  * @returns {number}
;;  */
(define (scaled-sum a b) (+ (scale a) (scale b) 0.))

;; /**
;;  * x doubled and x plus one, as a list.
;;  * @param {number} x - The value.
;;  * @returns {list}
;;  */
(define (twice-and-next x) (list (* x 2.) (+ x 1.)))

(define (warm thunk) (thunk) (thunk))
(warm (lambda () (root 1. 2. -3.)))
(warm (lambda () (hit (point 0. 0. -10.) 2. (point 0. 0. 0.) (point 0. 0. -1.))))
(warm (lambda () (norm (point 3. 4. 0.))))
(warm (lambda () (dot-from (vector 1.5 2.5) (vector 2. 2.) 0)))
(warm (lambda () (more (vector 1. 2.) .7)))
(warm (lambda () (scaled-sum 1. 2.)))
(warm (lambda () (twice-and-next 2.5)))

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * What a thunk answers, or `raised` if it raises.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {*}
;;  */
(define (or-raised thunk) (guard (e (#t 'raised)) (thunk)))

(test-group "procedures with entries on raw doubles"
  (test "the tier compiled them, and only in the run with it attached" *tier-attached*
        (and (compiled? root) (compiled? hit) (compiled? norm) (compiled? dot-from) (compiled? more)))
  (test "a root" -3. (root 1. 2. -3.))
  (test "none" #f (root 1. 0. 1.))
  (test "the linear case, -0.0 kept" "-0.0" (number->string (root 0. 1. 0.)))
  (test "NaN" #t (nan? (root 1. +nan.0 1.)))
  (test "exact coefficients" -3. (root 1 2 -3))
  (test "a hit, its integral coordinates inexact" '(#(0. 0. -8.) #f)
        (let ((p (hit (point 0. 0. -10.) 2. (point 0. 0. 0.) (point 0. 0. -1.))))
          (list p (exact? (vector-ref p 2)))))
  (test "a miss" #f (hit (point 0. 0. -10.) 2. (point 0. 0. 0.) (point 0. 1. 0.)))
  (test "a hit from exact coordinates" '#(0. 0. -8.)
        (hit (point 0 0 -10) 2 (point 0 0 0) (point 0 0 -1)))
  (test "a norm" 5. (norm (point 3. 4. 0.)))
  (test "an exact norm stays exact" '(5 #t) (let ((n (norm (point 3 4 0)))) (list n (exact? n))))
  (test "mixed" 5. (norm (point 3 4. 0)))
  (test "a complex coordinate" (sqrt (+ (* 3+4i 3+4i) (* 0. 0.) (* 0. 0.))) (norm (point 3+4i 0. 0.)))
  (test "a symbol raises as the primitive does" 'raised (or-raised (lambda () (norm (point 'a 0. 0.)))))
  (test "the negative root of a square is complex" +2.i (sqrt (- (* 2. 2.))))
  (test "a sum of products" 8. (dot-from (vector 1.5 2.5) (vector 2. 2.) 0))
  (test "of exact elements" 11. (dot-from (vector 1 2) (vector 3 4) 0))
  (test "a recursion deeper than the stack has room for" 225000.
        (let ((v (make-vector 100000 1.5))) (dot-from v v 0)))
  (test "a callee answering an inexact real" 2.5 (more (vector 1. 2.) .7))
  (test "or an exact integer" 4.5 (more (vector 3 4) .7))
  (test "or another" 5.5 (more (vector 3 4) .2))
  (test "a list of inexact reals" '(5. 3.5) (twice-and-next 2.5))
  (test "called with exact arguments a thousand times, the answers stay exact" '(5 #t)
        (let loop ((i 0) (n #f))
          (if (= i 2000) (list n (exact? n)) (loop (+ i 1) (norm (point 3 4 0))))))
  (test "still inexact after" 5. (norm (point 3. 4. 0.)))
  (test "a callee's answer" 9. (scaled-sum 1. 2.)))

;; Its callers now reach another procedure.
(set! scale (lambda (x) (* x 10.)))

(test-group "a callee redefined"
  (test "its callers reach the new definition" 30. (scaled-sum 1. 2.)))
