;; vector_write_loop_tests.scm -- loops that read and write a vector,
;; compiled.
;;
;; A loop whose arithmetic is on elements of a vector it also writes runs in
;; compiled code first as a copy on raw doubles: each element it computes with
;; read as a double before the first write of an iteration, leaving to the
;; ordinary loop at that read if the element is not an inexact real, and a
;; read the loop makes after a write moved above it only where its index is
;; never the written one's, tested as the copy is entered. These check that
;; its answers are the interpreter's to the bit -- among them `four1` of
;; benchmarks/r7rs/src/fft.scm -- and that a loop whose reads and writes
;; meet, in one vector or two that are one, whose elements are exact or not
;; numbers, or that runs off the end of its vector does what it did.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * The innermost loop of `four1` in benchmarks/r7rs/src/fft.scm: from m, by
;;  * steps of 2 mmax, combines each pair of elements at i and i + mmax with
;;  * the factor wr + wi i, reading four elements and writing them back.
;;  * @param {vector} data - The elements, pairs of reals.
;;  * @param {integer} mmax - The distance between the two of a pair.
;;  * @param {real} wr - The factor's real part.
;;  * @param {real} wi - Its imaginary part.
;;  * @param {integer} m - The first index.
;;  * @returns {vector} data.
;;  */
(define (butterflies! data mmax wr wi m)
  (let ((n (vector-length data)))
    (let loop5 ((i m))
      (if (< i n)
          (let* ((j (+ i mmax))
                 (tempr (- (* wr (vector-ref data j)) (* wi (vector-ref data (+ j 1)))))
                 (tempi (+ (* wr (vector-ref data (+ j 1))) (* wi (vector-ref data j)))))
            (vector-set! data j (- (vector-ref data i) tempr))
            (vector-set! data (+ j 1) (- (vector-ref data (+ i 1)) tempi))
            (vector-set! data i (+ (vector-ref data i) tempr))
            (vector-set! data (+ i 1) (+ (vector-ref data (+ i 1)) tempi))
            (loop5 (+ j mmax)))
          data))))

;; How many times `finish!` was called.
(define finished 0)
;; /**
;;  * data, counting the call: something a loop's copy does not do itself.
;;  * @param {vector} data - The vector.
;;  * @returns {vector} data.
;;  */
(define (finish! data) (set! finished (+ finished 1)) data)

;; /**
;;  * `butterflies!`, ending with a call of `finish!`, which its copy leaves
;;  * to the ordinary loop, as fft's leaves the next turn of the loop around.
;;  * @param {vector} data - The elements.
;;  * @param {integer} mmax - The distance between the two of a pair.
;;  * @param {real} wr - The factor's real part.
;;  * @param {real} wi - Its imaginary part.
;;  * @param {integer} m - The first index.
;;  * @returns {vector} data.
;;  */
(define (butterflies-then-finish! data mmax wr wi m)
  (let ((n (vector-length data)))
    (let loop5 ((i m))
      (if (< i n)
          (let* ((j (+ i mmax))
                 (tempr (- (* wr (vector-ref data j)) (* wi (vector-ref data (+ j 1)))))
                 (tempi (+ (* wr (vector-ref data (+ j 1))) (* wi (vector-ref data j)))))
            (vector-set! data j (- (vector-ref data i) tempr))
            (vector-set! data (+ j 1) (- (vector-ref data (+ i 1)) tempi))
            (vector-set! data i (+ (vector-ref data i) tempr))
            (vector-set! data (+ i 1) (+ (vector-ref data (+ i 1)) tempi))
            (loop5 (+ j mmax)))
          (finish! data)))))

;; /**
;;  * Writes each pair of elements of one vector into another, which may be
;;  * the same vector, swapped and times k: the second of a pair written
;;  * before the first is read, which, in the same vector, reads what was
;;  * just written.
;;  * @param {vector} from - The elements read, an even number of them.
;;  * @param {vector} to - The vector written.
;;  * @param {real} k - The factor.
;;  * @returns {vector} to.
;;  */
(define (swap-scaled-into! from to k)
  (let ((n (vector-length from)))
    (let loop ((i 0))
      (if (< i n)
          (begin
            (vector-set! to (+ i 1) (* k (vector-ref from i)))
            (vector-set! to i (* k (vector-ref from (+ i 1))))
            (loop (+ i 2)))
          to))))

;; /**
;;  * Writes 0., .5, 1., ... into a vector until an element written, read
;;  * back, passes x: a loop that reads an element after writing it, whose
;;  * copy runs on its sum alone, the element read as it is.
;;  * @param {vector} v - The vector.
;;  * @param {real} x - The bound.
;;  * @returns {integer} The index of the element that passed it, or the
;;  *   vector's length.
;;  */
(define (fill-until! v x)
  (let ((n (vector-length v)))
    (let loop ((i 0) (s 0.))
      (if (< i n)
          (begin
            (vector-set! v i s)
            (if (> (vector-ref v i) x) i (loop (+ i 1) (+ s .5))))
          i))))

;; /**
;;  * `four1` of benchmarks/r7rs/src/fft.scm, the discrete Fourier transform
;;  * of data in place.
;;  * @param {vector} data - Pairs of reals, a power of two of them.
;;  * @returns {vector} data.
;;  */
(define (four1 data)
  (let ((n (vector-length data))
        (pi*2 6.28318530717959))
    (let loop1 ((i 0) (j 0))
      (when (< i n)
        (when (< i j)
          (let ((temp (vector-ref data i)))
            (vector-set! data i (vector-ref data j))
            (vector-set! data j temp))
          (let ((temp (vector-ref data (+ i 1))))
            (vector-set! data (+ i 1) (vector-ref data (+ j 1)))
            (vector-set! data (+ j 1) temp)))
        (let loop2 ((m (quotient n 2)) (j j))
          (if (and (>= m 2) (>= j m))
            (loop2 (quotient m 2) (- j m))
            (loop1 (+ i 2) (+ j m))))))
    (let loop3 ((mmax 2))
      (when (< mmax n)
        (let* ((theta (/ pi*2 (inexact mmax)))
               (wpr (let ((x (sin (* 0.5 theta)))) (* -2.0 (* x x))))
               (wpi (sin theta)))
          (let loop4 ((wr 1.0) (wi 0.0) (m 0))
            (when (< m mmax)
              (let loop5 ((i m))
                (if (< i n)
                  (let* ((j (+ i mmax))
                         (tempr (- (* wr (vector-ref data j)) (* wi (vector-ref data (+ j 1)))))
                         (tempi (+ (* wr (vector-ref data (+ j 1))) (* wi (vector-ref data j)))))
                    (vector-set! data j (- (vector-ref data i) tempr))
                    (vector-set! data (+ j 1) (- (vector-ref data (+ i 1)) tempi))
                    (vector-set! data i (+ (vector-ref data i) tempr))
                    (vector-set! data (+ i 1) (+ (vector-ref data (+ i 1)) tempi))
                    (loop5 (+ j mmax)))
                  (loop4 (+ (- (* wr wpr) (* wi wpi)) wr)
                         (+ (+ (* wi wpr) (* wr wpi)) wi)
                         (+ m 2)))))))
        (loop3 (* mmax 2))))
    data))

;; /**
;;  * A vector of n inexact reals, (k - 3)/4 at k.
;;  * @param {integer} n - Its length.
;;  * @returns {vector}
;;  */
(define (ramp n) (let ((v (make-vector n 0.))) (do ((k 0 (+ k 1))) ((= k n) v) (vector-set! v k (* .25 (- k 3))))))

;; Each is compiled on its second call, so each is called twice here first.
(define (call-twice procedure . arguments)
  (apply procedure arguments)
  (apply procedure arguments))
(call-twice butterflies! (ramp 8) 2 .5 .5 0)
(call-twice butterflies-then-finish! (ramp 8) 2 .5 .5 0)
(call-twice swap-scaled-into! (ramp 4) (make-vector 4 0) 2.)
(call-twice fill-until! (make-vector 4 0) 1.2)
(call-twice four1 (ramp 8))
(set! finished 0)

(test-group "loops that read and write a vector"

  (test "the procedures are compiled when the tier is attached"
    *tier-attached*
    (and (compiled? butterflies!) (compiled? butterflies-then-finish!) (compiled? swap-scaled-into!)
         (compiled? fill-until!) (compiled? four1)))

  (test "fft's transform of sixteen reals, to the bit"
    '(8.0 10.0 2.8284271247461925 -6.828427124746186 1.7763568394002505e-15 -3.9999999999999982
      -1.1715728752538062 -2.8284271247461885 -2.0 -2.0 -2.82842712474619 -1.1715728752538115
      -4.000000000000002 -1.5543122344752192e-15 -6.828427124746197 2.828427124746186)
    (vector->list (four1 (ramp 16))))
  (test "and of zeros, every one a box" '(0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
    (vector->list (four1 (make-vector 8 0.))))
  (test "the innermost loop alone"
    '(-0.875 -0.4375 -0.625 -0.5625 0.875 0.8125 -0.375 0.1875 2.625 2.0625 -0.125 0.9375)
    (vector->list (butterflies! (ramp 12) 2 .5 -.25 0)))
  (test "where a write meets a later read, the ordinary loop, to the end of the vector"
    '(raised (-1.0625 -0.4375 -0.375 -0.375 -0.1875 -0.8125 -0.5 -1.75 -1.3125 -3.1875 -4.1875 2.0))
    (let ((v (ramp 12))) (list (guard (e (#t 'raised)) (butterflies! v 1 .5 -.25 0)) (vector->list v))))
  (test "exact elements stay exact" '(5/2 4 -1/2 0 17/2 10 3/2 2)
    (vector->list (butterflies! (vector 1 2 3 4 5 6 7 8) 2 1/2 0 0)))
  (test "an exact factor times inexact elements" '(-1.0 -0.5 -0.5 -0.5 1.0 1.5 -0.5 -0.5)
    (vector->list (butterflies! (ramp 8) 2 1 0 0)))
  (test "negative zeros" '("0.0" "-0.0" "-0.0" "0.0")
    (map number->string (vector->list (butterflies! (vector -0. -0. -0. -0.) 2 .5 0. 0))))
  (test "NaN and infinities" '("+nan.0" "+inf.0" "+nan.0" "-inf.0")
    (map number->string (vector->list (butterflies! (vector +nan.0 1.5 +inf.0 -2.5) 2 .5 .5 0))))
  (test "an exact element among inexact ones" '(0.875 3.25 0.125 -0.25 1.375 4.375 0.125 -1.875)
    (vector->list (butterflies! (vector .5 1.5 2 2.5 .75 1.25 3.5 4.5) 2 .5 .25 0)))
  (test "a loop ending in a call it leaves to the ordinary loop"
    '(1 (-0.875 -0.625 -0.625 -0.375 0.125 1.375 0.375 -0.375))
    (let ((v (butterflies-then-finish! (ramp 8) 2 .5 .5 0))) (list finished (vector->list v))))
  (test "one vector read, another written" '(3.0 1.0 8.0 -5.0)
    (vector->list (swap-scaled-into! (vector .5 1.5 -2.5 4.) (make-vector 4 0) 2.)))
  (test "the same vector read and written, a read after a write of its element" '(0.125 0.25 -0.625 -1.25)
    (let ((v (vector .5 1.5 -2.5 4.))) (vector->list (swap-scaled-into! v v .5))))
  (test "a loop reading the element it has just written" '(3 (0.0 0.5 1.0 1.5 none none))
    (let ((v (make-vector 6 'none))) (list (fill-until! v 1.2) (vector->list v))))
  (test "and to the end" '(4 (0.0 0.5 1.0 1.5))
    (let ((v (make-vector 4 'none))) (list (fill-until! v 9.) (vector->list v))))
  (test "an element not a number: the error raised where it was, the writes before it made"
    '(raised (0.5 1.5 x 2.5 0.25 0.75 1.25 1.75))
    (let ((v (vector .5 1.5 'x 2.5 .25 .75 1.25 1.75)))
      (list (guard (e (#t 'raised)) (butterflies! v 2 .5 .5 0)) (vector->list v))))
  (test "an index past the end: the same"
    '(raised (-0.875 -0.625 -0.625 -0.375 0.25 0.5 0.75))
    (let ((v (ramp 7)))
      (list (guard (e (#t 'raised)) (butterflies! v 2 .5 .5 0)) (vector->list v)))))
