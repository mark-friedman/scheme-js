;; complex_loop_tests.scm -- loops over inexact complex numbers, compiled.
;;
;; A loop whose variable is an inexact complex number, used only for its
;; parts and in `+`, `-` and `*` with another such number, runs in compiled
;; code on the number's two parts as raw doubles, entered when the number
;; arrives an inexact complex. These check that its answers are the
;; interpreter's to the bit -- a part's sign of zero, NaN and infinities
;; among them -- that a number of another kind runs the ordinary loop, and
;; that a loop using its number otherwise is right as before.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * How many steps of z := z^2 + z0 a point takes before |z|^2 passes 16, up
;;  * to 64: `count` of benchmarks/r7rs/src/mbrotZ.scm, the point z0 + z*step.
;;  * @param {number} z0 - The corner.
;;  * @param {number} step - The distance between points.
;;  * @param {number} z - The point's place, as a complex number.
;;  * @returns {integer}
;;  */
(define (count z0 step z)
  (let* ((max-count 64)
         (radius 4.0)
         (radius^2 (* radius radius)))
    (let ((z0 (+ z0 (* z step))))
      (let loop ((z z0)
                 (c 0))
        (if (= c max-count)
            c
            (let* ((zr (real-part z))
                   (zi (imag-part z))
                   (zr^2 (* zr zr))
                   (zi^2 (* zi zi)))
              (if (> (+ zr^2 zi^2) radius^2)
                  c
                  (loop (+ (* z z) z0) (+ c 1)))))))))

;; /**
;;  * The real part of z after n steps of z := z*z - c, from z0.
;;  * @param {number} z0 - The start.
;;  * @param {number} c - The number subtracted.
;;  * @param {integer} n - The steps.
;;  * @returns {real}
;;  */
(define (orbit-real z0 c n)
  (let loop ((z z0) (k 0))
    (if (= k n) (real-part z) (loop (- (* z z) c) (+ k 1)))))

;; /**
;;  * The imaginary part of the same.
;;  * @param {number} z0 - The start.
;;  * @param {number} c - The number subtracted.
;;  * @param {integer} n - The steps.
;;  * @returns {real}
;;  */
(define (orbit-imag z0 c n)
  (let loop ((z z0) (k 0))
    (if (= k n) (imag-part z) (loop (- (* z z) c) (+ k 1)))))

;; /**
;;  * The number itself after n steps of z := z*z + c: a loop that returns its
;;  * number, which so stays a Scheme value.
;;  * @param {number} z0 - The start.
;;  * @param {number} c - The number added.
;;  * @param {integer} n - The steps.
;;  * @returns {number}
;;  */
(define (orbit z0 c n)
  (let loop ((z z0) (k 0))
    (if (= k n) z (loop (+ (* z z) c) (+ k 1)))))

;; /**
;;  * The real part of z after n steps of z := z*z + 0.5, a real added, which
;;  * the tower does otherwise than adding a complex number.
;;  * @param {number} z0 - The start.
;;  * @param {integer} n - The steps.
;;  * @returns {real}
;;  */
(define (orbit-plus-real z0 n)
  (let loop ((z z0) (k 0))
    (if (= k n) (real-part z) (loop (+ (* z z) .5) (+ k 1)))))

;; Each is compiled on its second call, so each is called twice here first.
(define (call-twice procedure . arguments)
  (apply procedure arguments)
  (apply procedure arguments))
(call-twice count -1.0-0.5i 0.005 (make-rectangular 1. 1.))
(call-twice orbit-real 0.5+0.5i 0.25+0.25i 3)
(call-twice orbit-imag 0.5+0.5i 0.25+0.25i 3)
(call-twice orbit 0.5+0.5i 0.25+0.25i 3)
(call-twice orbit-plus-real 0.5+0.5i 3)

(test-group "loops over inexact complex numbers"

  (test "the procedures are compiled when the tier is attached"
    *tier-attached*
    (and (compiled? count) (compiled? orbit-real) (compiled? orbit-imag)
         (compiled? orbit) (compiled? orbit-plus-real)))

  (test "mbrotZ's counts: inside the set" 64 (count -1.0-0.5i 0.005 (make-rectangular 100. 100.)))
  (test "at its corner" 5 (count -1.0-0.5i 0.005 (make-rectangular 0. 0.)))
  (test "near its edge" 38 (count -1.0-0.5i 0.005 (make-rectangular 37. 61.)))
  (test "outside it" 5 (count -1.0-0.5i 0.005 (make-rectangular 300. 20.)))
  (test "a hundred points summed" 5307
    (let sum ((x 0) (total 0))
      (if (= x 100)
          total
          (sum (+ x 1) (+ total (count -1.0-0.5i 0.005 (make-rectangular (inexact x) (inexact (- 99 x)))))))))

  (test "the parts after ten steps, to the bit" '(-0.11350636611217536 -0.16233914255895204)
    (list (orbit-real 0.3-0.7i 0.1+0.2i 10) (orbit-imag 0.3-0.7i 0.1+0.2i 10)))
  (test "a part's negative zero kept" '(#t #t)
    (list (eqv? -0.0 (orbit-imag (make-rectangular 0. -0.) (make-rectangular 0. 0.) 1))
          (eqv? 0.0 (orbit-real (make-rectangular 0. -0.) (make-rectangular 0. 0.) 1))))
  (test "NaN never passes the bound" 64 (count (make-rectangular +nan.0 0.) 0.005 (make-rectangular 0. 0.)))
  (test "infinity at once" 0 (count (make-rectangular +inf.0 0.) 0.005 (make-rectangular 0. 0.)))
  (test "an infinity's square" '("+inf.0" "+inf.0")
    (map (lambda (part) (number->string part))
         (list (orbit-real (make-rectangular +inf.0 1.) 0.+0.i 1) (orbit-imag (make-rectangular +inf.0 1.) 0.+0.i 1))))

  (test "an exact complex number runs the ordinary loop, and stays exact" '(-113/324 #t)
    (let ((r (orbit-real 1/2+1/3i 1/4 2))) (list r (exact? r))))
  (test "an exact point counted" 2 (count -1-1/2i 1/200 (make-rectangular 400 300)))
  (test "so does a real" -0.21484375 (orbit-real 0.5 0.25 4))
  (test "and an integral inexact one, boxed" -1. (orbit-real 1. 2. 3))

  (test "a loop returning its number" -0.078125-0.0625i (orbit 0.5+0.5i 0.25+0.25i 3))
  (test "a loop adding a real" 0.7619781494140625 (orbit-plus-real 0.25+0.5i 3)))
