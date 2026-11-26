;; complex_arithmetic_tests.scm -- complex arithmetic in compiled code.
;;
;; Compiled code does `+`, `-` and `*` inline when both operands are exact
;; integers or both flonums, and calls the primitive otherwise. These check
;; that a complex operand reaches the primitive from compiled code, and that
;; an operation on exact operands stays exact there as it does interpreted
;; (R7RS 6.2.2): (* +i 2) is 0+2i, not 0.0+2.0i. Two inexact complex numbers
;; are combined by the runtime directly, and `real-part` and `imag-part` read
;; an inexact one's parts inline: these check that the results are the
;; primitives', inexact where they should be, an integral part included.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * A number doubled n times; it loops, so the tier compiles it when it is
;;  * bound.
;;  * @param {number} z - The number.
;;  * @param {integer} n - How many times to double it.
;;  * @returns {number}
;;  */
(define (double-times z n)
  (let loop ((z z) (n n))
    (if (= n 0) z (loop (* z 2) (- n 1)))))

;; Each is compiled on its second call, so each is called twice here first.
(define (add a b) (+ a b))
(define (sub a b) (- a b))
(define (mul a b) (* a b))
(define (div a b) (/ a b))
(define (neg a) (- a))
(define (sq a) (square a))
(define (re z) (real-part z))
(define (im z) (imag-part z))
(define (call-twice procedure . arguments)
  (apply procedure arguments)
  (apply procedure arguments))
(for-each (lambda (op) (call-twice op 1 2)) (list add sub mul div))
(call-twice neg 1)
(call-twice sq 1)
(call-twice re 1)
(call-twice im 1)

;; /**
;;  * How many steps of z := z^2 + c, from c, before |z| passes 2, up to n: the
;;  * loop of benchmarks/r7rs/src/mbrotZ.scm.
;;  * @param {number} c - The point.
;;  * @param {integer} n - The most steps.
;;  * @returns {integer}
;;  */
(define (escape-steps c n)
  (let loop ((z c) (k 0))
    (if (or (= k n) (> (+ (square (real-part z)) (square (imag-part z))) 4.0))
        k
        (loop (+ (* z z) c) (+ k 1)))))

(test-group "complex arithmetic in compiled code"

  (test "the procedures are compiled when the tier is attached"
    *tier-attached*
    (and (compiled? double-times) (compiled? add) (compiled? sub)
         (compiled? mul) (compiled? div) (compiled? neg) (compiled? sq)
         (compiled? re) (compiled? im) (compiled? escape-steps)))

  (test "doubled three times" 0+8i (double-times (make-rectangular 0 1) 3))
  (test "plus an integer" 1+i (add +i 1))
  (test "minus itself" 0 (sub +i +i))
  (test "divided by an integer" +i (div +2i 2))
  (test "two complex numbers multiplied" 11+2i (mul 1+2i 3-4i))
  (test "two complex numbers divided" +i (div 1+i 1-i))
  (test "fractional parts plus a fraction" 1+i (add 1/2+i 1/2))
  (test "negation" -3-4i (neg 3+4i))
  (test "the square of i" -1 (sq +i))
  (test "the square of a fraction" 1/4 (sq 1/2))
  (test "an inexact operand" (make-rectangular 0.0 2.0) (mul +i 2.0))

  (test "two inexact complex numbers added" 2.0+2.0i (add 1.5+2.5i 0.5-0.5i))
  (test "their sum's integral parts inexact" '(#f #f)
    (let ((z (add 1.5+2.5i 0.5-0.5i))) (list (exact? (real-part z)) (exact? (imag-part z)))))
  (test "two inexact complex numbers subtracted" 1.0-3.0i (sub 1.5-2.5i 0.5+0.5i))
  (test "two inexact complex numbers multiplied" 11.0+2.0i (mul 1.0+2.0i 3.0-4.0i))
  (test "and the product written" "11.0+2.0i" (number->string (mul 1.0+2.0i 3.0-4.0i)))
  (test "an inexact complex number and an exact one" 4.0+6.0i (mul 2.0+3.0i 2))
  (test "the real part of an inexact complex number" 2.0 (re 2.0+3.5i))
  (test "inexact, though integral" #f (exact? (re 2.0+3.5i)))
  (test "its imaginary part" 3.5 (im 2.0+3.5i))
  (test "the parts of an exact complex number" '(1 2) (list (re 1+2i) (im 1+2i)))
  (test "the real part of a real" 1.5 (re 1.5))
  (test "the imaginary part of an exact real" 0 (im 2))
  (test "the steps of a point inside the set" 50 (escape-steps -0.5+0.25i 50))
  (test "and of one outside" 0 (escape-steps 1.5+1.5i 50)))
