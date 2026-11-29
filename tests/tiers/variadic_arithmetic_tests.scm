;; variadic_arithmetic_tests.scm -- `+`, `-` and `*` of more than two
;; operands, in either tier.
;;
;; Compiled code folds such a call from the left through the two-operand
;; expansion while every operand is a JavaScript number or an inexact
;; integer's box, and otherwise calls
;; the primitive with all of them (`emit-folded-arithmetic!` in
;; src/compiler/emit.scm). These check that the answers are the
;; interpreter's: exactness, which an inexact integer's box and an exact sum
;; past the safe range decide partway; rationals and complex numbers, which
;; the primitive takes; and an operand of the wrong type, which the error
;; names by its place among all the operands, not among two.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * The message and irritants of the error a thunk raises, or its value.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {*}
;;  */
(define (outcome thunk)
  (guard (e ((error-object? e) (list (error-object-message e) (error-object-irritants e))))
    (thunk)))

;; /**
;;  * The sum of three operands.
;;  * @param {number} a - One.
;;  * @param {number} b - Another.
;;  * @param {number} c - The last.
;;  * @returns {number}
;;  */
(define (sum3 a b c) (+ a b c))

;; /**
;;  * The first operand less the other three, in order.
;;  * @param {number} a - The minuend.
;;  * @param {number} b - The first subtrahend.
;;  * @param {number} c - The second.
;;  * @param {number} d - The third.
;;  * @returns {number}
;;  */
(define (diff4 a b c d) (- a b c d))

;; /**
;;  * The product of three operands.
;;  * @param {number} a - One.
;;  * @param {number} b - Another.
;;  * @param {number} c - The last.
;;  * @returns {number}
;;  */
(define (prod3 a b c) (* a b c))

;; /**
;;  * A sum with constants among its operands: an exact integer and an
;;  * inexact real, which make the sum inexact.
;;  * @param {number} x - The variable operand.
;;  * @returns {number}
;;  */
(define (with-constants x) (+ x 1 2.5))

(sum3 1 2 3)
(sum3 1 2 3)
(diff4 1 2 3 4)
(diff4 1 2 3 4)
(prod3 1 2 3)
(prod3 1 2 3)
(with-constants 1)
(with-constants 1)

(test-group "arithmetic of more than two operands"
  (test "the tier compiled them" (list *tier-attached* *tier-attached* *tier-attached* *tier-attached*)
        (map compiled? (list sum3 diff4 prod3 with-constants)))
  (test "exact integers" '(6 -8 24) (list (sum3 1 2 3) (diff4 1 2 3 4) (prod3 2 3 4)))
  (test "inexact reals, added left to right" 0.6000000000000001 (sum3 0.1 0.2 0.3))
  (test "an exact sum past the safe range is exact" 9007199254740993 (sum3 9007199254740991 1 1))
  (test "and a product" 18446744074000500000 (prod3 3037000500 3037000500 2))
  (test "a BigInt operand" 1180591620717411303424 (sum3 (expt 2 70) 1 -1))
  (test "an inexact integer made partway is inexact" '(1. #t) (let ((r (sum3 1 2.5 -2.5))) (list r (inexact? r))))
  (test "rationals" '(1 21/4) (list (sum3 1/2 1/3 1/6) (diff4 10 1/2 1/4 4)))
  (test "an exact rational with an inexact real" 5.25 (diff4 10 1/2 0.25 4))
  (test "a complex number" 7+3i (sum3 1 2+3i 4))
  (test "exact zero times inexact reals is inexact, as the primitive makes it" 0. (prod3 0 1.5 2.5))
  (test "a zero from exact integers is exact zero" '(0 #t) (let ((r (prod3 -1 0 5))) (list r (exact? r))))
  (test "an inexact product" 12. (prod3 1.5 2 4))
  (test "constants among the operands" '(4.5 #t) (let ((r (with-constants 1))) (list r (inexact? r))))
  (test "with a box as the variable operand" 5.5 (with-constants 2.))
  (test "boxes among the operands, each an inexact integer" '(6.25 6. 3. 6.5)
        (list (sum3 2.25 3. 1.) (sum3 1. 2. 3.) (prod3 2. .5 3.) (diff4 10. 1 2. .5)))
  (test "a sum of boxes is inexact" #t (inexact? (sum3 1. 2. 3.)))
  (test "a box with a BigInt, which the primitive takes" 1.1805916207174113e21 (sum3 1. (expt 2 70) 1))
  (test "a wrong type, named by its place among all the operands"
        '(("+: expected number at argument 3, got symbol" (x))
          ("+: expected number at argument 2, got symbol" (x))
          ("+: expected number at argument 1, got symbol" (x))
          ("-: expected number at argument 4, got symbol" (y))
          ("*: expected number at argument 2, got symbol" (z))
          ("+: expected number at argument 3, got symbol" (x)))
        (list (outcome (lambda () (sum3 1 2 'x)))
              (outcome (lambda () (sum3 1 'x 2)))
              (outcome (lambda () (sum3 'x 1 2)))
              (outcome (lambda () (diff4 1 2 3 'y)))
              (outcome (lambda () (prod3 2 'z 3)))
              (outcome (lambda () (sum3 1. 2. 'x))))))
