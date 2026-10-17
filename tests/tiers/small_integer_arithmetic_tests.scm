;; small_integer_arithmetic_tests.scm -- `+` and `-` of two operands, in either tier.
;;
;; Compiled code adds or subtracts two integers that fit in 32 bits with the
;; JavaScript operator alone, since their sum or difference is a safe integer,
;; and tests anything else as before: two numbers whose result needs no
;; deciding, then the runtime ("numeric-arithmetic" in src/compiler/inline.scm).
;; These check that the answers are the interpreter's on each side of 32 bits
;; and of the safe range, where an exact result becomes a BigInt, and for what
;; the 32-bit test must not take: a BigInt, which `|` refuses, an inexact
;; integer, which is a box, a non-integral inexact, and a wrong type.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * The sum and difference of two numbers, and each against a constant that
;;  * fits in 32 bits.
;;  * @param {number} a - The first.
;;  * @param {number} b - The second.
;;  * @returns {list}
;;  */
(define (sums a b)
  (list (+ a b) (- a b) (+ a 1) (- a 1) (- 1 b)))

;; /**
;;  * The sum of a number and a constant beyond 32 bits.
;;  * @param {number} a - The number.
;;  * @returns {number}
;;  */
(define (beyond a)
  (+ a 4294967296))

(sums 1 2)
(sums 1 2)
(beyond 1)
(beyond 1)

;; Each row is (a b a+b a-b a+1 a-1 1-b), computed apart.
(define rows
  '((3 4 7 -1 4 2 -3)
    (2147483647 1 2147483648 2147483646 2147483648 2147483646 0)
    (-2147483648 1 -2147483647 -2147483649 -2147483647 -2147483649 0)
    (2147483647 2147483647 4294967294 0 2147483648 2147483646 -2147483646)
    (-2147483648 -2147483648 -4294967296 0 -2147483647 -2147483649 2147483649)
    (2147483648 -1 2147483647 2147483649 2147483649 2147483647 2)
    (9007199254740991 1 9007199254740992 9007199254740990 9007199254740992 9007199254740990 0)
    (-9007199254740991 -1 -9007199254740992 -9007199254740990 -9007199254740990 -9007199254740992 2)
    (9007199254740992 1 9007199254740993 9007199254740991 9007199254740993 9007199254740991 0)))

(test-group "Small integer arithmetic"
  (test "the tier compiled it" *tier-attached* (eq? #t (js-ref sums "$compiled")))
  (for-each (lambda (row)
              (test (string-append "of " (number->string (car row)) " and " (number->string (cadr row)))
                    (cddr row)
                    (sums (car row) (cadr row))))
            rows)
  (test "results beyond the safe range are exact" '(#t #t #t #t #t)
        (map exact? (sums 9007199254740991 -9007199254740991)))
  (test "against a constant beyond 32 bits" '(4294967297 4294967295.5 8589934592)
        (list (beyond 1) (beyond -.5) (beyond 4294967296)))
  (test "inexact integers, which are boxes" '(3. -1. 2. 0. -1.) (sums 1. 2.))
  (test "an inexact integer and an exact one" '(3. -1. 2. 0. -1) (sums 1. 2))
  (test "non-integral inexacts whose sum is integral" '(1. 0. 1.5 -.5 .5) (sums .5 .5))
  (test "a non-integral inexact and an exact integer" '(2.5 -1.5 1.5 -.5 -1) (sums .5 2))
  (test "an exact rational" '(5/6 -1/6 4/3 -2/3 1/2) (sums 1/3 1/2))
  (test "a wrong type is the primitive's error" #t
        (guard (e (#t #t)) (sums 'a 1) #f)))
