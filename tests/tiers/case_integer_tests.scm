;; case_integer_tests.scm -- `case` on exact integers, in either tier.
;;
;; Compiled code compares a value with an exact integer constant in the safe
;; range by identity, `===`, as with a symbol or a character, rather than
;; calling `eqv?` ("eqv?" in src/compiler/inline.scm): an exact integer there
;; is a JavaScript number, and an inexact integer is boxed, so the one number
;; `===` to an exact integer constant is that integer. These check that the
;; answers are the interpreter's: an inexact integer of the same value, 0.0
;; and -0.0 among them, matches no exact datum; neither does an exact integer
;; past the safe range, a BigInt, nor a rational; and a zero computed from
;; exact integers, which JavaScript's arithmetic can make -0, is still zero.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * What a value is, by `case` on exact integer data.
;;  * @param {*} n - The value.
;;  * @returns {symbol}
;;  */
(define (classify n)
  (case n
    ((0) 'zero)
    ((1 2 3) 'small)
    ((-7) 'minus-seven)
    ((9007199254740991) 'largest)
    ((-9007199254740991) 'smallest)
    (else 'other)))

;; /**
;;  * Whether a value is eqv? to an exact integer constant, the test `case`
;;  * makes, written out.
;;  * @param {*} n - The value.
;;  * @returns {list} Whether it is eqv? to 2, and to 2 with the constant first.
;;  */
(define (two? n)
  (list (eqv? n 2) (eqv? 2 n)))

;; /**
;;  * A zero made from exact integers by multiplying a negative one by zero,
;;  * which JavaScript's `*` makes -0.
;;  * @param {integer} a - A negative exact integer.
;;  * @param {integer} b - Zero.
;;  * @returns {integer}
;;  */
(define (product a b) (* a b))

(classify 1)
(classify 1)
(two? 1)
(two? 1)
(product 1 1)
(product 1 1)

(test-group "case on exact integers"
  (test "the tier compiled them" (list *tier-attached* *tier-attached*)
        (list (eq? #t (js-ref classify "$compiled")) (eq? #t (js-ref two? "$compiled"))))
  (test "each datum" '(zero small small small minus-seven largest smallest)
        (map classify '(0 1 2 3 -7 9007199254740991 -9007199254740991)))
  (test "an integer no clause names" '(other other other) (map classify '(4 -1 100)))
  (test "an inexact integer of a datum's value matches no exact datum" '(other other other other)
        (map classify (list 1. 2. -7. 9007199254740991.)))
  (test "nor does 0.0, nor -0.0" '(other other) (map classify (list 0. -0.)))
  (test "nor an exact integer past the safe range" '(other other)
        (map classify (list 9007199254740992 (- (expt 2 70)))))
  (test "nor a rational, nor an inexact fraction" '(other other) (map classify (list 1/2 2.5)))
  (test "nor what is not a number" '(other other other other)
        (map classify (list 'a #\1 "1" '(1))))
  (test "a zero computed from exact integers is zero, whatever sign JavaScript gave it" '(zero zero)
        (list (classify (product -1 0)) (classify (- 0))))
  (test "eqv? against an exact integer constant, either way round" '((#t #t) (#f #f) (#f #f) (#f #f))
        (map two? (list 2 2. 3 (expt 2 70)))))
