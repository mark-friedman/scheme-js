;; exact_integer_tests.scm -- `exact-integer?`, in either tier.
;;
;; Compiled code asks it inline, of any value: whether it is a JavaScript
;; number that is an integer, or a BigInt ("exact-integer?" in
;; src/compiler/inline.scm). These check that the answers are the
;; interpreter's for every kind of number -- exact integers small and past the
;; safe range, inexact integers, which are boxed, inexact reals that are not
;; integers, infinities and NaN, rationals and complex numbers -- and for
;; values that are not numbers.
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
;;  * Whether a value is an exact integer.
;;  * @param {*} x - The value.
;;  * @returns {boolean}
;;  */
(define (exact-integer x) (exact-integer? x))

(exact-integer 1)
(exact-integer 1)

(test-group "exact-integer?"
  (test "the tier compiled it" *tier-attached* (compiled? exact-integer))
  (test "exact integers, small, at the safe range's ends and past them"
        '(#t #t #t #t #t #t #t)
        (map exact-integer (list 0 -7 2147483648 9007199254740991 -9007199254740991
                                 (expt 2 53) (- (expt 2 70)))))
  (test "inexact integers, boxed" '(#f #f #f #f) (map exact-integer '(1. 0. -0. 1e300)))
  (test "inexact reals that are not integers" '(#f #f) (map exact-integer '(1.5 -0.25)))
  (test "infinities and NaN" '(#f #f #f) (map exact-integer '(+inf.0 -inf.0 +nan.0)))
  (test "rationals and complex numbers" '(#f #f #f) (map exact-integer '(1/2 -7/3 1+2i)))
  (test "values that are not numbers" '(#f #f #f #f #f #f)
        (map exact-integer (list 'a "1" #\1 '(1) (vector 1) #f))))
