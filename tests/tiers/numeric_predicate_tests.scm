;; numeric_predicate_tests.scm -- `zero?`, `positive?`, `negative?`, `odd?`
;; and `even?`, in either tier.
;;
;; Compiled code answers them inline for a real held as a JavaScript number or
;; an inexact integer's box, parity for an integer held either way, and
;; otherwise calls the primitive ("Signs and parities" in
;; src/compiler/inline.scm). These check that the answers are the
;; interpreter's for every kind of number -- exact integers small and past the
;; safe range, an inexact integer, which is boxed, an inexact real, a
;; rational, a complex number, the infinities and NaN -- and that what is not
;; a number, or not an integer where one is wanted, is still refused.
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
;;  * Whether a thunk raises an error.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {boolean}
;;  */
(define (refuses? thunk)
  (guard (e (#t #t)) (thunk) #f))

;; /**
;;  * The signs of a number, as `zero?`, `positive?` and `negative?` answer.
;;  * @param {number} x - The number.
;;  * @returns {list}
;;  */
(define (signs x) (list (zero? x) (positive? x) (negative? x)))

;; /**
;;  * The parities of an integer, as `odd?` and `even?` answer.
;;  * @param {integer} x - The integer.
;;  * @returns {list}
;;  */
(define (parities x) (list (odd? x) (even? x)))

(signs 1)
(signs 1)
(parities 1)
(parities 1)

(test-group "Signs and parities"
  (test "the tier compiled them" (list *tier-attached* *tier-attached*)
        (list (compiled? signs) (compiled? parities)))
  (test "of exact integers"
        '((#t #f #f) (#f #t #f) (#f #f #t) (#f #t #f) (#f #f #t))
        (map signs (list 0 7 -7 9007199254740991 -9007199254740991)))
  (test "past the safe range" '((#f #t #f) (#f #f #t))
        (map signs (list (expt 2 70) (- (expt 2 70)))))
  (test "of inexact integers, which are boxed" '((#t #f #f) (#t #f #f) (#f #t #f) (#f #f #t))
        (map signs (list 0. -0. 3. -3.)))
  (test "of inexact integers past the safe range" '((#f #t #f) (#f #f #t))
        (map signs (list 1e300 -1e300)))
  (test "of inexact reals" '((#f #t #f) (#f #f #t)) (map signs (list .5 -.5)))
  (test "of the infinities and NaN" '((#f #t #f) (#f #f #t) (#f #f #f))
        (map signs (list +inf.0 -inf.0 +nan.0)))
  (test "of rationals" '((#f #t #f) (#f #f #t)) (map signs (list 1/2 -1/2)))
  (test "zero? of complex numbers" '(#t #f) (list (zero? (make-rectangular 0. 0.)) (zero? (make-rectangular 0 1))))
  (test "positive? and negative? refuse a complex number" '(#t #t)
        (list (refuses? (lambda () (positive? (make-rectangular 1 1))))
              (refuses? (lambda () (negative? (make-rectangular 1 1))))))
  (test "each refuses what is not a number" '(#t #t #t)
        (list (refuses? (lambda () (signs 'a))) (refuses? (lambda () (signs "1"))) (refuses? (lambda () (signs #f)))))
  (test "parities of small exact integers" '((#f #t) (#t #f) (#t #f) (#f #t) (#t #f))
        (map parities (list 0 1 -1 -2 -7)))
  (test "past 32 bits and up to the safe range" '((#t #f) (#f #t) (#t #f) (#t #f) (#f #t))
        (map parities (list 2147483647 2147483648 4294967297 9007199254740991 -9007199254740990)))
  (test "past the safe range" '((#f #t) (#t #f))
        (map parities (list (expt 2 70) (+ (expt 2 70) 1))))
  (test "of inexact integers" '((#t #f) (#f #t) (#f #t) (#f #t)) (map parities (list 3. -4. 0. -0.)))
  (test "of inexact integers past 32 bits and past the safe range" '((#t #f) (#t #f) (#f #t) (#f #t))
        (map parities (list 4294967297. 9007199254740991. 1e300 -1e300)))
  (test "each refuses what is not an integer" '(#t #t #t #t #t)
        (list (refuses? (lambda () (parities 1.5))) (refuses? (lambda () (parities 1/2)))
              (refuses? (lambda () (parities +inf.0))) (refuses? (lambda () (parities +nan.0)))
              (refuses? (lambda () (parities 'a))))))
