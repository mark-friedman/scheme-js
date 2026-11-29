;; vector_ref_tests.scm -- `vector-ref`, in either tier.
;;
;; Compiled code reads the array itself where the vector is an array and the
;; index an exact integer inside it, and otherwise calls the primitive
;; ("vector-ref" in src/compiler/inline.scm). These check that the answers
;; are the interpreter's at the edges of that test: the last element and one
;; past it, a negative index, an inexact integer, which the primitive takes,
;; a rational and a BigInt, which it refuses, and what is not a vector.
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
;;  * An element of a vector.
;;  * @param {vector} v - The vector.
;;  * @param {integer} i - The index.
;;  * @returns {*}
;;  */
(define (element v i) (vector-ref v i))

(define three (vector 'a 'b 'c))

(element three 0)
(element three 0)

(test-group "vector-ref"
  (test "the tier compiled it" *tier-attached* (compiled? element))
  (test "each element" '(a b c) (map (lambda (i) (element three i)) '(0 1 2)))
  (test "an element that is #f, which a fast path must not take for a miss" #f (element (vector 1 #f) 1))
  (test "one past the end"
        '("vector-ref: index out of range [0, 2], got 3" (3)) (outcome (lambda () (element three 3))))
  (test "a negative index"
        '("vector-ref: index out of range [0, 2], got -1" (-1)) (outcome (lambda () (element three -1))))
  (test "an inexact integer index, which the primitive takes" 'b (element three 1.))
  (test "a rational index"
        '("vector-ref: expected exact integer at argument 2, got rational" (1/2))
        (outcome (lambda () (element three 1/2))))
  (test "a BigInt index" (outcome (lambda () (vector-ref three (expt 2 70))))
        (outcome (lambda () (element three (expt 2 70)))))
  (test "a list"
        '("vector-ref: expected vector at argument 1, got pair" ((1 2 3)))
        (outcome (lambda () (element '(1 2 3) 0))))
  (test "a string"
        '("vector-ref: expected vector at argument 1, got string" ("abc"))
        (outcome (lambda () (element "abc" 0))))
  (test "an empty vector" '("vector-ref: index out of range [0, -1], got 0" (0))
        (outcome (lambda () (element (vector) 0)))))
