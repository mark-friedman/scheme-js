;; vector_set_tests.scm -- `vector-set!`, in either tier.
;;
;; Compiled code writes the array itself where the vector is an array and the
;; index an exact integer inside it, and otherwise calls the primitive
;; ("vector-set!" in src/compiler/inline.scm). These check that the vector
;; and the answers are the interpreter's at the edges of that test: the last
;; element and one past it, a negative index, an inexact integer, which the
;; primitive takes, a rational and a BigInt, which it refuses, and what is not
;; a vector.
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
;;  * Stores a value in a vector.
;;  * @param {vector} v - The vector.
;;  * @param {integer} i - The index.
;;  * @param {*} x - The value.
;;  * @returns {*} What `vector-set!` returns.
;;  */
(define (store! v i x) (vector-set! v i x))

;; /**
;;  * A fresh vector of three symbols with one element replaced.
;;  * @param {integer} i - The index.
;;  * @param {*} x - The value.
;;  * @returns {vector}
;;  */
(define (replaced i x)
  (let ((v (vector 'a 'b 'c)))
    (store! v i x)
    v))

;; /**
;;  * Fills a fresh vector with the squares of its indices, writing in a loop.
;;  * @param {integer} n - The length.
;;  * @returns {vector}
;;  */
(define (squares n)
  (let ((v (make-vector n 0)))
    (do ((i 0 (+ i 1))) ((= i n) v)
      (vector-set! v i (* i i)))))

(replaced 0 'x)
(replaced 0 'x)
(squares 2)
(squares 2)

(test-group "vector-set!"
  (test "the tier compiled it" *tier-attached* (compiled? store!))
  (test "each element" '(#(x b c) #(a x c) #(a b x)) (map (lambda (i) (replaced i 'x)) '(0 1 2)))
  (test "a value that is #f" #(a #f c) (replaced 1 #f))
  (test "in a loop" #(0 1 4 9 16) (squares 5))
  (test "what it returns is the primitive's" (vector-set! (vector 1) 0 2) (store! (vector 1) 0 2))
  (test "one past the end"
        '("vector-set!: index out of range [0, 2], got 3" (3)) (outcome (lambda () (replaced 3 'x))))
  (test "a negative index"
        '("vector-set!: index out of range [0, 2], got -1" (-1)) (outcome (lambda () (replaced -1 'x))))
  (test "an inexact integer index, which the primitive takes" #(a x c) (replaced 1. 'x))
  (test "a rational index"
        '("vector-set!: expected exact integer at argument 2, got rational" (1/2))
        (outcome (lambda () (replaced 1/2 'x))))
  (test "a BigInt index" (outcome (lambda () (vector-set! (vector 'a 'b 'c) (expt 2 70) 'x)))
        (outcome (lambda () (replaced (expt 2 70) 'x))))
  (test "a list"
        '("vector-set!: expected vector at argument 1, got pair" ((1 2 3)))
        (outcome (lambda () (store! (list 1 2 3) 0 'x))))
  (test "a string"
        '("vector-set!: expected vector at argument 1, got string" ("abc"))
        (outcome (lambda () (store! (string #\a #\b #\c) 0 #\x))))
  (test "an empty vector" '("vector-set!: index out of range [0, -1], got 0" (0))
        (outcome (lambda () (store! (vector) 0 'x)))))
