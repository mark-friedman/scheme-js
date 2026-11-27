;; double_procedure_tests.scm -- procedures on raw doubles, in either tier.
;;
;; A procedure whose every value is an inexact real -- its parameters, what
;; it computes from them with `+`, `-` and `*`, what it returns, and its calls
;; to itself -- and which calls nothing else, has a second entry on raw
;; doubles beside its compiled one ("Procedures on raw doubles" in
;; src/compiler/emit.scm), entered when its arguments arrive inexact, so its
;; recursive calls pass no boxes. Either way the answers, and their exactness,
;; are those the interpreter gives: these check them where the second entry
;; could differ -- an exact argument, -0.0, a recursion deeper than the stack
;; has room for, a procedure redefined after its calls were compiled.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * Fibonacci's numbers on inexact reals, as `fibfp` in benchmarks/r7rs/src.
;;  * @param {number} n - Which.
;;  * @returns {number}
;;  */
(define (fib-fp n) (if (< n 2.) n (+ (fib-fp (- n 1.)) (fib-fp (- n 2.)))))

;; /**
;;  * x, counted down by ones to under 1 and back up, by a recursion as deep.
;;  * @param {number} x - The start.
;;  * @returns {number}
;;  */
(define (down x) (if (< x 1.) x (+ 1. (down (- x 1.)))))

;; /**
;;  * x counted up by ones past a limit, by a tail call to itself.
;;  * @param {number} x - The start.
;;  * @param {number} limit - The limit.
;;  * @returns {number}
;;  */
(define (count-to x limit) (if (> x limit) x (count-to (+ x 1.) limit)))

;; /**
;;  * The first sum of squares of a and b past 100, a counted up by ones, the
;;  * sum bound by a `let`.
;;  * @param {number} a - The first.
;;  * @param {number} b - The second.
;;  * @returns {number}
;;  */
(define (hyp a b) (let ((s (+ (* a a) (* b b)))) (if (> s 100.) s (hyp (+ a 1.) b))))

;; /**
;;  * The same as `fib-fp`, to be redefined once its calls are compiled.
;;  * @param {number} n - Which.
;;  * @returns {number}
;;  */
(define (fib-again n) (if (< n 2.) n (+ (fib-again (- n 1.)) (fib-again (- n 2.)))))

(define (warm thunk) (thunk) (thunk))
(warm (lambda () (fib-fp 3.)))
(warm (lambda () (down 3.)))
(warm (lambda () (count-to 0. 3.)))
(warm (lambda () (hyp 3. 4.)))
(warm (lambda () (fib-again 5.)))

;; Its calls to itself now reach another procedure.
(define kept-fib fib-again)
(set! fib-again (lambda (n) 100.))

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

(test-group "procedures on raw doubles"
  (test "the tier compiled them, and only in the run with it attached" *tier-attached*
        (and (compiled? fib-fp) (compiled? down) (compiled? count-to) (compiled? hyp) (compiled? kept-fib)))
  (test "an integral result is inexact" '(6765. #f) (let ((x (fib-fp 20.))) (list x (exact? x))))
  (test "and one that is not" 99.5 (fib-fp 10.5))
  (test "an exact argument, which the procedure's constants make inexact" 6765. (fib-fp 20))
  (test "-0.0 keeps its sign" "-0.0" (number->string (fib-fp -0.)))
  (test "a recursion deeper than the stack has room for" 100000. (down 100000.))
  (test "a tail call to itself a million times" 1000001. (count-to 0. 1000000.))
  (test "an exact limit" 11. (count-to 0. 10))
  (test "a sum bound by a let" '(116. 116.) (list (hyp 3. 4.) (hyp 3 4.)))
  (test "redefined, its calls to itself reach the new definition" 200. (kept-fib 5.)))
