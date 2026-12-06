;; multiple_values_tests.scm -- `let-values`, `let*-values`, `define-values`
;; and `call-with-values`, alike in either tier.
;;
;; R7RS 4.2.2, 5.3.3 and 6.10. Compiled code receives a producer's values
;; without the primitive: written in place, the values are its consumer's
;; arguments, and from a call, they are spread into the consumer's parameters
;; (`lower-call-with-values` in src/compiler/ir.scm). These check that what a
;; program sees is the interpreter's -- the values, their number checked, the
;; order operands are evaluated in, a continuation captured in a producer and
;; run again, values passed through `dynamic-wind` -- and the scope of
;; `let-values`, whose producers are evaluated where the `let-values` is.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js); each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * The message of the error a thunk raises, or #f if it raises none.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {string|boolean}
;;  */
(define (raised thunk)
  (guard (e ((error-object? e) (error-object-message e)))
    (thunk)
    #f))

;; /**
;;  * What happened, in order, for the tests of evaluation order.
;;  * @type {list}
;;  */
(define events '())

;; /**
;;  * Notes an event, and returns a value.
;;  * @param {symbol} event - What happened.
;;  * @param {*} value - What to return.
;;  * @returns {*} The value.
;;  */
(define (note! event value)
  (set! events (cons event events))
  value)

;; /**
;;  * The events since the last call, oldest first, forgetting them.
;;  * @returns {list}
;;  */
(define (take-events!)
  (let ((taken (reverse events)))
    (set! events '())
    taken))

;; ---------------------------------------------------------------------------
;; Values written in place
;; ---------------------------------------------------------------------------

;; Two values written in place, received as two.
(define (written-two x)
  (let-values (((a b) (values x (+ x 1))))
    (list a b)))

;; Values written after an expression, in a `begin`.
(define (written-after-expression x)
  (let-values (((a b) (begin (note! 'before #f) (values x (* x 2)))))
    (list a b)))

;; No values, received as none.
(define (written-none)
  (let-values ((() (values)))
    'none))

;; One value written as itself, received as one.
(define (written-one x)
  (let-values (((a) x))
    (* a 10)))

;; Values written in place, received by a rest parameter.
(define (written-rest x)
  (let-values (((a . more) (values x 2 3)))
    (list a more)))

;; Values written in place, received as a list.
(define (written-all x)
  (let-values ((all (values x 'b 'c)))
    all))

;; The operands of `values`, evaluated left to right, before the body.
(define (written-order)
  (let-values (((a b) (values (note! 'first 1) (note! 'second 2))))
    (note! 'body (+ a b))))

(written-two 1) (written-two 1)
(written-after-expression 1) (written-after-expression 1) (take-events!)
(written-none) (written-none)
(written-one 1) (written-one 1)
(written-rest 1) (written-rest 1)
(written-all 1) (written-all 1)
(written-order) (written-order) (take-events!)

(test-group "multiple values: written in place"
  (test "two values, received as two" '(5 6) (written-two 5))
  (test "values after an expression" '((7 14) (before)) (list (written-after-expression 7) (take-events!)))
  (test "no values, received as none" 'none (written-none))
  (test "one value written as itself" 30 (written-one 3))
  (test "received by a rest parameter" '(1 (2 3)) (written-rest 1))
  (test "received as a list" '(a b c) (written-all 'a))
  (test "the operands evaluated left to right, before the body" '(3 (first second body))
        (list (written-order) (take-events!))))

;; ---------------------------------------------------------------------------
;; Values from a call
;; ---------------------------------------------------------------------------

;; /**
;;  * Two values, from a procedure.
;;  * @param {number} x - A number.
;;  * @returns {values} x and its double.
;;  */
(define (two-values x) (values x (* 2 x)))

;; /**
;;  * Three values.
;;  * @returns {values} 1, 2 and 3.
;;  */
(define (three-values) (values 1 2 3))

;; /**
;;  * No values.
;;  * @returns {values} None.
;;  */
(define (no-values) (values))

;; Two values from a call.
(define (from-call x)
  (let-values (((a b) (two-values x)))
    (+ a b)))

;; One value from a call, received as one.
(define (from-call-one x)
  (let-values (((a) (+ x 1)))
    a))

;; No values from a call.
(define (from-call-none)
  (let-values ((() (no-values)))
    'none))

;; Values from a call, received by a rest parameter and as a list.
(define (from-call-rest)
  (let-values (((a . more) (three-values))
               (all (three-values)))
    (list a more all)))

;; Values from a call, written as `call-with-values` with both procedures in
;; place.
(define (from-call-written)
  (call-with-values (lambda () (two-values 4)) (lambda (a b) (- b a))))

;; Values from a call, to a consumer given by name.
(define (from-call-to-list)
  (call-with-values three-values list))

;; A loop whose next values come from a call, as `values-pipeline` has it.
(define (values-loop n)
  (let loop ((i 0) (lo 0) (hi 0))
    (if (= i n)
        (list lo hi)
        (let-values (((a b) (two-values i)))
          (loop (+ i 1) (+ lo a) (+ hi b))))))

(from-call 1) (from-call 1)
(from-call-one 1) (from-call-one 1)
(from-call-none) (from-call-none)
(from-call-rest) (from-call-rest)
(from-call-written) (from-call-written)
(from-call-to-list) (from-call-to-list)
(values-loop 3) (values-loop 3)

(test-group "multiple values: from a call"
  (test "two values" 9 (from-call 3))
  (test "one value" 8 (from-call-one 7))
  (test "no values" 'none (from-call-none))
  (test "a rest parameter, and all as a list" '(1 (2 3) (1 2 3)) (from-call-rest))
  (test "call-with-values, both written in place" 4 (from-call-written))
  (test "call-with-values to list" '(1 2 3) (from-call-to-list))
  (test "a loop receiving its next values" '(45 90) (values-loop 10)))

;; ---------------------------------------------------------------------------
;; How many values
;; ---------------------------------------------------------------------------

;; Too many values from a call.
(define (too-many)
  (let-values (((a b) (three-values)))
    (list a b)))

;; Too few values from a call.
(define (too-few)
  (let-values (((a b c) (two-values 1)))
    (list a b c)))

;; One value, where two are wanted.
(define (one-for-two x)
  (let-values (((a b) (+ x 1)))
    (list a b)))

;; Values where none are wanted.
(define (some-for-none)
  (let-values ((() (two-values 1)))
    'none))

(raised too-many) (raised too-many)
(raised too-few) (raised too-few)
(raised (lambda () (one-for-two 1))) (raised (lambda () (one-for-two 1)))
(raised some-for-none) (raised some-for-none)

(test-group "multiple values: how many"
  (test "too many values raise an error" #t (string? (raised too-many)))
  (test "too few values raise an error" #t (string? (raised too-few)))
  (test "one value where two are wanted raises an error" #t (string? (raised (lambda () (one-for-two 1)))))
  (test "values where none are wanted raise an error" #t (string? (raised some-for-none))))

;; ---------------------------------------------------------------------------
;; Continuations, dynamic-wind
;; ---------------------------------------------------------------------------

;; The continuation of a producer, kept to be run again.
(define saved #f)

;; Values from a producer that captures its continuation; run again with
;; other values, the body runs again with them.
(define (captured)
  (let-values (((a b) (call/cc (lambda (k) (set! saved k) (values 1 2)))))
    (note! (list a b) #f)
    (+ a b)))

;; Values passed out through `dynamic-wind`.
(define (through-wind)
  (let-values (((a b) (dynamic-wind
                       (lambda () (note! 'in #f))
                       (lambda () (two-values 5))
                       (lambda () (note! 'out #f)))))
    (list a b)))

(captured) (captured) (take-events!)
(through-wind) (through-wind) (take-events!)

;; /**
;;  * Runs `captured`, then its producer's continuation once more with 10 and
;;  * 20, and gives the results the body noted.
;;  * @returns {list}
;;  */
(define (captured-twice)
  (let ((runs 0))
    (captured)
    (set! runs (+ runs 1))
    (if (= runs 1) (saved 10 20))
    (take-events!)))

(test-group "multiple values: continuations and dynamic-wind"
  (test "a producer's continuation, run again, gives the body new values" '((1 2) (10 20))
        (captured-twice))
  (test "values passed out through dynamic-wind" '((5 10) (in out)) (list (through-wind) (take-events!))))

;; ---------------------------------------------------------------------------
;; Scope: let-values, let*-values, define-values
;; ---------------------------------------------------------------------------

;; A later clause's producer sees the binding outside, not an earlier clause's.
(define (parallel-scope)
  (let ((a 1))
    (let-values (((a) (values 2)) ((b) (values a)))
      (list a b))))

;; A later clause's producer sees an earlier clause's binding.
(define (sequential-scope)
  (let ((a 1))
    (let*-values (((a) (values 2)) ((b) (values a)))
      (list a b))))

;; Clauses of several values each, and a rest parameter among them.
(define (parallel-clauses x)
  (let-values (((a b) (values x 2)) ((c . d) (values 3 4 5)) (e (values 6)))
    (list a b c d e)))

;; Definitions of several values in a body.
(define (defined-values x)
  (define-values (q r) (floor/ x 7))
  (define-values (s . more) (values 1 2 3))
  (define-values all (values 'p 'q))
  (list q r s more all))

;; A consumer whose body defines a name the procedure's body defines too:
;; run where the call is, its definition is its own, not the procedure's.
(define (consumer-defines x)
  (define (step i) (* i 2))
  (let-values (((a b) (two-values x)))
    (define (step i) (+ i 100))
    (list (step a) b))
  (list (step x)
        (let-values (((a b) (two-values x)))
          (define (step i) (+ i 100))
          (step b))))

;; Top-level definitions of several values.
(define-values (top-q top-r) (truncate/ -17 5))

(parallel-scope) (parallel-scope)
(sequential-scope) (sequential-scope)
(parallel-clauses 1) (parallel-clauses 1)
(defined-values 30) (defined-values 30)
(consumer-defines 1) (consumer-defines 1)

(test-group "multiple values: scope"
  (test "let-values: producers see the bindings outside" '(2 1) (parallel-scope))
  (test "let*-values: a producer sees the clauses before it" '(2 2) (sequential-scope))
  (test "let-values: clauses of several values, a rest parameter" '(1 2 3 (4 5) (6))
        (parallel-clauses 1))
  (test "define-values in a body" '(4 2 1 (2 3) (p q)) (defined-values 30))
  (test "a consumer's definition of a name the procedure defines is its own" '(10 110)
        (consumer-defines 5))
  (test "define-values at the top level" '(-3 -2) (list top-q top-r)))

;; ---------------------------------------------------------------------------
;; Values of the numeric procedures
;; ---------------------------------------------------------------------------

;; The quotient and remainder of floor/ and truncate/, and exact-integer-sqrt.
(define (numeric-values n d)
  (let-values (((fq fr) (floor/ n d))
               ((tq tr) (truncate/ n d))
               ((s rest) (exact-integer-sqrt (abs n))))
    (list fq fr tq tr s rest)))

(numeric-values 17 5) (numeric-values 17 5)

(test-group "multiple values: numeric procedures"
  (test "floor/, truncate/ and exact-integer-sqrt, positive" '(3 2 3 2 4 1) (numeric-values 17 5))
  (test "floor/ and truncate/ of a negative dividend" '(-4 3 -3 -2 4 1) (numeric-values -17 5)))
