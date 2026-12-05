;; class_method_tests.scm -- `define-class` methods and constructor bodies the
;; tier compiled, called from Scheme.
;;
;; A method is a Scheme procedure stored on the class's prototype, and Scheme
;; calling it -- `(obj.m ...)`, `js-invoke`, a `super` call, the class's own
;; construction running its constructor body -- is Scheme calling Scheme: the
;; method gets the caller's values as they are and the receiver as `this`
;; (`callSchemeMethod` in src/core/interpreter/values.js). Once the tier has
;; compiled the method, the call runs its compiled code, on the boundary
;; JavaScript's calls of compiled code use (`Interpreter.callCompiledEntry`),
;; so that what only a run of the interpreter can finish -- a recursion deeper
;; than the JavaScript stack, a continuation escaping through the call, an
;; error -- is finished as it was when every such call was a run.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). A method is a lambda the tier has no
;; name for, which it compiles once it has been called 200 times
;; (`unnamed-calls-before-compiling` in src/compiler/tier.scm), so each method
;; and constructor is called more often than that before it is tested.

(import (scheme base)
        (scheme-js interop))

;; /**
;;  * Whether a procedure is compiled, as JavaScript sees it: a function marked
;;  * `$compiled`.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define method-compiled?
  (let ((marked? (js-eval "(procedure) => procedure.$compiled === true")))
    (lambda (procedure) (marked? procedure))))

;; /**
;;  * A plain Scheme recursion that is no tail call, deeper than the JavaScript
;;  * stack holds unless its frames move to the heap.
;;  * @param {integer} n - How deep.
;;  * @returns {integer} n.
;;  */
(define (plain-depth n) (if (= n 0) 0 (+ 1 (plain-depth (- n 1)))))

(define-class <Counter>
  Counter
  counter?
  (fields (n counter-n set-counter-n!))
  (constructor (n)
    (set! this.n (+ n (- (plain-depth 1000) 1000))))
  (methods
    (get () this.n)
    (echo (x) x)
    (self () this)
    (add! (k) (set! this.n (+ this.n k)) this.n)
    (twice (k) (this.add! k) (this.add! k))
    (deep (k) (plain-depth k))
    (escape (k) (k 'escaped) 'not-escaped)
    (fail () (raise 'failed))
    (wound (k log)
      (dynamic-wind
        (lambda () (vector-set! log 0 'in))
        (lambda () (k 'left))
        (lambda () (vector-set! log 1 'out))))
    (two () (values 1 2))))

(define-class <Doubling> <Counter>
  Doubling
  doubling?
  (fields)
  (constructor (n)
    (super n))
  (methods
    (get () (* 2 (super.get)))))

(define (warm-method thunk)
  (do ((i 0 (+ i 1))) ((= i 250)) (thunk)))
(define warm-counter (Counter 1))
(warm-method (lambda () (Counter 1)))
(warm-method (lambda () (Doubling 1)))
(warm-method (lambda () (warm-counter.get)))
(warm-method (lambda () (warm-counter.echo 1)))
(warm-method (lambda () (warm-counter.self)))
(warm-method (lambda () (warm-counter.add! 0)))
(warm-method (lambda () (warm-counter.twice 0)))
(warm-method (lambda () (warm-counter.deep 10)))
(warm-method (lambda () (call/cc (lambda (k) (warm-counter.escape k)))))
(warm-method (lambda () (guard (e (#t e)) (warm-counter.fail))))
(warm-method (lambda () (call/cc (lambda (k) (warm-counter.wound k (vector #f #f))))))
(warm-method (lambda () (call-with-values (lambda () (warm-counter.two)) list)))
(warm-method (lambda () ((Doubling 1).get)))

(define prototype-of (js-eval "(c) => c.prototype"))

(test-group "the methods the tier compiled"
  (test "compiled in the run with the tier, and only there"
        *tier-attached*
        (and (method-compiled? (js-ref (prototype-of Counter) "get"))
             (method-compiled? (js-ref (prototype-of Counter) "deep"))
             (method-compiled? (js-ref (prototype-of Doubling) "get")))))

(test-group "a compiled method gets the caller's values as they are"
  (define c (Counter 5))
  (test "the receiver is this" #t (eq? c (c.self)))
  (test "a field read" 5 (c.get))
  (test "a flonum stays inexact" #t (eqv? 2. (c.echo 2.)))
  (test "an exact integer stays exact" #t (eqv? 2 (c.echo 2)))
  (test "a bignum passes" #t (= (expt 2 70) (c.echo (expt 2 70))))
  (test "the caller's own vector" #t (let ((v (vector 1 2))) (eq? v (c.echo v))))
  (test "the caller's own list" #t (let ((l (list 1 2))) (eq? l (c.echo l))))
  (test "a method calling another on this" 9 (c.twice 2))
  (test "through js-invoke" 11 (js-invoke c "add!" 2)))

(test-group "what only a run of the interpreter can finish"
  (define c (Counter 0))
  (test "a recursion 100,000 deep in a method" 100000 (c.deep 100000))
  (test "a continuation escaping through the call" 'escaped
        (call/cc (lambda (k) (c.escape k))))
  (test "an error caught outside the call" 'failed (guard (e (#t e)) (c.fail)))
  (test "and a handler installed after it still catches" 'second
        (guard (e (#t 'second)) (raise 'again)))
  (test "dynamic-wind's after runs as a continuation leaves"
        '(left #(in out))
        (let ((log (vector #f #f)))
          (list (call/cc (lambda (k) (c.wound k log))) log)))
  (test "several values reach call-with-values" '(1 2)
        (call-with-values (lambda () (c.two)) list)))

(test-group "constructor bodies and super calls"
  (test "a constructor body the tier compiled" 7 ((Counter 7).get))
  (test "a subclass's constructor passing on to its parent's" 3 (counter-n (Doubling 3)))
  (test "a super call from a compiled method" 6 ((Doubling 3).get)))

;; A method that calls itself on `this`: each call is a call through
;; JavaScript's property, which the JavaScript stack holds, so a recursion deep
;; enough fills the stack, and the error is caught as any other is. What
;; follows it then has to find each run of the interpreter, and each call of
;; compiled code, counted out as it ended, however near the stack's end it was
;; (`Interpreter.run` and `Interpreter.callCompiledEntry`): a continuation that
;; escapes, as `guard` takes one, is taken by the run it belongs to.
(define-class <Descent> Descent descent?
  (fields)
  (methods
    (down (k) (if (= k 0) 0 (+ 1 (this.down (- k 1)))))
    (pair (a b) (cons a b))))

(define descent (Descent))
(warm-method (lambda () (descent.down 3)))
(warm-method (lambda () (descent.pair 1 2)))

(test-group "after the JavaScript stack has filled"
  (test "a recursion through methods answers, or is an error caught"
        #t
        (and (memv (guard (e (#t 'overflowed)) (descent.down 10000)) '(10000 overflowed)) #t))
  (test "and again, deeper"
        #t
        (and (memv (guard (e (#t 'overflowed)) (descent.down 100000)) '(100000 overflowed)) #t))
  (test "a guard still catches what is raised" 'caught (guard (e (#t 'caught)) (raise 'again)))
  (test "and what a compiled method raises" 'caught (guard (e (#t 'caught)) (descent.pair 1)))
  (test "a continuation still escapes" 'escaped (call/cc (lambda (k) (k 'escaped))))
  (test "a method still answers" 3 (descent.down 3)))
