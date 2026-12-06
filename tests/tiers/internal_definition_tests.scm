;; internal_definition_tests.scm -- the definitions at the head of a body,
;; and `letrec*`, in either tier.
;;
;; A body's definitions mean what `letrec*` means (R7RS 5.3.2): each name is
;; bound throughout the body, and the definitions are evaluated in order. The
;; compiler may group the procedures a body defines into `letrec`s of their
;; own, ordered so that each group comes after the groups it refers to, since
;; making a procedure has no effect anyone can see; these tests hold what that
;; must keep: a procedure that refers to a name defined after it, a pair that
;; refer to each other, a procedure whose name is assigned, definitions a
;; macro leaves in a `begin`, a definition whose initializer is entered again
;; by a continuation, and a procedure defined inside that escapes.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). Each procedure is called several
;; times in a test, since the tier compiles a procedure on its second call.

(import (scheme base))

;; ---------------------------------------------------------------------------
;; Loops and helpers
;; ---------------------------------------------------------------------------

;; /**
;;  * The sum of 0 .. n-1, by a loop defined inside.
;;  * @param {number} n
;;  * @returns {number}
;;  */
(define (sum-defined n)
  (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc i))))
  (loop 0 0))

;; /**
;;  * One more than the sum of 0 .. n-1: the loop's value is wanted.
;;  * @param {number} n
;;  * @returns {number}
;;  */
(define (sum-defined-plus-one n)
  (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc i))))
  (+ 1 (loop 0 0)))

;; /**
;;  * Whether n is even, by a pair of procedures defined inside that call
;;  * each other.
;;  * @param {number} n
;;  * @returns {symbol}
;;  */
(define (parity n)
  (define (ev? k) (if (= k 0) #t (od? (- k 1))))
  (define (od? k) (if (= k 0) #f (ev? (- k 1))))
  (if (ev? n) 'even 'odd))

;; /**
;;  * A helper defined inside, called twice, by another defined after it.
;;  * @param {number} x
;;  * @returns {number}
;;  */
(define (squares x)
  (define (square y) (* y y))
  (define (twice y) (+ (square y) (square (+ y 1))))
  (twice x))

;; /**
;;  * The same, the helper defined after the procedure that calls it.
;;  * @param {number} x
;;  * @returns {number}
;;  */
(define (squares-backwards x)
  (define (twice y) (+ (square y) (square (+ y 1))))
  (define (square y) (* y y))
  (twice x))

;; /**
;;  * A loop defined inside, not in tail position of its own recursion: the
;;  * list 0 .. n-1.
;;  * @param {number} n
;;  * @returns {list}
;;  */
(define (iota-defined n)
  (define (from i) (if (= i n) '() (cons i (from (+ i 1)))))
  (from 0))

;; /**
;;  * A count defined inside, recursing n deep, deeper than the JavaScript
;;  * stack at the largest n given.
;;  * @param {number} n
;;  * @returns {number}
;;  */
(define (deep-count n)
  (define (count i) (if (= i 0) 0 (+ 1 (count (- i 1)))))
  (count n))

;; /**
;;  * A definition shadowing a parameter of its name.
;;  * @param {*} loop - Ignored: the body's loop is the one called.
;;  * @returns {number}
;;  */
(define (shadowing loop)
  (define (loop i) (if (= i 3) i (loop (+ i 1))))
  (loop 0))

(test-group "internal definitions: loops and helpers"
  (test "a loop defined inside" '(4950 4950 4950 0)
        (list (sum-defined 100) (sum-defined 100) (sum-defined 100) (sum-defined 0)))
  (test "a loop defined inside, its value wanted" '(4951 4951 4951)
        (list (sum-defined-plus-one 100) (sum-defined-plus-one 100) (sum-defined-plus-one 100)))
  (test "a pair defined inside that call each other" '(even odd even odd)
        (list (parity 10) (parity 7) (parity 0) (parity 21)))
  (test "a helper called by one defined after it" '(41 41 41)
        (list (squares 4) (squares 4) (squares 4)))
  (test "a helper defined after the one that calls it" '(41 41 41)
        (list (squares-backwards 4) (squares-backwards 4) (squares-backwards 4)))
  (test "a recursion defined inside, building a list" '((0 1 2) (0 1 2) ())
        (list (iota-defined 3) (iota-defined 3) (iota-defined 0)))
  (test "a recursion defined inside, deeper than the stack" '(10 10 100000)
        (list (deep-count 10) (deep-count 10) (deep-count 100000)))
  (test "a definition shadowing a parameter" '(3 3 3)
        (list (shadowing 'x) (shadowing 'x) (shadowing 'x))))

;; ---------------------------------------------------------------------------
;; Procedures that escape
;; ---------------------------------------------------------------------------

;; /**
;;  * A counter: a procedure defined inside, returned, that counts its calls
;;  * in a variable defined beside it.
;;  * @returns {procedure}
;;  */
(define (make-counter)
  (define count 0)
  (define (next!) (set! count (+ count 1)) count)
  next!)

;; /**
;;  * A procedure defined inside, passed to another defined inside.
;;  * @param {number} x
;;  * @returns {number}
;;  */
(define (passed-on x)
  (define (add y) (+ x y))
  (define (apply-twice f y) (f (f y)))
  (apply-twice add 1))

;; /**
;;  * A pair of procedures defined inside that call each other, returned.
;;  * @returns {pair} The even and odd tests.
;;  */
(define (parity-pair)
  (define (ev? k) (if (= k 0) #t (od? (- k 1))))
  (define (od? k) (if (= k 0) #f (ev? (- k 1))))
  (cons ev? od?))

(test-group "internal definitions: procedures that escape"
  (test "a counter defined inside" '(1 2 3 1)
        (let ((a (make-counter)) (b (make-counter)))
          (let* ((x (a)) (y (a)) (z (a)))
            (list x y z (b)))))
  (test "a procedure passed to another defined beside it" '(21 21 21)
        (list (passed-on 10) (passed-on 10) (passed-on 10)))
  (test "a pair returned, calling each other" '(#t #f #t)
        (let ((p (parity-pair)) (q (parity-pair)))
          (list ((car p) 4) ((cdr q) 4) ((cdr p) 3)))))

;; ---------------------------------------------------------------------------
;; Order, and names defined later
;; ---------------------------------------------------------------------------

;; /**
;;  * A procedure that refers to a variable defined after it.
;;  * @returns {number}
;;  */
(define (refers-later)
  (define (get) x)
  (define x 5)
  (get))

;; /**
;;  * A procedure that calls one defined after a variable defined after it.
;;  * @returns {number}
;;  */
(define (across-a-variable)
  (define (f) (g))
  (define y 2)
  (define (g) (* y 10))
  (f))

;; /**
;;  * A variable defined from a procedure defined before it.
;;  * @returns {number}
;;  */
(define (value-from-earlier)
  (define (f) 7)
  (define x (+ (f) 1))
  (define (g) (* x 2))
  (g))

;; /**
;;  * Definitions in the order they are written: each records itself.
;;  * @returns {list}
;;  */
(define (in-order)
  (define trail '())
  (define a (begin (set! trail (cons 'a trail)) 1))
  (define (f) (+ a b))
  (define b (begin (set! trail (cons 'b trail)) 2))
  (list (reverse trail) (f)))

;; /**
;;  * A procedure assigned after its definition, called through another
;;  * defined before the assignment.
;;  * @returns {list}
;;  */
(define (assigned-procedure)
  (define (f) 1)
  (define (call-f) (f))
  (let ((before (call-f)))
    (set! f (lambda () 2))
    (list before (call-f) (f))))

(test-group "internal definitions: order, and names defined later"
  (test "a procedure refers to a variable defined after it" '(5 5 5)
        (list (refers-later) (refers-later) (refers-later)))
  (test "a procedure calls one defined after a variable" '(20 20 20)
        (list (across-a-variable) (across-a-variable) (across-a-variable)))
  (test "a variable defined from a procedure before it" '(16 16 16)
        (list (value-from-earlier) (value-from-earlier) (value-from-earlier)))
  (test "definitions are evaluated in order" '(((a b) 3) ((a b) 3) ((a b) 3))
        (list (in-order) (in-order) (in-order)))
  (test "a procedure assigned after its definition" '((1 2 2) (1 2 2) (1 2 2))
        (list (assigned-procedure) (assigned-procedure) (assigned-procedure))))

;; ---------------------------------------------------------------------------
;; The same name defined in a body inside a body
;; ---------------------------------------------------------------------------

;; /**
;;  * A helper defined in a procedure's body and again, differently, in a
;;  * `let`'s body inside it, which the compiler places in the same function.
;;  * @param {number} n - The argument both are called with.
;;  * @returns {list} The inner helper's result, then the outer one's.
;;  */
(define (nested-helpers n)
  (define (step i) (* i 2))
  (define inner
    (let ()
      (define (step i) (+ i 100))
      (step n)))
  (list inner (step n)))

;; /**
;;  * A loop defined in a procedure's body and another of the same name in a
;;  * `let`'s body inside it, the outer one called after the inner one ends.
;;  * @param {number} n - How many turns each takes.
;;  * @returns {number} Ten for each of the inner loop's turns, one for each of
;;  *   the outer's.
;;  */
(define (nested-loops n)
  (define (loop i acc) (if (= i 0) acc (loop (- i 1) (+ acc 1))))
  (let ((inner (let ()
                 (define (loop i acc) (if (= i 0) acc (loop (- i 1) (+ acc 10))))
                 (loop n 0))))
    (+ inner (loop n 0))))

;; /**
;;  * A procedure defined in a body that returns the one of its name defined
;;  * in the body of the procedure it defines.
;;  * @returns {list} What each of the two answers.
;;  */
(define (nested-procedures)
  (define (make)
    (define (make) 'inner)
    make)
  (list ((make)) (make? make)))

;; /**
;;  * @param {*} x - Anything.
;;  * @returns {boolean} Whether it is a procedure.
;;  */
(define (make? x) (procedure? x))

(test-group "internal definitions: the same name in a body inside a body"
  (test "a helper defined again inside" '((105 10) (105 10) (105 10))
        (list (nested-helpers 5) (nested-helpers 5) (nested-helpers 5)))
  (test "a loop defined again inside" '(77 77 0)
        (list (nested-loops 7) (nested-loops 7) (nested-loops 0)))
  (test "a procedure defining one of its name" '((inner #t) (inner #t))
        (list (nested-procedures) (nested-procedures))))

;; ---------------------------------------------------------------------------
;; Macros, continuations, letrec*
;; ---------------------------------------------------------------------------

;; Defines two procedures, the second calling the first, in a `begin`.
(define-syntax define-pair
  (syntax-rules ()
    ((_ first second value)
     (begin (define (first) value)
            (define (second) (+ 1 (first)))))))

;; /**
;;  * Definitions a macro leaves in a `begin`, among others.
;;  * @returns {number}
;;  */
(define (from-a-macro)
  (define (outer) (q))
  (define-pair p q 40)
  (+ (outer) 1))

;; /**
;;  * A definition whose initializer is entered again by its continuation:
;;  * the definitions after it are evaluated again, and a procedure defined
;;  * after it sees the variable's latest value.
;;  * @returns {list}
;;  */
(define (entered-again)
  (define k #f)
  (define n 0)
  (define x (call-with-current-continuation (lambda (c) (set! k c) 0)))
  (define (get) x)
  (set! n (+ n 1))
  (if (< n 3) (k n) (list x (get) n)))

;; /**
;;  * An escape from a loop defined inside, by a continuation.
;;  * @param {list} items
;;  * @returns {*} The first negative number, or #f.
;;  */
(define (first-negative items)
  (call-with-current-continuation
   (lambda (return)
     (define (walk xs)
       (cond ((null? xs) #f)
             ((negative? (car xs)) (return (car xs)))
             (else (walk (cdr xs)))))
     (walk items))))

;; /**
;;  * `letrec*`: each init sees the bindings before it, and a procedure
;;  * among them those after it.
;;  * @returns {list}
;;  */
(define (letrec-star)
  (letrec* ((a 1)
            (f (lambda () (+ a b c)))
            (b (+ a 1))
            (c (* b 10)))
    (define d (f))
    (list a b c d)))

;; /**
;;  * `letrec*` binding a loop.
;;  * @param {number} n
;;  * @returns {number}
;;  */
(define (letrec-star-loop n)
  (letrec* ((loop (lambda (i acc) (if (= i n) acc (loop (+ i 1) (* acc 2))))))
    (loop 0 1)))

;; /**
;;  * letrec* binding a literal and a procedure that refers to it, with a loop
;;  * defined in its body, as benchmarks/modern/values_pipeline.scm is written.
;;  * @param {number} n - How many turns the loop takes.
;;  * @returns {number} What mixing each turn's number in leaves, modulo 255.
;;  */
(define (letrec-star-masked n)
  (letrec* ((mask 255)
            (mix (lambda (a b) (modulo (+ (* a 7) b) mask))))
    (define (loop i acc) (if (= i n) acc (loop (+ i 1) (mix acc i))))
    (loop 0 1)))

;; /**
;;  * A literal defined after a procedure that refers to it, and one a value
;;  * defined before it refers to: each is read once the body has run to it.
;;  * @returns {list} What each procedure answers.
;;  */
(define (literals-referred-to)
  (define (scaled x) (* x scale))
  (define scale 3)
  (define readers (list (lambda () offset)))
  (define offset 10)
  (list (scaled 2) ((car readers))))

(test-group "internal definitions: macros, continuations, letrec*"
  (test "definitions a macro leaves in a begin" '(42 42 42)
        (list (from-a-macro) (from-a-macro) (from-a-macro)))
  (test "a definition entered again by its continuation" '((2 2 3) (2 2 3) (2 2 3))
        (list (entered-again) (entered-again) (entered-again)))
  (test "an escape from a loop defined inside" '(-2 #f -2)
        (list (first-negative '(1 -2 3)) (first-negative '(1 2)) (first-negative '(-2))))
  (test "letrec* in order, a procedure seeing later bindings" '((1 2 20 23) (1 2 20 23) (1 2 20 23))
        (list (letrec-star) (letrec-star) (letrec-star)))
  (test "letrec* binding a loop" '(1024 1024 1)
        (list (letrec-star-loop 10) (letrec-star-loop 10) (letrec-star-loop 0)))
  (test "letrec* binding a literal a procedure refers to" '(241 241 202 1)
        (list (letrec-star-masked 100) (letrec-star-masked 100) (letrec-star-masked 10) (letrec-star-masked 0)))
  (test "literals defined after what refers to them" '((6 10) (6 10))
        (list (literals-referred-to) (literals-referred-to))))

;; ---------------------------------------------------------------------------
;; A body of definitions at the top level, as the canonical programs have
;; ---------------------------------------------------------------------------

(define run-rewrites #f)

;; A `let` at the top level holding procedures that call each other, a
;; variable they count in, and one assigned the procedure the rest is for,
;; as benchmarks/r7rs/src/sboyer.scm is written.
(let ()
  (define rewrites 0)
  (define (rewrite term)
    (set! rewrites (+ rewrites 1))
    (if (pair? term) (cons (car term) (rewrite-args (cdr term))) term))
  (define (rewrite-args args)
    (if (null? args) '() (cons (rewrite (car args)) (rewrite-args (cdr args)))))
  (set! run-rewrites
        (lambda (term)
          (set! rewrites 0)
          (let ((result (rewrite term)))
            (list result rewrites)))))

(test-group "internal definitions: a body at the top level"
  (test "procedures in a top-level let, calling each other" '(((f (g x) y) 4) ((f (g x) y) 4))
        (list (run-rewrites '(f (g x) y)) (run-rewrites '(f (g x) y)))))
