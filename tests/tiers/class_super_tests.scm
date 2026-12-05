;; class_super_tests.scm -- `define-class` hierarchies: which method a call
;; reaches, what a subclass constructs, and where a `super` call looks.
;;
;; A `super` call, `(super.m x)`, is resolved as JavaScript resolves
;; `super.m(x)`: from the class whose method or constructor body the call is
;; written in, by looking `m` up on the prototype that class's prototype
;; inherits from, and calling it with `this` as its receiver. So a method of a
;; middle class that calls `super` reaches the class above it, whichever
;; subclass's instance it runs on. A class's instance has its own class's
;; prototype, so a grandchild's own methods are the ones its instances answer
;; with, and its predicate and its ancestors' accept it.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). A method is a lambda the tier has no
;; name for, which it compiles once it has been called 200 times
;; (`unnamed-calls-before-compiling` in src/compiler/tier.scm), so each method
;; and constructor is called more often than that before it is tested.

(import (scheme base)
        (scheme-js interop))

;; /**
;;  * Calls a thunk 250 times, so that the tier compiles what it calls; what
;;  * the thunk raises is dropped, as the tests below report it.
;;  * @param {procedure} thunk - What to call.
;;  */
(define (warm-super-calls thunk)
  (do ((i 0 (+ i 1))) ((= i 250)) (guard (e (#t #f)) (thunk))))

;; /**
;;  * What a thunk returns, or the list `(raised <message or object>)` if it
;;  * raises, so that a test of a call that fails reports the failure rather
;;  * than stopping the file.
;;  * @param {procedure} thunk - The call.
;;  * @returns {*}
;;  */
(define (super-outcome thunk)
  (guard (e ((error-object? e) (list 'raised (error-object-message e)))
            (#t (list 'raised e)))
    (thunk)))

;; ---------------------------------------------------------------------------
;; Classes with no constructor clause: each one's constructor takes its own
;; fields and passes them on to its parent's.
;; ---------------------------------------------------------------------------

(define-class <Shape> Shape shape?
  (fields (name shape-name))
  (methods
    (who () '(shape))
    (label () (list 'shape this.name))))

(define-class <Square> <Shape> Square square?
  (fields (side square-side))
  (methods
    (who () (cons 'square (super.who)))
    (area () (* this.side this.side))))

(define-class <Cube> <Square> Cube cube?
  (fields (depth cube-depth))
  (methods
    (who () (cons 'cube (super.who)))))

;; A subclass that leaves `who` to its parent, whose `who` calls `super`.
(define-class <Tile> <Square> Tile tile?
  (fields (glaze tile-glaze))
  (methods))

(warm-super-calls (lambda () ((Square 3).who)))
(warm-super-calls (lambda () ((Cube 2).who)))
(warm-super-calls (lambda () ((Tile 2).who)))
(warm-super-calls (lambda () ((Cube 2).area)))
(warm-super-calls (lambda () ((Square 3).label)))

(test-group "super calls in classes with no constructor clause"
  (test "a subclass's super call reaches its parent's method"
        '(square shape) (super-outcome (lambda () ((Square 3).who))))
  (test "each level's super call reaches the level above"
        '(cube square shape) (super-outcome (lambda () ((Cube 2).who))))
  (test "a parent's method that calls super, run on a subclass's instance"
        '(square shape) (super-outcome (lambda () ((Tile 2).who))))
  (test "an inherited method reads the subclass's instance" 4 ((Cube 2).area))
  (test "an inherited method reads a field the parent's constructor set"
        '(shape 3) ((Square 3).label))
  (test "a grandchild's instance is each class's" '(#t #t #t)
        (let ((c (Cube 2))) (list (cube? c) (square? c) (shape? c)))))

;; ---------------------------------------------------------------------------
;; Classes with constructor clauses.
;; ---------------------------------------------------------------------------

(define-class <A> A a?
  (fields (x a-x))
  (constructor (x) (set! this.x x))
  (methods
    (who () '(a))
    (add (k) (+ this.x k))))

(define-class <B> <A> B b?
  (fields)
  (constructor (x) (super x))
  (methods
    (who () (cons 'b (super.who)))
    (add (k) (* 10 (super.add k)))))

(define-class <C> <B> C c?
  (fields (y c-y))
  (constructor (x y)
    (super x)
    (set! this.y y))
  (methods
    (who () (cons 'c (super.who)))
    (others () (list (super.who) (this.who)))
    (later () (lambda () (super.who)))))

;; A great-grandchild that defines no methods of its own.
(define-class <D> <C> D d?
  (fields)
  (constructor (x y) (super x y))
  (methods))

(warm-super-calls (lambda () (C 1 2)))
(warm-super-calls (lambda () ((B 1).who)))
(warm-super-calls (lambda () ((C 1 2).who)))
(warm-super-calls (lambda () ((C 1 2).add 2)))
(warm-super-calls (lambda () ((C 1 2).others)))
(warm-super-calls (lambda () (((C 1 2).later))))
(warm-super-calls (lambda () ((D 1 2).who)))

(test-group "a hierarchy of classes with constructor clauses"
  (test "a grandchild's own method is the one called"
        '(c b a) (super-outcome (lambda () ((C 1 2).who))))
  (test "a child's own method is the one called" '(b a) (super-outcome (lambda () ((B 1).who))))
  (test "a grandchild's instance is each class's" '(#t #t #t)
        (let ((c (C 1 2))) (list (c? c) (b? c) (a? c))))
  (test "and not a sibling's or a subclass's" '(#f #f)
        (let ((b (B 1))) (list (c? b) (d? b))))
  (test "each constructor sets its own fields" '(1 2)
        (let ((c (C 1 2))) (list (a-x c) (c-y c))))
  (test "an inherited method's super call reaches the class above the method's"
        30 (super-outcome (lambda () ((C 1 2).add 2))))
  (test "a super call and a call on this, from one method"
        '((b a) (c b a)) (super-outcome (lambda () ((C 1 2).others))))
  (test "a super call in a procedure a method made, called after the method returned"
        '(b a) (super-outcome (lambda () (((C 1 2).later)))))
  (test "a great-grandchild with no methods answers with its grandparent's"
        '(c b a) (super-outcome (lambda () ((D 1 2).who)))))

;; ---------------------------------------------------------------------------
;; The two kinds of class, each extending the other.
;; ---------------------------------------------------------------------------

;; No constructor clause, extending a class with one.
(define-class <M> <A> M m?
  (fields (z m-z))
  (methods
    (who () (cons 'm (super.who)))))

;; A constructor clause, extending a class with none.
(define-class <N> <M> N n?
  (fields)
  (constructor (z) (super z))
  (methods
    (who () (cons 'n (super.who)))))

(warm-super-calls (lambda () ((M 5).who)))
(warm-super-calls (lambda () ((N 5).who)))

(test-group "classes with and without constructor clauses, mixed"
  (test "no constructor clause under a class with one" '(m a) (super-outcome (lambda () ((M 5).who))))
  (test "a constructor clause under a class with none" '(n m a) (super-outcome (lambda () ((N 5).who))))
  (test "its instance is each class's" '(#t #t #t)
        (let ((n (N 5))) (list (n? n) (m? n) (a? n))))
  (test "the fields the constructors set" '(5 5)
        (let ((n (N 5))) (list (a-x n) (m-z n)))))

;; ---------------------------------------------------------------------------
;; A super call in a constructor body, and into a JavaScript class.
;; ---------------------------------------------------------------------------

(define-class <Greeter> <A> Greeter greeter?
  (fields (said greeter-said))
  (constructor (x)
    (super x)
    (set! this.said (super.who)))
  (methods
    (who () '(greeter))))

;; A JavaScript class whose methods say what JavaScript received.
(define JsDoubler
  (js-eval "(class { constructor(n) { this.n = n; }
                     twice(k) { return 2 * k; }
                     kind(x) { return typeof x; }
                     same(x) { return x; } })"))

(define-class <OnJs> JsDoubler OnJs on-js?
  (fields)
  (constructor (n) (super n))
  (methods
    (twice (k) (+ 1 (super.twice k)))
    (kind (x) (super.kind x))
    (same (x) (super.same x))))

(define-class <OnJsPlain> JsDoubler OnJsPlain on-js-plain?
  (fields (n on-js-plain-n))
  (methods
    (twice (k) (+ 2 (super.twice k)))))

(warm-super-calls (lambda () (Greeter 1)))
(warm-super-calls (lambda () ((OnJs 1).twice 3)))
(warm-super-calls (lambda () ((OnJs 1).kind 2.0)))
(warm-super-calls (lambda () ((OnJs 1).same 3)))
(warm-super-calls (lambda () ((OnJsPlain 1).twice 3)))

(test-group "super calls from a constructor body, and into a JavaScript class"
  (test "a constructor body's super call reaches the parent's method, not the class's own"
        '(a) (super-outcome (lambda () (greeter-said (Greeter 1)))))
  (test "a JavaScript parent's method, under a constructor clause"
        7 (super-outcome (lambda () ((OnJs 1).twice 3))))
  (test "a JavaScript parent's method, with no constructor clause"
        8 (super-outcome (lambda () ((OnJsPlain 1).twice 3))))
  ;; A JavaScript method gets JavaScript values and its result is made a
  ;; Scheme value, as through `js-invoke`.
  (test "a JavaScript parent's method gets a flonum as a JavaScript number"
        "number" (super-outcome (lambda () ((OnJs 1).kind 2.0))))
  (test "a JavaScript parent's method gets a string as a JavaScript string"
        "string" (super-outcome (lambda () ((OnJs 1).kind "s"))))
  (test "a JavaScript parent's result is made a Scheme value" 'tag
        (super-outcome (lambda () ((OnJs 1).same (js-opaque 'tag))))))

(define prototype-of (js-eval "(c) => c.prototype"))
(define compiled? (js-eval "(procedure) => procedure.$compiled === true"))

(test-group "the methods the tier compiled"
  (test "compiled in the run with the tier, and only there"
        *tier-attached*
        (and (compiled? (js-ref (prototype-of Square) "who"))
             (compiled? (js-ref (prototype-of C) "who"))
             (compiled? (js-ref (prototype-of B) "add")))))
