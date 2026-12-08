;; local_frame_tests.scm -- procedures' variables, read and assigned, in either
;; tier.
;;
;; The interpreter keeps a procedure call's variables, and a `letrec`'s, in a
;; frame of slots: its parameters, then the names its body defines, each read
;; at a depth and slot the assembler works out. These hold what that must
;; keep: variables of frames one, two and three out; a body's definitions,
;; nested in a `begin` or in a named `let`'s body; a `letrec`'s body that
;; defines; a rest parameter beside definitions; a variable assigned by a
;; closure while its frame's procedure, or another closure, reads it; a local
;; holding the procedure applied; and a call whose operand a continuation
;; returns to again, which must make a second frame rather than change the
;; first.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). Each procedure is called several
;; times in a test, since the tier compiles a procedure on its second call.

(import (scheme base))

;; ---------------------------------------------------------------------------
;; Depths
;; ---------------------------------------------------------------------------

;; /**
;;  * A procedure of a procedure of `c`, listing all three variables.
;;  * @param {*} a
;;  * @returns {procedure}
;;  */
(define (three-deep a)
  (lambda (b) (lambda (c) (list a b c))))

;; /**
;;  * Which of three flags, from frames out, is false first.
;;  * @param {boolean} a
;;  * @returns {procedure}
;;  */
(define (tested-deep a)
  (lambda (b) (lambda (c) (if a (if b (if c 'all 'no-c) 'no-b) 'no-a))))

;; /**
;;  * A parameter and an inner one of the same written name.
;;  * @param {number} x
;;  * @returns {list}
;;  */
(define (same-name x)
  (list x ((lambda (x) (* x 10)) (+ x 1)) x))

(test-group "variables of frames out"
  (test "three frames" '(1 2 3) (((three-deep 1) 2) 3))
  (test "three frames again" '(a b c) (((three-deep 'a) 'b) 'c))
  (test "three frames a third time" '(x y z) (((three-deep 'x) 'y) 'z))
  (test "tested, all true" 'all (((tested-deep #t) #t) #t))
  (test "tested, the outermost false" 'no-a (((tested-deep #f) #t) #t))
  (test "tested, the middle false" 'no-b (((tested-deep #t) #f) #t))
  (test "tested, the innermost false" 'no-c (((tested-deep #t) #t) #f))
  (test "an inner parameter of the same name" '(1 20 1) (same-name 1))
  (test "again" '(5 60 5) (same-name 5)))

;; ---------------------------------------------------------------------------
;; Definitions
;; ---------------------------------------------------------------------------

;; /**
;;  * Definitions a `begin` holds, read after it.
;;  * @param {number} k
;;  * @returns {number}
;;  */
(define (begin-definitions k)
  (begin (define a k) (define b (* k 2)))
  (+ a b))

;; /**
;;  * The numbers below n, by a named `let` whose body defines.
;;  * @param {number} n
;;  * @returns {list}
;;  */
(define (loop-defining n)
  (let loop ((i 0) (acc '()))
    (define next (+ i 1))
    (if (= i n) (reverse acc) (loop next (cons i acc)))))

;; /**
;;  * Parity by a `letrec` whose body defines what it tests.
;;  * @param {number} n
;;  * @returns {list}
;;  */
(define (letrec-defining n)
  (letrec ((ev? (lambda (k) (if (= k 0) #t (od? (- k 1)))))
           (od? (lambda (k) (if (= k 0) #f (ev? (- k 1))))))
    (define m (+ n 1))
    (list (ev? n) (od? n) (ev? m))))

(define frame-probe 'outer)

;; /**
;;  * A variable read by a `let`'s initializer, outside the body that defines
;;  * the same name, and inside it.
;;  * @returns {list}
;;  */
(define (defined-inside)
  (let ((early frame-probe))
    (define frame-probe 'inner)
    (list early frame-probe)))

;; /**
;;  * The first argument, the rest of them and how many there are, with a
;;  * definition beside the rest parameter.
;;  * @param {*} a
;;  * @param {...*} more
;;  * @returns {list}
;;  */
(define (rest-and-definition a . more)
  (define n (length more))
  (list a more n))

(test-group "definitions"
  (test "in a begin" 3 (begin-definitions 1))
  (test "in a begin, again" 6 (begin-definitions 2))
  (test "in a named let's body" '(0 1 2) (loop-defining 3))
  (test "in a named let's body, again" '(0 1 2 3 4) (loop-defining 5))
  (test "in a letrec's body" '(#t #f #f) (letrec-defining 4))
  (test "in a letrec's body, again" '(#f #t #t) (letrec-defining 3))
  (test "outside and inside the body that defines" '(outer inner) (defined-inside))
  (test "again" '(outer inner) (defined-inside))
  (test "the global unchanged" 'outer frame-probe)
  (test "a rest parameter, none" '(1 () 0) (rest-and-definition 1))
  (test "a rest parameter, one" '(1 (2) 1) (rest-and-definition 1 2))
  (test "a rest parameter, three" '(1 (2 3 4) 3) (rest-and-definition 1 2 3 4)))

;; ---------------------------------------------------------------------------
;; Assignment
;; ---------------------------------------------------------------------------

;; /**
;;  * A counter: a procedure that adds one to its own count and answers it.
;;  * @param {number} start
;;  * @returns {procedure}
;;  */
(define (make-counter start)
  (lambda () (set! start (+ start 1)) start))

;; /**
;;  * A definition assigned by a procedure defined beside it, read after.
;;  * @param {number} k
;;  * @returns {number}
;;  */
(define (bumped k)
  (define x k)
  (define (bump!) (set! x (+ x 1)))
  (bump!)
  (bump!)
  x)

;; /**
;;  * A getter and a setter over one parameter.
;;  * @param {*} v
;;  * @returns {list}
;;  */
(define (cell v)
  (list (lambda () v) (lambda (new) (set! v new))))

(test-group "assignment"
  (let ((one (make-counter 0))
        (two (make-counter 10)))
    (one)
    (one)
    (two)
    (test "each counter its own" '(3 12) (list (one) (two))))
  (let ((three (make-counter 100)))
    (test "a counter made later" 101 (three)))
  (test "a definition assigned" 3 (bumped 1))
  (test "a definition assigned, again" 12 (bumped 10))
  (let ((c (cell 'a)))
    ((cadr c) 'b)
    (test "a parameter assigned by one closure, read by another" 'b ((car c))))
  (let ((c (cell 1)))
    ((cadr c) 2)
    ((cadr c) 3)
    (test "again" 3 ((car c)))))

;; ---------------------------------------------------------------------------
;; A local applied
;; ---------------------------------------------------------------------------

;; /**
;;  * A procedure applied, as a parameter holds it.
;;  * @param {procedure} op
;;  * @returns {*}
;;  */
(define (apply-local op)
  (op 3 4))

(test-group "a local applied"
  (test "a primitive" 7 (apply-local +))
  (test "another" '(3 4) (apply-local list))
  (test "a closure" 12 (apply-local (lambda (a b) (* a b))))
  (test "a primitive again" -1 (apply-local -)))

;; ---------------------------------------------------------------------------
;; An operand returned to
;; ---------------------------------------------------------------------------

;; /**
;;  * A procedure answering its two arguments.
;;  * @param {*} a
;;  * @param {*} b
;;  * @returns {procedure}
;;  */
(define (pair-thunk a b)
  (lambda () (list a b)))

;; /**
;;  * The same, through a definition of the frame's.
;;  * @param {*} a
;;  * @param {*} b
;;  * @returns {procedure}
;;  */
(define (pair-thunk-defined a b)
  (define both (list a b))
  (lambda () both))

;; /**
;;  * Calls `make` with an operand a continuation returns to a second time,
;;  * and answers what each call's procedure answers, the latest first.
;;  * @param {procedure} make - `pair-thunk` or `pair-thunk-defined`.
;;  * @returns {list}
;;  */
(define (operand-returned-to make)
  (let ((k #f) (made '()))
    (let ((t (make (call/cc (lambda (c) (set! k c) 1)) 'b)))
      (set! made (cons t made))
      (if (= (length made) 1)
          (k 2)
          (map (lambda (t) (t)) made)))))

(test-group "an operand returned to"
  (test "each call its own frame" '((2 b) (1 b)) (operand-returned-to pair-thunk))
  (test "again" '((2 b) (1 b)) (operand-returned-to pair-thunk))
  (test "with a definition" '((2 b) (1 b)) (operand-returned-to pair-thunk-defined))
  (test "with a definition, again" '((2 b) (1 b)) (operand-returned-to pair-thunk-defined)))
