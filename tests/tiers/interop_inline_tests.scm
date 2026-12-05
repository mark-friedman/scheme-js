;; interop_inline_tests.scm -- reading, writing and calling JavaScript objects
;; by names written in the code, in either tier.
;;
;; Compiled, `(js-ref o "p")`, `(js-set! o "p" v)`, `(js-invoke o "m" ...)`,
;; `(js-obj 'k v ...)`, `(js-new C ...)`, `js-typeof`, `js-null?` and
;; `js-undefined?` are expanded inline ("JavaScript objects" in
;; src/compiler/inline.scm), each doing what its primitive does: the same
;; conversions, the same errors, the same answers. The file runs twice,
;; interpreted and with the tier attached (tests/run_tiered_scheme_tests_lib.js),
;; each procedure called twice before it is tested, since the tier compiles a
;; procedure on its second call.

(import (scheme base)
        (scheme-js interop))

;; /**
;;  * Whether evaluating a thunk raises.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {boolean}
;;  */
(define (raises? thunk)
  (guard (e (#t #t)) (thunk) #f))

(define js-thing
  (js-eval "({n: 7, f: 0.5, s: 'seven', 'data-id': 'd1', fn: (x) => x + 1,
             none() { return 1; },
             one(a) { return typeof a; },
             two(a, b) { return a + b; },
             three(a, b, c) { return [a, b, c].join(','); },
             four(a, b, c, d) { return a + b + c + d; },
             five(a, b, c, d, e) { return a + b + c + d + e; },
             six(a, b, c, d, e, f) { return a + b + c + d + e + f; },
             count() { return arguments.length; },
             mutate(v) { v[0] = 99; return v[0]; },
             self() { return this; },
             notAFunction: 3})"))

(define Point (js-eval "(class Point { constructor(x, y) { this.x = x; this.y = y; this.args = arguments.length; } })"))

(define (read-n o) (js-ref o "n"))
(define (read-f o) (js-ref o "f"))
(define (read-s o) (js-ref o "s"))
(define (read-data-id o) (js-ref o "data-id"))
(define (read-fn o) (js-ref o "fn"))
(define (read-missing o) (js-ref o "missing"))
(define (read-p o) (js-ref o "p"))
(define (write-p! o v) (js-set! o "p" v))
(define (write-data-p! o v) (js-set! o "data-p" v))
(define (read-data-p o) (js-ref o "data-p"))
(define (call-none o) (js-invoke o "none"))
(define (call-one o a) (js-invoke o "one" a))
(define (call-two o a b) (js-invoke o "two" a b))
(define (call-three o a b c) (js-invoke o "three" a b c))
(define (call-four o) (js-invoke o "four" 1 2 3 4))
(define (call-five o) (js-invoke o "five" 1 2 3 4 5))
(define (call-six o) (js-invoke o "six" 1 2 3 4 5 6))
(define (call-count-two o) (js-invoke o "count" 1 2))
(define (call-mutate o v) (js-invoke o "mutate" v))
(define (call-self o) (js-invoke o "self"))
(define (call-not-a-function o) (js-invoke o "notAFunction"))
(define (call-twice o x) (js-invoke o "twice" x))
(define (call-receiver o) (js-invoke o "receiver"))
(define (make-literal x s) (js-obj 'n x 'label s "data-k" 3))
(define (make-empty) (js-obj))
(define (make-duplicate) (js-obj 'a 1 'a 2))
(define (make-proto x) (js-obj "__proto__" x))
(define (make-point x y) (js-new Point x y))
(define (make-point-none) (js-new Point))
(define (construct c) (js-new c 1))
(define (type-of x) (js-typeof x))
(define (null-of? x) (js-null? x))
(define (undefined-of? x) (js-undefined? x))

;; Each procedure called twice, so that the tier compiles it.
(define warm-object (js-eval "({n: 1, p: 1, 'data-p': 1})"))
(define (warm thunk) (thunk) (thunk))
(warm (lambda () (read-n js-thing)))
(warm (lambda () (read-f js-thing)))
(warm (lambda () (read-s js-thing)))
(warm (lambda () (read-data-id js-thing)))
(warm (lambda () (read-fn js-thing)))
(warm (lambda () (read-missing js-thing)))
(warm (lambda () (read-p warm-object)))
(warm (lambda () (write-p! warm-object 1)))
(warm (lambda () (write-data-p! warm-object 1)))
(warm (lambda () (read-data-p warm-object)))
(warm (lambda () (call-none js-thing)))
(warm (lambda () (call-one js-thing 1)))
(warm (lambda () (call-two js-thing 1 2)))
(warm (lambda () (call-three js-thing 1 2 3)))
(warm (lambda () (call-four js-thing)))
(warm (lambda () (call-five js-thing)))
(warm (lambda () (call-six js-thing)))
(warm (lambda () (call-count-two js-thing)))
(warm (lambda () (call-mutate js-thing (vector 1))))
(warm (lambda () (call-self js-thing)))
(warm (lambda () (make-literal 1 "a")))
(warm (lambda () (make-empty)))
(warm (lambda () (make-duplicate)))
(warm (lambda () (make-proto 1)))
(warm (lambda () (make-point 1 2)))
(warm (lambda () (make-point-none)))
(warm (lambda () (construct Point)))
(warm (lambda () (type-of 1)))
(warm (lambda () (null-of? 1)))
(warm (lambda () (undefined-of? 1)))

(test-group "inline js-ref"
  (test "an integer JavaScript wrote reads exact" #t (exact? (read-n js-thing)))
  (test "a fraction reads as itself" 0.5 (read-f js-thing))
  (test "a string reads as a string" "seven" (read-s js-thing))
  (test "a name that is no identifier" "d1" (read-data-id js-thing))
  (test "a JavaScript function reads as a procedure" 3 ((read-fn js-thing) 2))
  (test "a missing property is undefined" #t (js-undefined? (read-missing js-thing)))
  (test "false is an object a property is read of" #t (js-undefined? (read-n #f)))
  (test "a string is an object a property is read of" 5 (js-ref "abcde" "length"))
  (test "the empty list is no object" #t (raises? (lambda () (read-n '()))))
  (test "undefined is no object" #t (raises? (lambda () (read-n js-undefined))))
  (test "a wrapped value comes back itself"
        "text"
        (let ((o (js-obj)) (s (string-copy "text")))
          (js-set! o "p" (js-opaque s))
          (read-p o))))

(test-group "inline js-set!"
  (test "an inexact integer stored reads back inexact"
        '(#t 2.)
        (let ((o (js-obj)))
          (write-p! o 2.)
          (list (inexact? (read-p o)) (read-p o))))
  (test "an exact integer stored over it reads back exact"
        '(#t 2)
        (let ((o (js-obj)))
          (write-p! o 2.)
          (write-p! o 2)
          (list (exact? (read-p o)) (read-p o))))
  (test "a string stored crosses as its characters"
        "string"
        (let ((o (js-obj)) (s (string-copy "abc")))
          (write-p! o s)
          (string-set! s 0 #\z)
          (js-typeof (js-ref o "p"))))
  (test "a string stored keeps the characters it had"
        "abc"
        (let ((o (js-obj)) (s (string-copy "abc")))
          (write-p! o s)
          (string-set! s 0 #\z)
          (read-p o)))
  (test "a name that is no identifier"
        '(#t 4.)
        (let ((o (js-obj)))
          (write-data-p! o 4.)
          (list (inexact? (read-data-p o)) (read-data-p o))))
  (test "storing on the empty list raises" #t (raises? (lambda () (write-p! '() 1))))
  (test "a procedure stored is a function JavaScript can call"
        11
        (let ((o (js-obj)))
          (write-p! o (lambda (x) (+ x 1)))
          ((js-eval "(o) => o.p(10)") o))))

(test-group "inline js-invoke"
  (test "no arguments" 1 (call-none js-thing))
  (test "an exact integer passed is a number" "number" (call-one js-thing 5))
  (test "a string passed is a string" "string" (call-one js-thing (string-copy "x")))
  (test "a character passed is a string" "string" (call-one js-thing #\x))
  (test "an inexact integer passed is a number" "number" (call-one js-thing 2.))
  (test "two arguments, the result exact" '(#t 7) (let ((r (call-two js-thing 3 4))) (list (exact? r) r)))
  (test "three arguments" "1,b,#t" (call-three js-thing 1 "b" (js-eval "'#t'")))
  (test "four arguments" 10 (call-four js-thing))
  (test "five arguments" 15 (call-five js-thing))
  (test "six arguments, through the primitive" 21 (call-six js-thing))
  (test "JavaScript sees as many arguments as were passed" 2 (call-count-two js-thing))
  (test "a vector passed is a copy"
        '(99 #(1 2 3))
        (let ((v (vector 1 2 3)))
          (list (call-mutate js-thing v) v)))
  (test "a vector holding a string passed is a copy"
        '(99 #("a" 2))
        (let ((v (vector (string-copy "a") 2)))
          (list (call-mutate js-thing v) v)))
  (test "the receiver is the object" #t (eq? (call-self js-thing) js-thing))
  (test "a property that is no function raises" #t (raises? (lambda () (call-not-a-function js-thing))))
  (test "a missing method raises" #t (raises? (lambda () (js-invoke js-thing "missing"))))
  (test "the empty list has no methods" #t (raises? (lambda () (call-none '()))))
  (test "a Scheme procedure as a method gets Scheme values"
        '(#t 4.)
        (let ((o (js-obj)))
          (js-set! o "twice" (lambda (x) (* 2 x)))
          (call-twice o 2.)
          (let ((r (call-twice o 2.)))
            (list (inexact? r) r))))
  (test "a Scheme procedure as a method sees the receiver"
        #t
        (let ((o (js-obj)))
          (js-set! o "receiver" (lambda () this))
          (call-receiver o)
          (eq? (call-receiver o) o))))

(test-group "inline js-obj"
  (test "symbol and string keys"
        '(1 "a" 3)
        (let ((o (make-literal 1 "a")))
          (list (js-ref o "n") (js-ref o "label") (js-ref o "data-k"))))
  (test "a mutable string value crosses as a string"
        "string"
        (js-typeof (js-ref (make-literal 1 (string-copy "a")) "label")))
  (test "an inexact integer value crosses as a number"
        "number"
        (js-typeof (js-ref (make-literal 2. "a") "n")))
  (test "the keys in the order written"
        "n,label,data-k"
        (js-invoke (js-invoke (js-eval "Object") "keys" (make-literal 1 "a")) "join" ","))
  (test "an empty literal is an object" "object" (js-typeof (make-empty)))
  (test "a key written twice keeps the last value" 2 (js-ref (make-duplicate) "a"))
  (test "a key __proto__ is assigned as the primitive assigns it"
        7
        (js-ref (make-proto (js-eval "({inherited: 7})")) "inherited")))

(test-group "inline js-new"
  (test "arguments converted" '(1 2 2) (let ((p (make-point 1 2))) (list (js-ref p "x") (js-ref p "y") (js-ref p "args"))))
  (test "a mutable string argument is a string"
        "string"
        (js-typeof (js-ref (make-point (string-copy "s") 0) "x")))
  (test "no arguments" 0 (js-ref (make-point-none) "args"))
  (test "no constructor raises" #t (raises? (lambda () (construct 5))))
  (test "a built-in constructor" "1" (js-invoke (construct (js-eval "Number")) "toString")))

(test-group "inline js-typeof, js-null?, js-undefined?"
  (test "types"
        '("number" "string" "string" "boolean" "object" "function" "undefined" "object")
        (list (type-of 1) (type-of "s") (type-of (string-copy "s")) (type-of #t)
              (type-of (js-obj)) (type-of car) (type-of js-undefined) (type-of '())))
  (test "null" '(#t #t #f #f) (list (null-of? js-null) (null-of? '()) (null-of? js-undefined) (null-of? #f)))
  (test "undefined" '(#t #f #f) (list (undefined-of? js-undefined) (undefined-of? js-null) (undefined-of? #f))))
