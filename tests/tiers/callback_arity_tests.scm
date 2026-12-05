;; callback_arity_tests.scm -- JavaScript calling Scheme procedures of no,
;; one, two and three parameters, with as many arguments as they take, fewer
;; and more, in either tier.
;;
;; JavaScript calls a function with what it has -- `Array.prototype.map` its
;; callback with an element, an index and the array, an event target its
;; listener with the event -- so a Scheme procedure JavaScript calls takes the
;; arguments it has parameters for, as a JavaScript function would: those
;; beyond them are dropped, and a parameter given none is undefined. A
;; procedure of up to three parameters and no rest parameter faces JavaScript
;; as a function of that many parameters (`createCompiledProcedure` and
;; `createClosure` in src/core/interpreter/values.js); one of more, or with a
;; rest parameter, takes its arguments as an array and fits them. Either way
;; each argument is converted into Scheme, and the receiver JavaScript calls
;; it on is `this`.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). Each procedure is called twice from
;; Scheme before JavaScript is given it, since the tier compiles a procedure on
;; its second call, and the callbacks made nested in a procedure are made by
;; it once it is compiled.

(import (scheme base)
        (scheme-js interop))

;; /**
;;  * What a value is, as these tests tell them apart.
;;  * @param {*} x - A value a procedure was given.
;;  * @returns {string}
;;  */
(define (kind x)
  (cond ((js-undefined? x) "undefined")
        ((exact-integer? x) "exact")
        ((and (number? x) (inexact? x)) "inexact")
        ((string? x) "string")
        ((procedure? x) "procedure")
        ((vector? x) "vector")
        (else "other")))

;; /**
;;  * The kinds of some values, joined by commas.
;;  * @param {...*} xs - The values.
;;  * @returns {string}
;;  */
(define (kinds . xs)
  (if (null? xs)
      ""
      (let loop ((xs (cdr xs)) (text (kind (car xs))))
        (if (null? xs) text (loop (cdr xs) (string-append text "," (kind (car xs))))))))

(define (none) "none")
(define (unary a) (kinds a))
(define (binary a b) (kinds a b))
(define (ternary a b c) (kinds a b c))
(define (quaternary a b c d) (kinds a b c d))
(define (unary-rest a . more) (string-append (kinds a) "+" (number->string (length more))))
(define (receiver) this)

;; /**
;;  * Callbacks made nested in a procedure, as a page makes its handlers: once
;;  * the procedure is compiled, each is a procedure compiled code makes, which
;;  * faces JavaScript through a function made as it first crosses
;;  * (`facingFunction` in values.js).
;;  * @param {string} tag - What each callback starts its answer with.
;;  * @returns {list} Callbacks of no to three parameters, and one with a rest
;;  *   parameter.
;;  */
(define (make-callbacks tag)
  (list (lambda () tag)
        (lambda (a) (string-append tag (kinds a)))
        (lambda (a b) (string-append tag (kinds a b)))
        (lambda (a b c) (string-append tag (kinds a b c)))
        (lambda (a . more) (string-append tag (kinds a) "+" (number->string (length more))))))

(define (warm thunk) (thunk) (thunk))
(warm (lambda () (none)))
(warm (lambda () (unary 1)))
(warm (lambda () (binary 1 2)))
(warm (lambda () (ternary 1 2 3)))
(warm (lambda () (quaternary 1 2 3 4)))
(warm (lambda () (unary-rest 1 2)))
(warm (lambda () (make-callbacks "w")))

(define callbacks (make-callbacks "n:"))
(define nested-none (list-ref callbacks 0))
(define nested-unary (list-ref callbacks 1))
(define nested-binary (list-ref callbacks 2))
(define nested-ternary (list-ref callbacks 3))
(define nested-rest (list-ref callbacks 4))

;; JavaScript callers, each passing what it is written to pass.
(define call-with-none (js-eval "(f) => f()"))
(define call-with-one (js-eval "(f) => f(1)"))
(define call-with-two (js-eval "(f) => f(1, 'b')"))
(define call-with-three (js-eval "(f) => f(1, 'b', 2.5)"))
(define call-with-four (js-eval "(f) => f(1, 'b', 2.5, [1])"))
(define call-with-five (js-eval "(f) => f(1, 2, 3, 4, 5)"))
(define call-with-function (js-eval "(f) => f((x) => x)"))
(define map-over-two (js-eval "(f) => [10, 20].map(f).join(';')"))
(define call-as-method (js-eval "(f) => { const o = {m: f, tag: 'o'}; return o.m() === o; }"))
(define call-many-times (js-eval "(f) => { let s = ''; for (let i = 0; i < 3; i++) s = f(i); return s; }"))

(test-group "top-level procedures of no to three parameters"
  (test "no parameters, none passed" "none" (call-with-none none))
  (test "no parameters, three passed" "none" (call-with-three none))
  (test "one parameter, one passed" "exact" (call-with-one unary))
  (test "one parameter, none passed" "undefined" (call-with-none unary))
  (test "one parameter, three passed" "exact" (call-with-three unary))
  (test "two parameters, two passed" "exact,string" (call-with-two binary))
  (test "two parameters, one passed" "exact,undefined" (call-with-one binary))
  (test "two parameters, four passed" "exact,string" (call-with-four binary))
  (test "three parameters, three passed" "exact,string,inexact" (call-with-three ternary))
  (test "three parameters, two passed" "exact,string,undefined" (call-with-two ternary))
  (test "three parameters, four passed" "exact,string,inexact" (call-with-four ternary))
  (test "four parameters, four passed" "exact,string,inexact,vector" (call-with-four quaternary))
  (test "four parameters, two passed" "exact,string,undefined,undefined" (call-with-two quaternary))
  (test "a JavaScript function passed arrives as a procedure" "procedure" (call-with-function unary))
  (test "Array.prototype.map's index and array are dropped" "exact;exact" (map-over-two unary))
  (test "Array.prototype.map's index reaches a second parameter" "exact,exact;exact,exact" (map-over-two binary))
  (test "called repeatedly" "exact" (call-many-times unary))
  (test "called as a method, the receiver is this" #t (call-as-method receiver)))

(test-group "top-level procedures with a rest parameter"
  (test "the rest gathered" "exact+4" (call-with-five unary-rest))
  (test "none for the rest" "exact+0" (call-with-one unary-rest))
  (test "none at all" "undefined+0" (call-with-none unary-rest)))

(test-group "callbacks made nested in a procedure"
  (test "no parameters, three passed" "n:" (call-with-three nested-none))
  (test "one parameter, none passed" "n:undefined" (call-with-none nested-unary))
  (test "one parameter, three passed" "n:exact" (call-with-three nested-unary))
  (test "two parameters, one passed" "n:exact,undefined" (call-with-one nested-binary))
  (test "two parameters, four passed" "n:exact,string" (call-with-four nested-binary))
  (test "three parameters, three passed" "n:exact,string,inexact" (call-with-three nested-ternary))
  (test "three parameters, one passed" "n:exact,undefined,undefined" (call-with-one nested-ternary))
  (test "Array.prototype.map's index reaches a second parameter"
        "n:exact,exact;n:exact,exact" (map-over-two nested-binary))
  (test "a rest parameter" "n:exact+4" (call-with-five nested-rest))
  (test "handed to JavaScript and back, the same procedure"
        #t (eq? nested-binary ((js-eval "(f) => f") nested-binary))))

;; /**
;;  * The `length` JavaScript reads of a function, as some JavaScript does to
;;  * decide how to call it.
;;  * @param {procedure} f - The procedure.
;;  * @returns {integer}
;;  */
(define length-of (js-eval "(f) => f.length"))

(test-group "the length JavaScript reads"
  (test "up to three parameters, that many"
        '(0 1 2 3)
        (map length-of (list none unary binary ternary)))
  (test "made nested, up to three parameters, that many"
        '(0 1 2 3)
        (map length-of (list nested-none nested-unary nested-binary nested-ternary)))
  (test "four parameters, or a rest parameter, none"
        '(0 0 0)
        (map length-of (list quaternary unary-rest nested-rest))))
