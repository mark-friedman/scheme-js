;; control_values_tests.scm -- the control primitives reached as values by
;; compiled code, in either tier.
;;
;; Five primitives answer a call with an expression for the interpreter to
;; evaluate rather than a value: `call/cc` (and `call-with-current-continuation`),
;; `dynamic-wind`, `call-with-values`, `with-exception-handler` and `eval`
;; (src/core/primitives/control.js, exception.js). A procedure that names one is
;; left interpreted, but one reached as a value -- given to `map`, which the
;; shipped libraries' table has compiled, or applied by a procedure the tier
;; compiled -- is called by compiled code all the same, which used to fail with
;; a JavaScript `TypeError`: compiled code runs a pending call by calling its
;; procedure, and an expression is none. These check that each gives the
;; interpreter's answers called so, escapes and re-entries included.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), with the shipped libraries restored
;; from their tables, so `map` and `vector-map` are compiled in both.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * Applies a procedure to arguments: compiled by the tier once called twice,
;;  * so that its call is compiled code's.
;;  * @param {procedure} f - The procedure.
;;  * @param {...*} args - Its arguments.
;;  * @returns {*} What it returns.
;;  */
(define (apply-to f . args) (apply f args))
(apply-to + 1 2)
(apply-to + 1 2)

;; /**
;;  * Re-enters, twice, a continuation `call/cc` took inside `map`, after `map`
;;  * returned: the continuation holds `map`'s compiled frames.
;;  * @returns {list} What `map` returned the last time, and how many times.
;;  */
(define (reenter-mapped-capture)
  (let ((k #f) (n 0))
    (let ((r (map call/cc (list (lambda (c) (set! k c) 0)))))
      (set! n (+ n 1))
      (if (< n 3) (k n) (list r n)))))

;; /**
;;  * Escapes, through `dynamic-wind` given to `map`, from its thunk.
;;  * @returns {list} The value escaped with, and the winds' log.
;;  */
(define (escape-through-mapped-wind)
  (let ((log '()))
    (let ((r (call/cc
              (lambda (out)
                (map dynamic-wind
                     (list (lambda () (set! log (cons 'before log))))
                     (list (lambda () (out 'escaped)))
                     (list (lambda () (set! log (cons 'after log)))))))))
      (list r (reverse log)))))

;; /**
;;  * Calls a thunk under `dynamic-wind` applied by a compiled procedure.
;;  * @returns {list} The thunk's value, and the winds' log.
;;  */
(define (applied-wind)
  (let ((log '()))
    (let ((r (apply-to dynamic-wind
                       (lambda () (set! log (cons 'in log)))
                       (lambda () 'x)
                       (lambda () (set! log (cons 'out log))))))
      (list r (reverse log)))))

(test-group "The control primitives called by compiled code"
  (test "setup: map and vector-map are compiled" '(#t #t) (list (compiled? map) (compiled? vector-map)))
  (test "setup: the applying procedure is compiled under the tier" *tier-attached* (compiled? apply-to))
  (test "call/cc given to map, escaping and not" '(1 2) (map call/cc (list (lambda (k) (k 1)) (lambda (k) 2))))
  (test "call-with-current-continuation given to map" '(3)
        (map call-with-current-continuation (list (lambda (k) (k 3)))))
  (test "call/cc given to vector-map" #(4) (vector-map call/cc (vector (lambda (k) (k 4)))))
  (test "a continuation call/cc took inside map, re-entered after map returned"
        '((2) 3) (reenter-mapped-capture))
  (test "dynamic-wind given to map" '(x)
        (map dynamic-wind (list (lambda () #f)) (list (lambda () 'x)) (list (lambda () #f))))
  (test "an escape from dynamic-wind's thunk, given to map, runs its after-thunk"
        '(escaped (before after)) (escape-through-mapped-wind))
  (test "call-with-values given to map" '((1 2))
        (map call-with-values (list (lambda () (values 1 2))) (list list)))
  (test "with-exception-handler given to map, under a continuable raise" '(43)
        (map with-exception-handler
             (list (lambda (e) 42))
             (list (lambda () (+ 1 (raise-continuable 'oops))))))
  (test "and its handler escaping" '(handled boom)
        (call/cc
         (lambda (k)
           (map with-exception-handler
                (list (lambda (e) (k (list 'handled e))))
                (list (lambda () (raise 'boom)))))))
  (test "and its handler raising, to a guard outside" '(caught (wrapped boom))
        (guard (e (#t (list 'caught e)))
          (map with-exception-handler
               (list (lambda (e) (raise (list 'wrapped e))))
               (list (lambda () (raise 'boom))))))
  (test "eval given to map" '(42)
        (map eval (list '(* 6 7)) (list (environment '(scheme base)))))
  (test "call/cc applied by a procedure compiled under the tier" 7
        (apply-to call/cc (lambda (k) (k 7))))
  (test "dynamic-wind applied so" '(x (in out)) (applied-wind)))
