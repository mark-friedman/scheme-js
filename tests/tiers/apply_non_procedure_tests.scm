;; apply_non_procedure_tests.scm -- `apply` of what is not a procedure, in
;; either tier.
;;
;; R7RS 6.10: `apply` calls its first argument, which must be a procedure.
;; What is not one is reported as an application of it is, by `apply` as by a
;; call written out: "application: not a procedure: number", with the value as
;; its irritant. `apply` answers with a pending call for its caller to make
;; (src/core/primitives/apply.js), and compiled code makes a pending call by
;; calling its callee, or, for a callee that is not a function, by evaluating
;; it as one of the expressions the control primitives answer with. So a
;; pending call to `5` that reached compiled code was run as an expression: a
;; run of the interpreter nested in it failed with "ctl.step is not a
;; function", logged it to the console, and the program's handler received
;; that `TypeError` in place of the application error.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js); each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * The message and irritants of the error a thunk raises, or #f if it raises
;;  * none.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {list|boolean} The message consed onto the irritants.
;;  */
(define (raised thunk)
  (guard (e ((error-object? e) (cons (error-object-message e) (error-object-irritants e))))
    (thunk)
    #f))

;; /**
;;  * Applies `f` to `args` from tail position: compiled code returns `apply`'s
;;  * pending call to whoever called it.
;;  * @param {*} f - What is applied.
;;  * @param {list} args - Its arguments.
;;  * @returns {*} What `f` returns.
;;  */
(define (apply-in-tail f args) (apply f args))

;; /**
;;  * Applies `f` to `args` for its value: compiled code makes `apply`'s pending
;;  * call itself.
;;  * @param {*} f - What is applied.
;;  * @param {list} args - Its arguments.
;;  * @returns {list} What `f` returns, in a list.
;;  */
(define (apply-for-value f args) (list (apply f args)))

;; /**
;;  * Applies `f` to one argument given apart and the rest in a list.
;;  * @param {*} f - What is applied.
;;  * @returns {*} What `f` returns.
;;  */
(define (apply-spread f) (apply f 1 '(2)))

;; /**
;;  * Calls `apply-in-tail` for its value: compiled code makes the pending call
;;  * a compiled callee returned to it.
;;  * @param {*} f - What is applied.
;;  * @param {list} args - Its arguments.
;;  * @returns {list} What `f` returns, in a list.
;;  */
(define (apply-in-tail-for-value f args) (list (apply-in-tail f args)))

;; /**
;;  * Gives two values to `f`, for its value: compiled code makes
;;  * `call-with-values` an `apply` of the consumer to the producer's values,
;;  * once it has checked the consumer.
;;  * @param {*} f - The consumer.
;;  * @returns {list} What `f` returns, in a list.
;;  */
(define (consume-two f) (list (call-with-values (lambda () (values 1 2)) f)))

;; /**
;;  * Applies `f` to `args` inside a handler of its own, as the test that
;;  * found this did: the handler is `guard`'s, so the pending call is made by
;;  * the shipped libraries' compiled `dynamic-wind`.
;;  * @param {*} f - What is applied.
;;  * @param {list} args - Its arguments.
;;  * @returns {list|boolean} What `raised` returns.
;;  */
(define (apply-guarded f args)
  (raised (lambda () (apply f args))))

(apply-in-tail list '(1))
(apply-in-tail list '(1))
(apply-for-value list '(1))
(apply-for-value list '(1))
(apply-in-tail-for-value list '(1))
(apply-in-tail-for-value list '(1))
(apply-spread list)
(apply-spread list)
(consume-two list)
(consume-two list)
(apply-guarded list '(1))
(apply-guarded list '(1))

(test-group "apply of what is not a procedure, in either tier"

  (test "the procedures are compiled where the tier is attached"
    *tier-attached*
    (and (compiled? apply-in-tail) (compiled? apply-for-value) (compiled? apply-in-tail-for-value)
         (compiled? apply-spread) (compiled? consume-two) (compiled? apply-guarded)))

  (test "a procedure is still applied"
    '((1 2) ((1 2)) ((1 2)) (1 2) ((1 2)) #f)
    (list (apply-in-tail list '(1 2)) (apply-for-value list '(1 2))
          (apply-in-tail-for-value list '(1 2)) (apply-spread list) (consume-two list)
          (apply-guarded list '(1 2))))

  (test "from tail position"
    '("application: not a procedure: number" 5)
    (raised (lambda () (apply-in-tail 5 '(1)))))

  (test "from tail position, with no arguments"
    '("application: not a procedure: number" 5)
    (raised (lambda () (apply-in-tail 5 '()))))

  (test "for its value"
    '("application: not a procedure: number" 5)
    (raised (lambda () (apply-for-value 5 '(1)))))

  (test "from tail position, to a caller that wants its value"
    '("application: not a procedure: number" 5)
    (raised (lambda () (apply-in-tail-for-value 5 '(1)))))

  (test "an argument given apart"
    '("application: not a procedure: string" "five")
    (raised (lambda () (apply-spread "five"))))

  (test "the empty list"
    '("application: not a procedure: null")
    (let ((r (raised (lambda () (apply-in-tail '() '(1))))))
      (list (car r))))

  ;; `call-with-values` checks its consumer before it applies it, in either
  ;; tier, and names it in its message (tests/tiers/call_with_values_check_tests.scm).
  (test "a consumer of values"
    '("call-with-values: expected procedure at argument 2, got number" 5)
    (raised (lambda () (consume-two 5))))

  (test "inside guard"
    '("application: not a procedure: number" 5)
    (apply-guarded 5 '(1)))

  (test "inside guard, with no arguments"
    '("application: not a procedure: number" 5)
    (apply-guarded 5 '())))
