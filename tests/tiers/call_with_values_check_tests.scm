;; call_with_values_check_tests.scm -- `call-with-values` of what is not a
;; procedure, alike in either tier.
;;
;; R7RS 6.10: `call-with-values` calls its producer and then its consumer,
;; and both must be procedures. The interpreter's primitive checks both before
;; it calls either (src/core/primitives/control.js), and names the one that is
;; not: "call-with-values: expected procedure at argument 2, got number".
;; Compiled code makes the call `(apply consumer (%values->list (producer)))`
;; (`lower-call-with-values` in src/compiler/ir.scm), and used to report
;; "application: not a procedure" instead, for a consumer only once the
;; producer had run. It now checks as the primitive does.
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
;;  * What happened, in order, for the tests of when each operand is evaluated
;;  * and when the producer runs.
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

;; /**
;;  * `call-with-values` of two values, its value wanted: compiled code makes
;;  * the consumer's call itself.
;;  * @param {*} producer - The producer.
;;  * @param {*} consumer - The consumer.
;;  * @returns {list} What the consumer returns, in a list.
;;  */
(define (both-for-value producer consumer) (list (call-with-values producer consumer)))

;; /**
;;  * `call-with-values` from tail position.
;;  * @param {*} producer - The producer.
;;  * @param {*} consumer - The consumer.
;;  * @returns {*} What the consumer returns.
;;  */
(define (both-in-tail producer consumer) (call-with-values producer consumer))

;; /**
;;  * `call-with-values` with the producer written in place: only the consumer
;;  * is checked.
;;  * @param {*} consumer - The consumer.
;;  * @returns {list} What the consumer returns, in a list.
;;  */
(define (consumer-only consumer)
  (list (call-with-values (lambda () (note! 'produced (values 1 2))) consumer)))

;; /**
;;  * `call-with-values` with the consumer written in place: only the producer
;;  * is checked.
;;  * @param {*} producer - The producer.
;;  * @returns {list} What the consumer returns, in a list.
;;  */
(define (producer-only producer)
  (list (call-with-values producer (lambda (a b) (+ a b)))))

;; /**
;;  * `call-with-values` whose operands are expressions, each noted as it is
;;  * evaluated.
;;  * @param {*} producer - The producer.
;;  * @param {*} consumer - The consumer.
;;  * @returns {list} What the consumer returns, in a list.
;;  */
(define (noted-operands producer consumer)
  (list (call-with-values (note! 'producer producer) (note! 'consumer consumer))))

;; /**
;;  * `call-with-values` with both written in place, as `let-values` makes it:
;;  * nothing to check.
;;  * @param {integer} n - A number.
;;  * @returns {list} The number and its square.
;;  */
(define (both-in-place n)
  (call-with-values (lambda () (values n (* n n))) (lambda (a b) (list a b))))

;; /**
;;  * A producer of two values.
;;  * @returns {values} 1 and 2.
;;  */
(define (one-two) (values 1 2))

(both-for-value one-two list)
(both-for-value one-two list)
(both-in-tail one-two list)
(both-in-tail one-two list)
(consumer-only list)
(consumer-only list)
(producer-only one-two)
(producer-only one-two)
(noted-operands one-two list)
(noted-operands one-two list)
(both-in-place 2)
(both-in-place 2)
(take-events!)

(test-group "call-with-values of what is not a procedure, alike in either tier"

  (test "the procedures are compiled where the tier is attached"
    *tier-attached*
    (and (compiled? both-for-value) (compiled? both-in-tail) (compiled? consumer-only)
         (compiled? producer-only) (compiled? noted-operands) (compiled? both-in-place)))

  (test "procedures are still called"
    '(((1 2)) (1 2) ((1 2)) (3) ((1 2)) (3 9))
    (list (both-for-value one-two list) (both-in-tail one-two list) (consumer-only list)
          (producer-only one-two) (noted-operands one-two list) (both-in-place 3)))

  (take-events!)

  (test "a producer that is not a procedure"
    '("call-with-values: expected procedure at argument 1, got number" 5)
    (raised (lambda () (both-for-value 5 list))))

  (test "a consumer that is not a procedure"
    '("call-with-values: expected procedure at argument 2, got number" 5)
    (raised (lambda () (both-for-value one-two 5))))

  (test "neither a procedure: the producer is named"
    '("call-with-values: expected procedure at argument 1, got string" "five")
    (raised (lambda () (both-for-value "five" 5))))

  (test "from tail position, a producer"
    '("call-with-values: expected procedure at argument 1, got number" 5)
    (raised (lambda () (both-in-tail 5 list))))

  (test "from tail position, a consumer"
    '("call-with-values: expected procedure at argument 2, got number" 5)
    (raised (lambda () (both-in-tail one-two 5))))

  (test "the empty list as the consumer"
    "call-with-values: expected procedure at argument 2, got null"
    (car (raised (lambda () (both-for-value one-two '())))))

  (test "the producer written in place, the consumer not a procedure"
    '("call-with-values: expected procedure at argument 2, got number" 5)
    (raised (lambda () (consumer-only 5))))

  (test "and the producer is not run"
    '()
    (take-events!))

  (test "the consumer written in place, the producer not a procedure"
    '("call-with-values: expected procedure at argument 1, got symbol" five)
    (raised (lambda () (producer-only 'five))))

  (test "both operands are evaluated before either is checked"
    '(("call-with-values: expected procedure at argument 1, got number" 5) (producer consumer))
    (let ((r (raised (lambda () (noted-operands 5 list)))))
      (list r (take-events!)))))
