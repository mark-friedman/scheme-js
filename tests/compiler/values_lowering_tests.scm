;; Multiple values received where they are produced (src/compiler/ir.scm,
;; `lower-call-with-values`)
;;
;; Runs in the compiler's own environment. A `call-with-values` whose producer
;; and consumer are lambdas written in place, as `let-values` and `receive`
;; write them, runs both bodies where the call is, making neither lambda:
;; values written in place, as many as the consumer takes, are its arguments,
;; and any other producer's result is spread into its parameters by the
;; runtime's checks. These check what the lowering decides, from source run
;; through the real expander (`analyze-lambda`, which the test runner
;; provides); that the code gives the interpreter's answers is checked in both
;; tiers by tests/tiers/multiple_values_tests.scm.

;; /**
;;  * The IR the lowering produces for a definition.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Its lambda's IR.
;;  * @throws If the lowering declined it, so a test cannot pass by accident on
;;  *   an empty result.
;;  */
(define (lowered definition)
  (let ((result (lower-lambda (analyze-lambda definition))))
    (if (lowered-lambda? result)
        (lowered-ir result)
        (error "the lowering declined the definition" (lowering-failure-reason result)))))

;; /**
;;  * How many lambdas a definition's body makes.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {integer}
;;  */
(define (lambdas-made definition)
  (length (ir-find (tagged? 'lambda) (lambda-body (lowered definition)))))

;; /**
;;  * The runtime's procedures a definition's code calls, by name, in walk
;;  * order, each as often as it is called.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Symbols.
;;  */
(define (runtime-calls definition)
  (filter-map (lambda (node)
                (and (eq? (car (cadr node)) 'global)
                     (memq (cadr (cadr node))
                           '(%single-value %spread-values %value-at %values-from %values->list %apply))
                     (cadr (cadr node))))
              (ir-find (tagged? 'call) (lowered definition))))

;; /**
;;  * How many `letrec` groups in a definition are loops placed inside the
;;  * procedure (`inline-loop?`).
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {integer}
;;  */
(define (placed-loops definition)
  (count letrec-placed? (ir-find (tagged? 'letrec) (lowered definition))))

(test-group "values received in place - written in place"
  (test "values written in place, as many as the consumer takes, make nothing" '(0 ())
        (let ((definition '(define (f x) (let-values (((a b) (values x 1))) (+ a b)))))
          (list (lambdas-made definition) (runtime-calls definition))))
  (test "no values for no parameters make nothing" '(0 ())
        (let ((definition '(define (f) (let-values ((() (values))) 'none))))
          (list (lambdas-made definition) (runtime-calls definition))))
  (test "values written in place, one too many, are spread and checked" '(%spread-values %value-at %value-at)
        (runtime-calls '(define (f x) (let-values (((a b) (values x 1 2))) (+ a b)))))
  (test "a local named values is not the primitive" '(%spread-values %value-at %value-at)
        (runtime-calls '(define (f values) (let-values (((a b) (values 1 2))) (+ a b))))))

(test-group "values received in place - from a call"
  (test "two values from a call are spread, and no lambda made" '(0 (%spread-values %value-at %value-at))
        (let ((definition '(define (f g) (let-values (((a b) (g))) (+ a b)))))
          (list (lambdas-made definition) (runtime-calls definition))))
  (test "one parameter is the value itself" '(%single-value)
        (runtime-calls '(define (f g) (let-values (((a) (g))) a))))
  (test "a rest parameter is the values after the others" '(%spread-values %value-at %values-from)
        (runtime-calls '(define (f g) (let-values (((a . more) (g))) (cons a more)))))
  (test "a rest parameter alone is all of them as a list" '(%values->list)
        (runtime-calls '(define (f g) (let-values ((all (g))) all))))
  (test "call-with-values with both lambdas written in place" '(%spread-values %value-at %value-at)
        (runtime-calls '(define (f g) (call-with-values (lambda () (g)) (lambda (a b) (- a b)))))))

(test-group "values received in place - what is still a call"
  (test "a producer that defines something is called" #t
        (and (memq '%apply (runtime-calls '(define (f)
                                             (call-with-values
                                              (lambda () (define y 1) (values y 2))
                                              (lambda (a b) (+ a b))))))
             #t))
  (test "a consumer given by name is applied" '(%apply %values->list)
        (runtime-calls '(define (f g) (call-with-values (lambda () (g)) list)))))

(test-group "values received in place - loops"
  (test "a loop whose looping call is in a let-values consumer is placed" 1
        (placed-loops '(define (f n g)
                         (let loop ((i 0) (acc 0))
                           (if (= i n)
                               acc
                               (let-values (((a b) (g i)))
                                 (loop (+ i 1) (+ acc a b)))))))))
