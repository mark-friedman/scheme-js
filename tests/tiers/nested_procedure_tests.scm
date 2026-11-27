;; nested_procedure_tests.scm -- procedures compiled code makes nested in
;; another, wherever they go.
;;
;; A procedure compiled code makes nested in another is its fast form alone,
;; marked with its lambda (`CompiledLambda` in src/core/interpreter/values.js),
;; and what faces JavaScript for it is made the first time it crosses into
;; JavaScript (`facingFunction`). These check that it behaves as any procedure
;; does: called by compiled code and by the interpreter, applied, recursing
;; deeper than the JavaScript stack; handed to a JavaScript function, which
;; calls it with JavaScript's values; stored in a property and read back, the
;; same procedure, which JavaScript calls too; and shown.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * Whether the tier compiled a procedure.
;;  * @param {procedure} procedure - A top-level procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * A procedure adding n to what it is given.
;;  * @param {number} n - Captured.
;;  * @returns {procedure}
;;  */
(define (adder n) (lambda (x) (+ x n)))

;; /**
;;  * A procedure counting from n down to 0, one call deeper each step, so as
;;  * deep as n.
;;  * @returns {procedure}
;;  */
(define (deep-counter)
  (letrec ((count (lambda (n) (if (= n 0) 0 (+ 1 (count (- n 1)))))))
    count))

;; /**
;;  * A procedure taking its arguments as a list.
;;  * @returns {procedure}
;;  */
(define (lister) (lambda args args))

;; /**
;;  * A procedure named by an internal definition.
;;  * @returns {procedure}
;;  */
(define (namer)
  (define (helper x) x)
  helper)

(adder 1)
(adder 1)
(deep-counter)
(deep-counter)
(lister)
(lister)
(namer)
(namer)

(define add2 (adder 2))
(define counter (deep-counter))
(define gather (lister))

;; /**
;;  * What a procedure writes as.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {string}
;;  */
(define (written procedure)
  (let ((port (open-output-string)))
    (write procedure port)
    (get-output-string port)))

(test-group "procedures compiled code makes nested in another"
  (test "the tier compiled what makes them, and only in the run with it attached" *tier-attached*
        (and (compiled? adder) (compiled? deep-counter) (compiled? lister) (compiled? namer)))
  (test "called by compiled code and by the interpreter" '(5 7)
        (list (add2 3) ((lambda (f) (f 5)) add2)))
  (test "a procedure" #t (procedure? add2))
  (test "applied, a rest parameter taking the arguments" '(1 2 3) (apply gather '(1 2 3)))
  (test "recursing deeper than the JavaScript stack" 100000 (counter 100000))
  (test "handed to a JavaScript function, which calls it with its own values" #(3 4 5)
        (js-invoke (vector 1 2 3) "map" add2))
  (test "the same function JavaScript is given each time" #t
        (js-invoke (js-eval "Object") "is" add2 add2))
  (test "stored in a property and read back, the same procedure" #t
        (let ((o (js-obj)))
          (js-set! o "f" add2)
          (eq? add2 (js-ref o "f"))))
  (test "and called from there by JavaScript, as its own function" 12
        (let ((o (js-obj)))
          (js-set! o "f" add2)
          ((js-eval "(o) => o.f(10)") o)))
  (test "shown by its name" "#<procedure helper>" (written (namer))))
