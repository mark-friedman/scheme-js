;; global_set_tests.scm -- `set!` of a global, in either tier.
;;
;; Compiled code assigns a global through a function made on its first
;; assignment, which writes the frame holding the name and the cell compiled
;; code reads it through (`globalAssigner` in src/compiler/runtime.js). These
;; check that every reader then sees the value -- compiled code, the
;; interpreter, `eval` -- however often it is assigned, and that a name not yet
;; bound is still an error until it is defined.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

(define counter 0)

;; /**
;;  * Adds one to `counter`.
;;  * @returns {*} What `set!` returns.
;;  */
(define (bump!) (set! counter (+ counter 1)))

;; /**
;;  * `counter`, read by a procedure.
;;  * @returns {integer}
;;  */
(define (count) counter)

;; /**
;;  * Conses each element of a list onto `seen`, as `benchmarks/r7rs/src/maze.scm`
;;  * writes its output.
;;  * @param {list} l - The list.
;;  * @returns {list} `seen`.
;;  */
(define seen '())
(define (note-all! l)
  (for-each (lambda (x) (set! seen (cons x seen))) l)
  seen)

;; /**
;;  * Assigns a global defined only later.
;;  * @param {*} v - The value.
;;  * @returns {*} What `set!` returns, or the message of the error it raises.
;;  */
(define (set-later! v)
  (guard (e ((error-object? e) (error-object-message e)))
    (set! later v)
    'assigned))

(bump!)
(bump!)
(count)
(count)
(note-all! '())
(note-all! '())
(define first-unbound (set-later! 1))
(define second-unbound (set-later! 2))
(define later 0)

(test-group "set! of a global"
  (test "the tier compiled it" *tier-attached* (compiled? bump!))
  (test "the interpreter reads what it assigned" 2 counter)
  (test "compiled code reads it" 2 (count))
  (test "and every later assignment" '(3 4 5)
        (map (lambda (i) (bump!) (count)) '(1 2 3)))
  (test "eval reads it" 5 (eval 'counter (interaction-environment)))
  (test "an assignment by the interpreter is seen by the code that assigns"
        7 (begin (set! counter 6) (bump!) counter))
  (test "an assignment in a loop" '(c b a) (note-all! '(a b c)))
  (test "assigning a name not yet bound is an error" #t (and (string? first-unbound) (string? second-unbound)))
  (test "and once it is defined, the same procedure assigns it" '(assigned 9)
        (let ((r (set-later! 9))) (list r later))))
