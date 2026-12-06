;; apply_list_tests.scm -- `apply`, alike in either tier.
;;
;; R7RS 6.10: `(apply proc arg1 ... args)` calls `proc` with `arg1 ...` and the
;; elements of the list `args`, and R7RS 3.5 makes that call a tail call. The
;; primitive answers with a pending call for its caller to make, the arguments
;; gathered into an array (src/core/primitives/apply.js); compiled code makes
;; the call itself, the list's elements passed as they are, and from tail
;; position directly only while there is room on the stack, so that a chain of
;; tail calls through `apply` runs in bounded space. These check that what a
;; program sees is the interpreter's: every kind of procedure applied, lists
;; of each length with and without arguments before them, the errors, tail
;; calls through `apply`, a continuation captured beneath it and run again.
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

;; Procedures applied: fixed arities, a rest parameter, a case-lambda.
(define (none) 'none)
(define (one a) (list a))
(define (two a b) (list a b))
(define (three a b c) (list a b c))
(define (four a b c d) (list a b c d))
(define (five a b c d e) (list a b c d e))
(define (gathered . all) all)
(define (two-and-more a b . more) (list a b more))
(define cased
  (case-lambda
    ((a) (list 'one a))
    ((a b) (list 'two a b))
    ((a b . more) (list 'more a b more))))

;; /**
;;  * `apply` of `f` to a list, for its value, as compiled code calls it from
;;  * outside tail position.
;;  * @param {procedure} f - What is applied.
;;  * @param {list} args - Its arguments.
;;  * @returns {list} What `f` returns, in a list.
;;  */
(define (applied f args) (list (apply f args)))

;; /**
;;  * `apply` with one argument before the list, for its value.
;;  */
(define (applied-1 f a args) (list (apply f a args)))

;; /**
;;  * `apply` with two arguments before the list, for its value.
;;  */
(define (applied-2 f a b args) (list (apply f a b args)))

;; /**
;;  * `apply` with three arguments before the list, for its value.
;;  */
(define (applied-3 f a b c args) (list (apply f a b c args)))

;; /**
;;  * `apply` of `f` to a list from tail position.
;;  * @param {procedure} f - What is applied.
;;  * @param {list} args - Its arguments.
;;  * @returns {*} What `f` returns.
;;  */
(define (applied-in-tail f args) (apply f args))

;; /**
;;  * `apply` with one argument before the list, from tail position.
;;  */
(define (applied-in-tail-1 f a args) (apply f a args))

;; /**
;;  * Counts down through `apply` from tail position: as many calls deep as `n`,
;;  * unless the calls are tail calls.
;;  * @param {integer} n - Where to start.
;;  * @returns {symbol} `done`.
;;  */
(define (count-down n)
  (if (= n 0) 'done (apply count-down (list (- n 1)))))

;; /**
;;  * Counts down through two procedures applying each other from tail
;;  * position, an argument given apart.
;;  * @param {integer} n - Where to start.
;;  * @returns {symbol} Which of the two reached zero.
;;  */
(define (ping n) (if (= n 0) 'ping (apply pong (- n 1) '())))
(define (pong n) (if (= n 0) 'pong (apply ping (list (- n 1)))))

;; /**
;;  * Recurses through `apply` outside tail position, as deep as `n`.
;;  * @param {integer} n - The depth.
;;  * @returns {integer} `n`.
;;  */
(define (deep n) (if (= n 0) 0 (+ 1 (apply deep (list (- n 1))))))

;; /**
;;  * Captures a continuation inside a procedure `apply` calls, and runs it
;;  * again twice: each run returns through `apply` once more.
;;  * @returns {list} The last value received and the number of returns.
;;  */
(define (reentered)
  (let ((k #f) (returns 0))
    (let ((v (apply (lambda (x) (call/cc (lambda (c) (set! k c) x))) '(1))))
      (set! returns (+ returns 1))
      (if (< returns 3)
          (k (+ v 10))
          (list v returns)))))

;; /**
;;  * `apply` where `apply` is a local of the same name.
;;  * @returns {symbol} What the local returns.
;;  */
(define (shadowed)
  (let ((apply (lambda args 'local)))
    (apply + '(1 2))))

(define p (make-parameter 5))
(define interpreted (eval '(lambda (a b) (list b a)) (environment '(scheme base))))

(for-each (lambda (thunk) (thunk) (thunk))
          (list (lambda () (applied two '(1 2)))
                (lambda () (applied-1 two 1 '(2)))
                (lambda () (applied-2 three 1 2 '(3)))
                (lambda () (applied-3 four 1 2 3 '(4)))
                (lambda () (applied-in-tail two '(1 2)))
                (lambda () (applied-in-tail-1 two 1 '(2)))
                (lambda () (count-down 2))
                (lambda () (ping 2))
                (lambda () (pong 2))
                (lambda () (deep 2))
                (lambda () (reentered))
                (lambda () (shadowed))))

(test-group "apply, alike in either tier"

  (test "the procedures are compiled where the tier is attached"
    *tier-attached*
    (and (compiled? applied) (compiled? applied-1) (compiled? applied-2) (compiled? applied-3)
         (compiled? applied-in-tail) (compiled? applied-in-tail-1) (compiled? count-down)
         (compiled? ping) (compiled? deep) (compiled? reentered) (compiled? shadowed)))

  (test "lists of no to five elements, to procedures of as many parameters"
    '((none) ((1)) ((1 2)) ((1 2 3)) ((1 2 3 4)) ((1 2 3 4 5)))
    (list (applied none '()) (applied one '(1)) (applied two '(1 2)) (applied three '(1 2 3))
          (applied four '(1 2 3 4)) (applied five '(1 2 3 4 5))))

  (test "to a rest parameter, lists of each length"
    '((()) ((1)) ((1 2 3 4)) ((1 2 3 4 5 6 7 8)))
    (list (applied gathered '()) (applied gathered '(1)) (applied gathered '(1 2 3 4))
          (applied gathered '(1 2 3 4 5 6 7 8))))

  (test "arguments given before the list"
    '(((1 2)) ((1 2 3)) ((1 2 3 4)) ((1 2 3 4 5)) ((1 2 (3 4 5 6 7))) ((1 2 3 4 5 6 7 8)))
    (list (applied-1 two 1 '(2)) (applied-2 three 1 2 '(3)) (applied-3 four 1 2 3 '(4))
          (applied-3 five 1 2 3 '(4 5)) (applied-3 two-and-more 1 2 3 '(4 5 6 7))
          (applied-3 gathered 1 2 3 '(4 5 6 7 8))))

  (test "arguments before an empty list"
    '(((1)) ((1 2)) ((1 2 3)))
    (list (applied-1 one 1 '()) (applied-2 two 1 2 '()) (applied-3 three 1 2 3 '())))

  (test "primitives"
    '((6) ("abc") (5) (#(a b c)) ((1 2 3)) (0))
    (list (applied + '(1 2 3)) (applied string-append '("a" "b" "c")) (applied-1 max 1 '(5 3))
          (applied-1 vector 'a '(b c)) (applied-2 list 1 2 '(3)) (applied + '())))

  (test "a case-lambda, each clause"
    '(((one 1)) ((two 1 2)) ((more 1 2 (3 4))))
    (list (applied cased '(1)) (applied-1 cased 1 '(2)) (applied-2 cased 1 2 '(3 4))))

  (test "a continuation, a parameter, an interpreted closure and values"
    '(42 (5) ((2 1)) (1 2 3))
    (list (call/cc (lambda (k) (applied k '(42))))
          (applied p '())
          (applied interpreted '(1 2))
          (call-with-values (lambda () (apply values 1 '(2 3))) list)))

  (test "from tail position"
    '((1 2) (1 2) 6 (more 1 2 (3)))
    (list (applied-in-tail two '(1 2)) (applied-in-tail-1 two 1 '(2)) (applied-in-tail + '(1 2 3))
          (applied-in-tail-1 cased 1 '(2 3))))

  (test "a chain of tail calls through apply runs in bounded space"
    'done
    (count-down 1000000))

  (test "two procedures applying each other from tail position"
    '(ping pong)
    (list (ping 300000) (ping 300001)))

  (test "recursion through apply, outside tail position, deeper than the stack"
    30000
    (deep 30000))

  (test "a continuation captured beneath apply, run again"
    '(21 3)
    (reentered))

  (test "a local named apply is not the primitive"
    'local
    (shadowed))

  (test "a last argument that is not a list"
    '("apply: expected list at argument 3, got number" 2)
    (raised (lambda () (applied-1 list 1 2))))

  (test "a list whose last pair has no empty list"
    '("apply: expected list at argument 2, got pair" (1 . 2))
    (raised (lambda () (applied list '(1 . 2)))))

  (test "a longer list whose last pair has no empty list"
    '("apply: expected list at argument 3, got pair" (2 3 4 5 6 . 7))
    (raised (lambda () (applied-1 list 1 '(2 3 4 5 6 . 7)))))

  (test "too many arguments for the procedure"
    '("one: wrong number of arguments (expected 1, got 2)")
    (raised (lambda () (applied one '(1 2)))))

  (test "too few, from tail position"
    '("five: wrong number of arguments (expected 5, got 2)")
    (raised (lambda () (applied-in-tail five '(1 2)))))

  (test "a primitive's own error"
    '("car: expected pair at argument 1, got number" 5)
    (raised (lambda () (applied car '(5))))))
