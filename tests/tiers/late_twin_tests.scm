;; late_twin_tests.scm -- frames resumed through resumable forms made late.
;;
;; Code the tier compiles makes each procedure's resumable form the first time
;; one of its frames is resumed, and until then has a stub in its place
;; ("Resumable forms made when first needed" in src/compiler/emit.scm). The
;; form made then is a function of its own, given by the stub what it would
;; have found around it -- the procedure's free variables, its own name, the
;; stub itself -- and given the unit's factories, for the procedures it makes.
;; These check that what it is given is right: a closure's free variables, one
;; of them assigned, and two closures of one procedure, which share the form
;; made once; a rest parameter; a procedure that captures again once resumed,
;; and makes a procedure there; a tail call to the procedure's own global,
;; made from the resumed form; and a procedure bound by `letrec` that calls
;; itself by that name once resumed.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

(define held #f)
(define held-again #f)

;; /**
;;  * x, after saving the continuation that returns it, in `held`.
;;  * @param {*} x - The value.
;;  * @returns {*}
;;  */
(define (hold x) (call/cc (lambda (k) (set! held k) x)))

;; /**
;;  * The values a call gives as it returns first and then as each of the
;;  * continuations a step names is invoked, in order: `steps` gives, after the
;;  * nth return, the continuation to invoke and its value, or #f to stop.
;;  * @param {procedure} thunk - The call.
;;  * @param {procedure} steps - From n, a pair (continuation . value), or #f.
;;  * @returns {list}
;;  */
(define (returns-of thunk steps)
  (let ((results '()))
    (let ((r (thunk)))
      (set! results (cons r results))
      (let ((next (steps (length results))))
        (if next ((car next) (cdr next)))))
    (reverse results)))

;; /**
;;  * A procedure adding x to y, which it adds one to each call, and to z,
;;  * returned through `hold`.
;;  * @param {number} x - Captured, never assigned.
;;  * @param {number} y - Captured and assigned.
;;  * @returns {procedure}
;;  */
(define (adder-over x y)
  (lambda (z)
    (set! y (+ y 1))
    (+ x y (hold z))))

;; /**
;;  * The first argument, through `hold`, beside the first of the rest and how
;;  * many there are.
;;  * @param {*} first - The first argument.
;;  * @param {...*} rest - The rest.
;;  * @returns {list}
;;  */
(define (first-and-rest first . rest)
  (list (hold first) (car rest) (length rest)))

;; /**
;;  * x through `hold`, then twice that through a continuation it keeps in
;;  * `held-again`, made by a procedure it makes.
;;  * @param {number} x - The value.
;;  * @returns {list}
;;  */
(define (held-twice x)
  (let ((a (hold x)))
    (let ((b (call/cc (lambda (k) (set! held-again k) (* a 2)))))
      (list a b))))

;; /**
;;  * The numbers from 1 to n, each through `hold`, gathered by tail calls to
;;  * its own global.
;;  * @param {integer} n - How many.
;;  * @param {list} acc - Those gathered.
;;  * @returns {list}
;;  */
(define (gather n acc)
  (if (= n 0)
      acc
      (gather (- n 1) (cons (hold n) acc))))

;; /**
;;  * A procedure counting n down by calls to itself, by the name `letrec`
;;  * gives it, each n through `hold`.
;;  * @returns {procedure}
;;  */
(define (make-down)
  (letrec ((down (lambda (n) (if (= n 0) 0 (+ 1 (down (- (hold n) 1)))))))
    down))

(define add-from-one (adder-over 1 10))
(define add-from-hundred (adder-over 100 0))
(define down (make-down))
(first-and-rest 1 2)
(first-and-rest 1 2)
(held-twice 1)
(held-twice 1)
(gather 1 '())
(gather 1 '())
(down 0)
(down 0)

;; /**
;;  * Whether a procedure is compiled, as JavaScript sees it: given to a
;;  * JavaScript function, a compiled procedure is a function marked
;;  * `$compiled`. A procedure compiled code makes nested in another is its fast
;;  * form alone, unmarked, and the function made for it as it crosses into
;;  * JavaScript is marked as a top-level one is.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define compiled?
  (let ((marked? (js-eval "(procedure) => procedure.$compiled === true")))
    (lambda (procedure) (marked? procedure))))

(test-group "resumable forms made late"
  (test "the tier compiled them, and only in the run with it attached"
        *tier-attached*
        (and (compiled? add-from-one) (compiled? first-and-rest) (compiled? held-twice) (compiled? gather)
             (compiled? down)))
  (test "a closure's free variables, one assigned, resumed again and again" '(17 22 32)
        (returns-of (lambda () (add-from-one 5))
                    (lambda (n) (and (< n 3) (cons held (* n 10))))))
  (test "and another closure of the same procedure, whose form is made already" '(102 104)
        (returns-of (lambda () (add-from-hundred 1))
                    (lambda (n) (and (< n 2) (cons held 3)))))
  (test "a rest parameter" '((1 2 3) (10 2 3) (20 2 3))
        (returns-of (lambda () (first-and-rest 1 2 3 4))
                    (lambda (n) (and (< n 3) (cons held (* n 10))))))
  (test "a capture in the resumed form, which makes a procedure, resumed in turn" '((1 2) (5 10) (5 7))
        (returns-of (lambda () (held-twice 1))
                    (lambda (n) (case n ((1) (cons held 5)) ((2) (cons held-again 7)) (else #f)))))
  (test "a tail call to its own global, from the resumed form" '((1 2 3) (10 2 3) (20 2 3))
        (returns-of (lambda () (gather 3 '()))
                    (lambda (n) (and (< n 3) (cons held (* n 10))))))
  (test "a procedure calling itself by its letrec name, from the resumed form" '(2 4)
        (returns-of (lambda () (down 2))
                    (lambda (n) (and (< n 2) (cons held 3))))))
