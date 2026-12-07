;; The emitter's text and the lifting plan (src/compiler/emit.scm, lift.scm)
;;
;; Runs in the compiler's own environment. What the emitter generates as a
;; whole is checked by running it: every compiled procedure in the test suite
;; and the benchmark programs. These check the pieces whose mistakes would not
;; always show up that way -- a string escaped wrongly, a literal repeated that
;; should not be -- and the lifting plan's decisions directly.

(test-group "emit - a local's JavaScript name"
  ;; Each list of locals is named as one unit's are, in order.
  (define (named locals)
    (let ((names (make-local-names)))
      (map (lambda (local) (local-name names local)) locals)))
  (test "a local is named as it was written, without the expander's number" '("items") (named '(items_$12)))
  (test "a name never renamed is kept" '("x") (named '(x)))
  (test "a hyphen becomes an underscore" '("item_count") (named '(item-count_$3)))
  (test "a question mark becomes _p" '("found_p") (named '(found?_$2)))
  (test "an exclamation mark becomes _bang" '("done_bang") (named '(done!_$2)))
  (test "an arrow becomes _to_" '("list_to_vector") (named '(list->vector_$4)))
  (test "the other common characters by a word" '("a_star_plus_lt_gt_eq" "a_b")
        (named '(a*+<>=_$1 a/b_$2)))
  (test "a percent sign, which marks a name the system made, becomes an underscore" '("_cwv0") (named '(%cwv0)))
  (test "any other character becomes its code" '("a_7ec") (named '(a~c_$1)))
  (test "and so does a dollar sign, which only the emitter's own names have" '("a_24b") (named '(a$b_$1)))
  (test "a name that starts with a digit is prefixed" '("_1_plus") (named '(1+_$1)))
  (test "a name JavaScript reserves takes a trailing underscore"
        '("new_" "if_" "arguments_" "undefined_" "eval_" "let_" "await_")
        (named '(new_$1 if_$2 arguments_$3 undefined_$4 eval_$5 let_$6 await_$7)))
  (test "and so does __proto__, which a frame's constructor could not store as it stores other names"
        '("__proto___") (named '(__proto___$1)))
  (test "and so does a name the emitter's code uses"
        '("R_" "E_" "K_" "C0_" "G12_" "P3_" "W4_" "Array_" "Error_" "Number_")
        (named '(R_$1 E_$2 K_$3 C0_$4 G12_$5 P3_$6 W4_$7 Array_$8 Error_$9 Number_$10)))
  (test "but not a name that only looks like one" '("Ca" "Rx" "c0") (named '(Ca_$1 Rx_$2 c0_$3)))
  (test "the same local is named the same each time" '("x" "x") (named '(x_$1 x_$1)))
  (test "two locals of one name are told apart by a suffix" '("x" "x_2" "x_3") (named '(x_$1 x_$2 x_$3)))
  (test "a suffix never takes another local's name" '("x_2" "x" "x_3") (named '(x_2_$1 x_$2 x_$3)))
  (test "nor do two names that are spelled alike" '("a_b" "a_b_2") (named '(a-b_$1 a_b_$2)))
  (test "a name is the unit's own: another unit starts afresh" '("x" "x")
        (list (car (named '(x_$1))) (car (named '(x_$2)))))
  (define (unit-text definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '()))))
  (define (count-in text part)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains text part from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  ;; The `let` in the first operand is generated before the parameter is
  ;; first read, in the second.
  (test "a procedure's locals are named in the order they are bound, so a parameter keeps its name" #t
        (let ((text (unit-text '(define (f x) (cons (let ((x (car (list 1)))) x) x)))))
          (and (string-contains text "function (x)")
               (string-contains text "x_2 = ")
               #t)))
  (test "and so are a loop's, which are its procedure's own" #t
        (let ((text (unit-text '(define (f x) (let loop ((x x)) (if (pair? x) (loop (cdr x)) x))))))
          (and (string-contains text "function (x)")
               (string-contains text "x_2 = x;")
               #t)))
  ;; A nested procedure is a function of its own, beside its parent, not
  ;; inside it: its names are kept apart from its parent's.
  (test "a nested procedure's local may have the name of one of its parent's" '(2 #f)
        (let ((text (unit-text '(define (f x) (cons (lambda (x) (car x)) x)))))
          (list (count-in text "function (x)") (and (string-contains text "x_2") #t))))
  (test "but not that of a free variable, which its factory takes, and which keeps its name" #t
        (let ((text (unit-text '(define (f x) (lambda () (cons x (let ((x (car (list 1)))) x)))))))
          (and (string-contains text "$mk$fn0(x)")
               (string-contains text "x_2 = ")
               #t))))

;; The frame a suspended procedure saves is made by a constructor of its
;; unit's, one for each set of locals its frames save, never as an object
;; literal: V8
;; keeps statistics by the place each literal is made, and, once the system
;; had loaded, took the places that save frames for places that make
;; long-lived objects. The resumable form is given the value the call
;; returned as an argument of its own, so that resuming copies nothing.
(test-group "emit - the frames a suspended procedure saves"
  (define (unit-text definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '()))))
  (define (has? text part) (and (string-contains text part) #t))
  (define (count-in text part)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains text part from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  (define two-sets (unit-text '(define (f a b) (g a) (g b) a)))
  (test "a constructor for each set of locals a frame saves, and no more" '(#t #t #f)
        (list (has? two-sets "function $S0(a, b) { this.a = a; this.b = b; }")
              (has? two-sets "function $S1(a) { this.a = a; }")
              (has? two-sets "function $S2")))
  (test "every frame made by its constructor, in both forms" '(2 2)
        (list (count-in two-sets "new $S0(a, b)") (count-in two-sets "new $S1(a)")))
  (test "and none as an object literal" (count-in two-sets "R.reify(") (count-in two-sets ", new $S"))
  (let ((one-set (unit-text '(define (f a) (g a) (g a) a))))
    (test "places that save the same locals share a constructor" '(#t #f)
          (list (has? one-set "function $S0") (has? one-set "function $S1"))))
  (test "a frame that saves nothing has a constructor too" '(#t #t)
        (let ((text (unit-text '(define (f) (g) (g) 1))))
          (list (has? text "function $S0() { }") (has? text "new $S0()"))))
  (test "the resumable form is given the value the call returned" #t
        (has? two-sets "function ($pc, $f, $r)"))
  (test "and, with no locals, reads nothing from its frame" #f
        (has? (unit-text '(define (f) 1)) "= $f")))

(test-group "emit - a way back to the interpreter, while compiling for DevTools"
  ;; A procedure compiled code makes has no interpreted closure behind it; while
  ;; the tier compiles for DevTools, each can make one, over what it captured,
  ;; for the REPL's debugger, which pauses only in interpreted code.
  (define (unit-text ways-back? definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '() ways-back?))))
  (define (has? text part) (and (string-contains text part) #t))
  (define making '(define (f k) (lambda (x) (+ x k))))
  (test "a procedure compiled code makes asks whether the debugger runs it interpreted, only while compiling for DevTools"
        '(#f #t) (map (lambda (ways-back?) (has? (unit-text ways-back? making) "$dbg.which")) '(#f #t)))
  (test "and can be made an interpreted closure over what it captured, from the lambda it came from"
        #t (has? (unit-text #t making) "R.closureOver(E, K["))
  (test "a captured local is passed by value, or as its box when it is assigned"
        '(#t #t)
        (list (has? (unit-text #t making) "\"k_$")
              (has? (unit-text #t '(define (f k) (lambda (x) (set! k x) k))) "k, true")))
  (test "a local bound to a constant, which the code reads as the constant, is in the closure's frame too"
        #t (has? (unit-text #t '(define (f) (let ((k 10)) (lambda (x) (* x k))))) "\"k_$"))
  (test "the procedure itself is not asked: it was compiled over a closure of its own"
        1 (let ((text (unit-text #t making)))
            (let loop ((from 0) (n 0))
              (let ((at (string-contains text "$dbg.which" from)))
                (if at (loop (+ at 1) (+ n 1)) n)))))
  ;; Compiled with an imported primitive taken for the primitive, the
  ;; procedure itself asks on entry whether it must run as its closure; a tail
  ;; call to itself that loops back to its head asks it too, so a loop never
  ;; goes on past a change that sends calls back to the closure.
  (define looping '(define (f n) (if (= n 0) 0 (f (- n 1)))))
  (test "a loop to the procedure itself through its global asks what its entry asks"
        '(#f #t)
        (map (lambda (ways-back?)
               (has? (unit-text ways-back? looping) "=== $proc) && $fb.which === false)"))
             '(#f fallback)))
  (test "and asks nothing more where its entry asks nothing"
        '(#t #t)
        (map (lambda (ways-back?) (has? (unit-text ways-back? looping) "?.[$RAW] === $proc)"))
             '(#f #t)))
  ;; Falling back, a procedure's entry only calls its way back, a function of
  ;; the unit's: a branch that makes the closure and the call itself, never
  ;; taken, still made V8 inline the procedure less, and cost `cpstak`
  ;; compiled in the process 1.29 times its time.
  (test "falling back, the procedure's entry calls its way back with what it holds"
        '(#t #t)
        (let ((text (unit-text 'fallback making)))
          (list (has? text "if ($fb.which !== false) return $proc$back($proc$js, k);")
                (has? text "if ($fb.which !== false) return $fn0$back($fn0, k, x);"))))
  (test "a function of the unit's, which makes the closure over what it was passed and calls it"
        '(#t #t #t)
        (let ((text (unit-text 'fallback making)))
          (list (has? text "function $fn0$back($p, k, x) { return $tailCall(R.wayBack($p, $fb, () => R.closureOver(E, K[")
                (has? text "\"k_$")
                (has? text "])), [x]); }"))))
  (test "while compiling for DevTools the entry still asks the debugger, who may decline"
        #t (has? (unit-text #t making) "if ($c !== null) return $tailCall($c, [x]); }")))

(test-group "emit - JavaScript text"
  (test "a string is quoted" "\"abc\"" (js-string "abc"))
  (test "a quote and a backslash are escaped" "\"a\\\"b\\\\c\"" (js-string "a\"b\\c"))
  (test "a newline and a tab are escaped" "\"a\\nb\\tc\"" (js-string "a\nb\tc"))
  (test "another control character is escaped by code" "\"\\u0001\"" (js-string (string (integer->char 1))))
  ;; A string's positions count UTF-16 code units, so walking them would
  ;; meet a character beyond the basic plane twice, the second time as half
  ;; of it.
  (test "a character beyond the basic plane is written whole" "\"\x1F600;b\"" (js-string "\x1F600;b"))
  (test "half of a surrogate pair, alone, is escaped by code" "\"a\\ud800\""
        (js-string (string #\a (integer->char #xD800))))
  (test "an integral flonum is written as JavaScript writes it" "1" (js-number 1.))
  (test "a fraction is written in full" "0.5" (js-number .5))
  (test "negative zero keeps its sign" "-0" (js-number -0.))
  (test "infinity has no literal" "Number(\"Infinity\")" (js-number (/ 1. 0)))
  (test "nor has NaN" "Number(\"NaN\")" (js-number (/ 0. 0))))

(test-group "emit - the runtime values a procedure's code uses"
  (test "each runtime value used is declared, in the order they are listed"
        "const $settle = R.settleAt, $stack = R.stack;"
        (runtime-prelude '($stack $settle)))
  (test "a unit that uses none declares nothing" "" (runtime-prelude '()))
  ;; Each name is noted where the emitter writes it, so what a unit declares
  ;; is compared with what its code names, found by reading the code back.
  (define (named-in source)
    (filter (lambda (c)
              (let ((name (symbol->string (car c))))
                (let loop ((from 0))
                  (let ((at (string-contains source name from)))
                    (and at
                         (let ((end (+ at (string-length name))))
                           (or (= end (string-length source))
                               (let ((next (string-ref source end)))
                                 (not (or (char-alphabetic? next) (char-numeric? next) (char=? next #\_))))
                               (loop end))))))))
            runtime-constants))
  (define (declared-in source)
    (filter (lambda (c) (string-contains source (string-append (symbol->string (car c)) " = " (cdr c))))
            runtime-constants))
  (define (declares-what-it-names? ast globals guarded)
    (let ((source (car (generate-unit (lowered-ir (lower-lambda ast)) globals '() "f" guarded))))
      (equal? (named-in source) (declared-in source))))
  (test "a procedure that calls nothing declares none" '()
        (declared-in (car (generate-unit (lowered-ir (lower-lambda '(lambda (x) #f #f (var x)))) '() '() "f" '()))))
  (test "a call not in tail position declares what it names" #t
        (declares-what-it-names? '(lambda (x) #f #f (app (var g) ((app (var g) ((var x)))))) '(g) '()))
  (test "and so does a tail call" #t
        (declares-what-it-names? '(lambda (x) #f #f (app (var g) ((var x)))) '(g) '()))
  (test "a nested procedure's code is declared for as well" #t
        (declares-what-it-names? '(lambda (x) #f #f (lambda (y) #f #f (app (var g) ((app (var g) ((var y))))))) '(g) '()))
  (test "a capture" #t
        (declares-what-it-names? '(lambda () #f #f (app (var call/cc) ((lambda (k) #f #f (app (var k) ((lit 1)))))))
                                 '() '()))
  (test "and one not in tail position" #t
        (declares-what-it-names?
          '(lambda () #f #f (app (var g) ((app (var call/cc) ((lambda (k) #f #f (app (var k) ((lit 1)))))))))
          '(g) '()))
  (test "an inline expansion calling a helper" #t
        (declares-what-it-names? '(lambda (v) #f #f (app (var vector-set!) ((var v) (lit 0) (app (var vector-ref) ((var v) (lit 1))))))
                                 '(vector-set! vector-ref) '(vector-set! vector-ref))))

(test-group "emit - expressions"
  (test "an expression renders its parts" "f(s_a, 1)" (expr->string (js "f(" 's_a ", " "1" ")")))
  (test "a nested expression is spliced in" '("(" s_a ")") (js "(" (js 's_a) ")"))
  (test "an expression's locals are its symbols" '(s_a $t1) (expr-locals (js "f(" 's_a ", " '$t1 ")")))
  (test "a lone local can be written twice" #t (repeatable? (js 's_a)))
  (test "an exact integer can be written twice" #t (repeatable? (js "-12n")))
  (test "a pooled constant can be written twice" #t (repeatable? (js "K[3]")))
  (test "a boxed read cannot" #f (repeatable? (js 's_a "[0]")))
  (test "a flonum literal is evaluated once, into a temporary" #f (repeatable? (js "0.5")))
  (test "a string literal is evaluated once, into a temporary" #f (repeatable? (js "\"a\"")))
  (test "a temporary is settled" #t (settled? (js '$t4)))
  (test "undefined is settled" #t (settled? (js "undefined")))
  (test "a parameter is not settled" #f (settled? (js 's_a))))

(test-group "emit - statements"
  (test "a goto" "$pc = 3; continue;" (render-statement #f '(goto 3)))
  (test "a branch" "if (s_c !== false) { $pc = 1; continue; } $pc = 2; continue;"
        (render-statement #f (list 'branch (js 's_c) 1 2)))
  (test "an assignment" "$t1 = s_a[0];" (render-statement #f (list 'assign (js '$t1) (js 's_a "[0]"))))
  (test "a raw statement has no semicolon added" "while (x) { }"
        (render-statement #f (list 'raw (js "while (x) { }")))))

;; A global is read through its cell, which the unit finds on the first read
;; and keeps. The read tests the cell's value, which a cell not yet found,
;; `R.UNRESOLVED`, holds as undefined; a global holding '() or undefined goes
;; to the resolver at every read, which answers from the cell it has kept
;; rather than finding it again. Reading the unit's variable twice,
;; `(C ? C.v : G())`, made calls through globals up to 1.42 times slower
;; (`takl`), and testing the cell rather than its value, `(C ?? G()).v`, a
;; chain of tail calls 1.18 times slower.
(test-group "emit - reading a global"
  (define (source-of ast)
    (let ((lowered (lower-lambda ast)))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered) (lowered-library-globals lowered) "f" '()))))
  (define reading (source-of '(lambda () #f "f" (var count) () #f)))
  (test "through its cell's value" #t
        (and (string-contains reading "(C0.v ?? G0())") #t))
  (test "the cell declared not yet found" #t (and (string-contains reading "let C0 = R.UNRESOLVED;") #t))
  (test "with what finds it once and answers its value" #t
        (and (string-contains
              reading
              "const G0 = () => (C0 === R.UNRESOLVED ? (C0 = R.globalCell(E, \"count\")) : C0).v;")
             #t))
  (test "and with no test of the cell's truth" #f (and (string-contains reading "C0 ? C0.v") #t)))

;; A global is assigned through a function made on its first assignment,
;; which finds the frame holding the name and the cell compiled code reads once
;; (`globalAssigner` in src/compiler/runtime.js), and which the unit keeps,
;; made and kept by a function of the unit's, as a global's cell is.
(test-group "emit - assigning a global"
  (define (source-of ast)
    (let ((lowered (lower-lambda ast)))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered) (lowered-library-globals lowered) "f" '()))))
  (define assigning (source-of '(lambda (x) #f "f" (set count (var x)) (x) #f)))
  (test "through a function made on the first assignment" #t
        (and (string-contains assigning "(S0 ?? A0())(x)") #t))
  (test "which the unit declares" #t (and (string-contains assigning "let S0 = null;") #t))
  (test "with what makes it" #t
        (and (string-contains assigning "const A0 = () => (S0 = R.globalAssigner(E, \"count\"));") #t))
  (test "with no other way of assigning it" #f (and (string-contains assigning "E.set(") #t))
  (test "and a global only read has none" #f
        (and (string-contains (source-of '(lambda () #f "f" (var count) () #f)) "let S0") #t)))

;; A unit's variables the procedure reads -- each global's cell, and the
;; assigner of one it assigns -- are declared ahead of those it calls only the
;; first time, the resolvers and what makes each assigner. V8 gives each
;; captured variable a slot of the unit's context in the order they are
;; declared, and on ARM64 a slot more than about 29 in takes an instruction
;; more to read: `triangl`'s cells, behind 163's assigner and its maker, ran
;; 1.09-1.12 times slower in the process
;; (benchmarks/results/triangl-context-2026-11-29/).
(test-group "emit - a unit's cells before its resolvers"
  (define (source-of ast)
    (let ((lowered (lower-lambda ast)))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered) (lowered-library-globals lowered) "f" '()))))
  ;; (lambda (x) (set! count x) (g (h x) (k x)))
  (define unit
    (source-of '(lambda (x) #f "f"
                  (seq ((set count (var x))
                        (app (var g) ((app (var h) ((var x))) (app (var k) ((var x))))))) (x) #f)))
  (define (positions needle)
    (let loop ((from 0) (found '()))
      (let ((at (string-contains unit needle from)))
        (if at (loop (+ at 1) (cons at found)) (reverse found)))))
  (define read-by-the-procedure (append (positions "let C") (positions "let S")))
  (define called-once (append (positions "const G") (positions "const A")))
  (test "a cell for each of its four globals" 4 (length (positions "let C")))
  (test "a resolver for each" 4 (length (positions "const G")))
  (test "every cell and assigner declared before every resolver and maker" #t
        (< (apply max read-by-the-procedure) (apply min called-once))))

;; /**
;;  * Lowers a lambda written as analyzed-AST data, for the lifting tests.
;;  * @param {list} ast - An analyzed lambda node.
;;  * @returns {list} Its IR.
;;  */
(define (lowered ast) (lowered-ir (lower-lambda ast)))

(test-group "lift - the plan"
  ;; (lambda (a) (lambda (x) (f a x)))
  (let* ((ir (lowered '(lambda (a) #f #f (lambda (x) #f #f (app (var f) ((var a) (var x)))))))
         (plan (plan-lifting ir))
         (inner (car (outermost-lambdas (lambda-body ir)))))
    (test "a nested lambda is passed its free variables" '(a) (plan-free-of plan inner))
    (test "nothing is boxed without an assignment" '() (plan-boxed plan)))
  ;; (lambda () (lambda (k) (begin (define a 1) (define b 2)) (+ a b))), the
  ;; `begin` a macro used in the body expanded to: its definitions are the
  ;; body's, and not free in it.
  (let* ((ir (lowered '(lambda () #f #f
                         (lambda (k) #f #f
                           (seq ((seq ((define a (lit 1)) (define b (lit 2))))
                                 (app (var f) ((var a) (var b)))))))))
         (plan (plan-lifting ir))
         (inner (car (outermost-lambdas (lambda-body ir)))))
    (test "definitions a nested sequence makes are the body's own, not passed in" '() (plan-free-of plan inner)))
  ;; (lambda (a) (set! a 1) (lambda () a))
  (let ((plan (plan-lifting
                (lowered '(lambda (a) #f #f
                            (seq ((set a (lit 1)) (lambda () #f #f (var a)))))))))
    (test "an assigned local is boxed" '(a) (plan-boxed plan)))
  ;; (lambda () (letrec ((e (lambda () (o))) (o (lambda () (e)))) (e)))
  (let ((plan (plan-lifting
                (lowered '(lambda () #f #f
                            (letrec (e o)
                                    ((lambda () #f #f (app (var o) ()))
                                     (lambda () #f #f (app (var e) ())))
                                    (app (var e) ())))))))
    (test "letrec names a sibling refers to are boxed" #t
          (and (boxed? plan 'e) (boxed? plan 'o) #t)))
  ;; (lambda () (letrec ((loop (lambda (n) (loop n)))) (loop 1)))
  (let* ((ir (lowered '(lambda () #f #f
                         (letrec (loop)
                                 ((lambda (n) #f #f (app (var loop) ((var n)))))
                                 (app (var loop) ((lit 1)))))))
         (plan (plan-lifting ir)))
    (test "a name only its own lambda refers to is not boxed" #f (boxed? plan 'loop))
    (test "and that lambda binds it inside its own factory" '(loop)
          (plan-self-of plan (car (outermost-lambdas (lambda-body ir)))))))

;; `eqv?` is `===` when either operand is a constant whose identity is its
;; value -- a symbol, a boolean, the empty list, a character, of which there
;; is one object a code point -- or an exact integer in the safe range, a
;; JavaScript number, which only that integer is `===` to, since an inexact
;; integer is boxed. It needs the primitive otherwise: an inexact number
;; compares by value, a BigInt past the safe range by `eqv?`'s own test. That
;; is the shape `case` produces, one test per datum.
(test-group "inline - eqv? against a constant"
  (define x '(local x #f #f))
  (define y '(local y #f #f))
  (define (expands? name . args) (if (inline-expansion name args) #t #f))
  (test "against a symbol it expands" #t (expands? 'eqv? x '(const a #f)))
  (test "with the constant first as well" #t (expands? 'eqv? '(const a #f) x))
  (test "against a boolean" #t (expands? 'eqv? x '(const #f #f)))
  (test "against the empty list" #t (expands? 'eqv? x '(const () #f)))
  (test "against an exact integer in the safe range" #t (expands? 'eqv? x '(const 1 #f)))
  (test "a negative one, and the largest" '(#t #t)
        (list (expands? 'eqv? x '(const -7 #f)) (expands? 'eqv? '(const 9007199254740991 #f) x)))
  (test "not against one past the safe range, a BigInt" #f (expands? 'eqv? x '(const 9007199254740992 #f)))
  (test "and to identity against an integer" "s_x === -7"
        (let ((entry (inline-expansion 'eqv? (list x '(const -7 #f)))))
          (expr->string ((cadddr entry) (list (js 's_x) (js "-7"))))))
  (test "not against an inexact number" #f (expands? 'eqv? x '(const 1.5 #f)))
  (test "against a character" #t (expands? 'eqv? x (list 'const #\a #f)))
  (test "not between two variables" #f (expands? 'eqv? x y))
  (test "and to identity when it does" "s_x === K[0]"
        (let ((entry (inline-expansion 'eqv? (list x '(const a #f)))))
          (expr->string ((cadddr entry) (list (js 's_x) (js "K[0]"))))))
  (test "other expansions still apply by arity alone" #t (expands? 'car x))
  (test "and not at another arity" #f (expands? 'car x y)))

;; Two or three characters are compared by code point, and one character with
;; another by identity, there being one object a code point; a character's
;; code point is a field; and what a value is, a type test. Each is taken only
;; for operands it is exact for, the primitive answering any other.
(test-group "inline - characters, and what a value is"
  (define (operands n) (list-tail '((local a #f #f) (local b #f #f) (local c #f #f) (local d #f #f)) (- 4 n)))
  (define (expands? name n) (if (inline-expansion name (operands n)) #t #f))
  (define (texts name names)
    (let ((entry (inline-expansion name (operands (length names))))
          (exprs (map js names)))
      (list (let ((shape ((caddr entry) exprs))) (and shape (expr->string shape)))
            (expr->string ((cadddr entry) exprs)))))
  (test "a comparison of two characters, or of three, expands" '(#t #t #t #t)
        (list (expands? 'char=? 2) (expands? 'char<? 2) (expands? 'char<=? 3) (expands? 'char>=? 3)))
  (test "but not of one, or of four, which the primitive takes" '(#f #f)
        (list (expands? 'char<? 1) (expands? 'char<? 4)))
  (test "two characters are equal as one object, when both are characters"
        '("a instanceof R.Char && b instanceof R.Char" "a === b")
        (texts 'char=? '(a b)))
  (test "and ordered by their code points"
        '("a instanceof R.Char && b instanceof R.Char" "a.codePoint < b.codePoint")
        (texts 'char<? '(a b)))
  (test "three, each pair in turn"
        '("a instanceof R.Char && b instanceof R.Char && c instanceof R.Char"
          "a.codePoint <= b.codePoint && b.codePoint <= c.codePoint")
        (texts 'char<=? '(a b c)))
  (test "a character's code point" '("a instanceof R.Char" "a.codePoint") (texts 'char->integer '(a)))
  (test "what a value is, a test of its type for any value"
        '((#f "a instanceof R.Char") (#f "a instanceof R.SchemeSymbol")
          (#f "typeof a === 'string' || a instanceof R.SchemeString") (#f "Array.isArray(a)")
          (#f "typeof a === 'boolean'") (#f "typeof a === 'function'"))
        (map (lambda (name) (texts name '(a))) '(char? symbol? string? vector? boolean? procedure?))))

;; An arithmetic expansion's fast path is taken when both operands are exact
;; integers or both are inexact reals, which are JavaScript `bigint` and
;; `number`: for either pair the JavaScript operator computes what the numeric
;; tower would. Any other pair -- mixed exactness, a rational, a complex, a
;; wrong type -- takes the primitive.
(test-group "inline - arithmetic on two JavaScript numbers"
  ;; An exact integer in the safe range and a non-integral inexact real are
  ;; JavaScript numbers (src/core/interpreter/number_representation.js).
  (define locals '((local a #f #f) (local b #f #f)))
  (define (expansion name nodes)
    (let* ((entry (inline-expansion name nodes))
           (value (cadddr entry)))
      (list ((caddr entry) (list (js 's_a) (js 's_b)))
            (car value)
            (expr->string ((cdr value) (list (js 's_a) (js 's_b)) "$h" nodes)))))
  (test "each is guarded only on its binding, and names the runtime's operation"
        '((#f $add) (#f $sub) (#f $mul) (#f $lt) (#f $numEq))
        (map (lambda (name) (list (car (expansion name locals)) (cadr (expansion name locals))))
             '(+ - * < =)))
  (test "a sum is the operator for two integers of 32 bits, or for two numbers whose sum needs no deciding, else the runtime's"
        (string-append "(typeof s_a === 'number' && typeof s_b === 'number'"
                       " && (((s_a | 0) === s_a && (s_b | 0) === s_b)"
                       " || ((!Number.isInteger((s_a + s_b))"
                       " || (Number.isSafeInteger((s_a + s_b)) && Number.isInteger(s_a) && Number.isInteger(s_b))))))"
                       " ? (s_a + s_b) : $h(s_a, s_b)")
        (caddr (expansion '+ locals)))
  (test "against a constant of 32 bits, only the other operand is tested" #t
        (let ((text (caddr (expansion '- '((local a #f #f) (const 1))))))
          (and (string-prefix? "(typeof s_a === 'number' && (((s_a | 0) === s_a) || (" text) #t)))
  (test "the general test asks nothing of a safe exact integer constant" '(#f #f)
        (let ((text (caddr (expansion '- '((local a #f #f) (const 1))))))
          (list (and (string-contains text "typeof s_b") #t) (and (string-contains text "Number.isInteger(s_b)") #t))))
  (test "a constant beyond 32 bits is not taken for one" #f
        (and (string-contains (caddr (expansion '+ '((local a #f #f) (const 4294967296)))) "| 0") #t))
  (test "nor is a product, which of two integers of 32 bits may be beyond the safe range" #f
        (and (string-contains (caddr (expansion '* locals)) "| 0") #t))
  (test "a product of zero is the runtime's, which makes it exact zero" #t
        (and (string-contains (caddr (expansion '* locals)) "(s_a * s_b) !== 0") #t))
  (test "a comparison is the operator on two numbers"
        "(typeof s_a === 'number' && typeof s_b === 'number') ? s_a < s_b : $h(s_a, s_b)"
        (caddr (expansion '< locals)))
  (test "numeric equality is ===, which agrees on NaN"
        "(typeof s_a === 'number' && typeof s_b === 'number') ? s_a === s_b : $h(s_a, s_b)"
        (caddr (expansion '= locals)))
  (test "against an inexact constant, its double and the other's, a number's or a box's, the result boxed if integral"
        (string-append "(typeof s_a === 'number' ? R.inexactReal(s_a * (2))"
                       " : s_a instanceof R.Flonum ? R.inexactReal(s_a.value * (2)) : $h(s_a, s_b))")
        (caddr (expansion '* '((local a #f #f) (const 2.)))))
  (test "the constant on the left"
        (string-append "(typeof s_b === 'number' ? R.inexactReal((1) - s_b)"
                       " : s_b instanceof R.Flonum ? R.inexactReal((1) - s_b.value) : $h(s_a, s_b))")
        (caddr (expansion '- '((const 1.) (local b #f #f)))))
  (test "a constant that is not an integer"
        (string-append "(typeof s_a === 'number' ? R.inexactReal(s_a + (" (js-number .5) "))"
                       " : s_a instanceof R.Flonum ? R.inexactReal(s_a.value + (" (js-number .5) ")) : $h(s_a, s_b))")
        (caddr (expansion '+ '((local a #f #f) (const .5)))))
  (test "two inexact constants" "R.inexactReal((1) + (2))"
        (caddr (expansion '+ '((const 1.) (const 2.)))))
  (test "a comparison against an inexact constant"
        "(typeof s_a === 'number' ? s_a < (2) : s_a instanceof R.Flonum ? s_a.value < (2) : $h(s_a, s_b))"
        (caddr (expansion '< '((local a #f #f) (const 2.)))))
  (test "a comparison of two inexact constants" "(1) === (2)"
        (caddr (expansion '= '((const 1.) (const 2.)))))
  (test "an exact constant is an operand like any other"
        (string-append "(typeof s_a === 'number' && typeof s_b === 'number') ? s_a < s_b : $h(s_a, s_b)")
        (caddr (expansion '< '((local a #f #f) (const 2))))))

;; Vectors are JavaScript arrays. A read and a write are inline where the
;; vector is an array and the index an exact integer inside it, each site with
;; V8's record of its own arrays. Any other operand goes to the primitive, so
;; every error is still the primitive's.
(test-group "inline - vector access"
  (define (entry-of name args)
    (inline-expansion name (map (lambda (a) (list 'local a #f #f)) args)))
  (define (parts name args)
    (let* ((entry (entry-of name args))
           (test ((caddr entry) (map js args))))
      (list (and test (expr->string test))
            (expr->string ((cadddr entry) (map js args))))))
  (test "vector-ref reads the array, where it is one and the index inside it"
        '("Array.isArray(v) && typeof i === 'number' && (i >>> 0) === i && i < v.length" "v[i]")
        (parts 'vector-ref '(v i)))
  (test "vector-set! writes the array, where it is one and the index inside it"
        '("Array.isArray(v) && typeof i === 'number' && (i >>> 0) === i && i < v.length" "(v[i] = x, null)")
        (parts 'vector-set! '(v i x)))
  (test "a read calls the primitive with the operands where the test fails"
        #t
        (let ((source (car (generate-unit (lowered-ir (lower-lambda '(lambda (v) #f #f (app (var vector-ref) ((var v) (lit 0))))))
                                          '(vector-ref) '() "f" '(vector-ref)))))
          (and (string-contains source "Array.isArray(v) && 0 < v.length") #t)))
  (test "a write calls the primitive with the operands where the test fails"
        #t
        (let ((source (car (generate-unit (lowered-ir (lower-lambda '(lambda (v) #f #f (app (var vector-set!) ((var v) (lit 0) (lit 1))))))
                                          '(vector-set!) '() "f" '(vector-set!)))))
          (and (string-contains source "(Array.isArray(v) && 0 < v.length) ? ((v[0] = 1, null)) : R.callBinding((C0.v ?? G0()), [v, 0, 1])") #t)))
  (test "vector-length needs an array and is inline" '("Array.isArray(v)" "v.length")
        (parts 'vector-length '(v)))
  ;; `1.car` does not parse, and a JavaScript rejection is no procedure.
  (test "a number written out is in parentheses where a property of it is read"
        '(#t #t #t)
        (map (lambda (name operand property)
               (let ((source (car (generate-unit (lowered-ir (lower-lambda `(lambda () #f #f (app (var ,name) ((lit ,operand))))))
                                                 (list name) '() "f" (list name)))))
                 (and (string-contains source (string-append "(" (number->string operand) ")." property)) #t)))
             '(car cdr vector-length) '(1 -2 5) '("car" "cdr" "length")))
  (test "a write needs no helper of the runtime"
        #f
        (let ((source (car (generate-unit (lowered-ir (lower-lambda '(lambda (v) #f #f (app (var vector-set!) ((var v) (lit 0) (lit 1))))))
                                          '(vector-set!) '() "f" '(vector-set!)))))
          (and (string-contains source "vectorSet") #t))))

;; Exact division divides two integers held as numbers inline, the quotient as
;; their division truncated rather than with `%`, which JavaScriptCore in
;; Safari computes on doubles by calling `fmod`: by `| 0` where both are 32-bit
;; integers and the quotient fits, by `Math.trunc` otherwise. `exact-integer?`
;; is two of JavaScript's own questions, of any value. The answers are checked
;; in both tiers by tests/tiers/exact_division_tests.scm and
;; tests/tiers/exact_integer_tests.scm.
(test-group "inline - exact division, and exact-integer?"
  (define (entry-of name args)
    (inline-expansion name (map (lambda (a) (list 'local a #f #f)) args)))
  (define (parts name args)
    (let* ((entry (entry-of name args))
           (test ((caddr entry) (map js args))))
      (list (and test (expr->string test))
            (expr->string ((cadddr entry) (map js args))))))
  (test "a quotient is the division truncated, with no %"
        '("typeof a === 'number' && typeof b === 'number' && Number.isInteger(a) && Number.isInteger(b) && b !== 0"
          "((a | 0) === a && (b | 0) === b && a !== -2147483648 ? (a / b) | 0 : Math.trunc(a / b) + 0)")
        (parts 'quotient '(a b)))
  (test "exact-integer? needs no test and calls nothing"
        '(#f "(typeof x === 'number' ? Number.isInteger(x) : typeof x === 'bigint')")
        (parts 'exact-integer? '(x))))

;; Signs and parities are inline for a real held as a JavaScript number or an
;; inexact integer's box, on its double, and parity for an integer held either
;; way, its lowest bit; any other operand goes to the primitive. The answers are checked in both tiers by
;; tests/tiers/numeric_predicate_tests.scm.
(test-group "inline - signs and parities"
  (define (entry-of name args)
    (inline-expansion name (map (lambda (a) (list 'local a #f #f)) args)))
  (define (parts name)
    (let* ((entry (entry-of name '(x)))
           (test ((caddr entry) (list (js "x")))))
      (list (and test (expr->string test))
            (expr->string ((cadddr entry) (list (js "x")))))))
  (define number-or-box "typeof x === 'number' || x instanceof R.Flonum")
  (define integer-or-box "Number.isInteger(x) || x instanceof R.Flonum")
  (define double "(typeof x === 'number' ? x : x.value)")
  (test "signs compare a number's or a box's double with zero"
        (list (list number-or-box (string-append double " === 0"))
              (list number-or-box (string-append double " > 0"))
              (list number-or-box (string-append double " < 0")))
        (map parts '(zero? positive? negative?)))
  (test "parities read the lowest bit of an integer held as a number or a box"
        (list (list integer-or-box (string-append "(" double " & 1) !== 0"))
              (list integer-or-box (string-append "(" double " & 1) === 0")))
        (map parts '(odd? even?)))
  (test "any other operand calls the primitive" #t
        (let ((source (car (generate-unit (lowered-ir (lower-lambda '(lambda (x) #f #f (app (var odd?) ((var x))))))
                                          '(odd?) '() "f" '(odd?)))))
          (and (string-contains source "(Number.isInteger(x) || x instanceof R.Flonum) ? (((typeof x === 'number' ? x : x.value) & 1) !== 0) : R.callBinding(") #t))))

;; `+`, `-` and `*` of more than two operands are the two-operand expansion
;; folded from the left, where every operand is a JavaScript number or an
;; inexact integer's box and the name still the primitive's; otherwise the primitive, called with all of them, so an
;; error names a wrong operand by its place among all. The answers are checked
;; in both tiers by tests/tiers/variadic_arithmetic_tests.scm.
(test-group "inline - arithmetic of more than two operands"
  (define (source-of operator operands fixed)
    (car (generate-unit (lowered-ir (lower-lambda `(lambda (a b c d) #f #f (app (var ,operator) ,operands))))
                        (list operator) '() "f" (list operator) #f #f '() fixed)))
  (define (contains? text part) (and (string-contains text part) #t))
  (define abc '((var a) (var b) (var c)))
  (test "folded where every operand is a number or a box" #t
        (contains? (source-of '+ abc '()) "(typeof a === 'number' || a instanceof R.Flonum) && (typeof b === 'number' || b instanceof R.Flonum) && (typeof c === 'number' || c instanceof R.Flonum)"))
  (test "and the name still the primitive's" #t
        (contains? (source-of '+ abc '()) "(W0.intact || "))
  (test "otherwise the primitive, with every operand" #t
        (contains? (source-of '+ abc '()) "R.callBinding((C0.v ?? G0()), [a, b, c])"))
  (test "where the name is fixed, only the operands are tested" '(#f #t #t)
        (let ((text (source-of '+ abc '(+))))
          (list (contains? text "W0.intact")
                (contains? text "(typeof a === 'number' || a instanceof R.Flonum) && (typeof b === 'number' || b instanceof R.Flonum) && (typeof c === 'number' || c instanceof R.Flonum)")
                (contains? text "R.callBinding("))))
  (test "a difference of four" #t
        (contains? (source-of '- '((var a) (var b) (var c) (var d)) '(-)) "[a, b, c, d]"))
  (test "and a product" #t
        (contains? (source-of '* abc '(*)) "(typeof a === 'number' || a instanceof R.Flonum) && (typeof b === 'number' || b instanceof R.Flonum) && (typeof c === 'number' || c instanceof R.Flonum)"))
  (test "a number constant is not tested" '(#t #f)
        (let ((text (source-of '+ '((var a) (lit 1) (lit 2.5)) '(+))))
          (list (contains? text "typeof a === 'number'") (contains? text "typeof 1"))))
  (test "an operand that is a constant but no number is not folded" #f
        (contains? (source-of '+ '((var a) (lit x) (var b)) '(+)) "typeof a === 'number'"))
  (test "two operands are the expansion as before, with no call" #f
        (contains? (source-of '+ '((var a) (var b)) '(+)) "R.callBinding("))
  ;; The resumable form resumes after a call among the operands into the
  ;; fold, whose arms are blocks of its own there; the frames the fast form
  ;; saves must hold what they read, which the build checks of every
  ;; procedure, and this checks from here on.
  (check-resumable-frames!)
  (test "a call among the operands, its frames holding what the fold reads" #t
        (string? (car (generate-unit (lowered-ir (lower-lambda '(lambda (a) #f #f
                                                                  (app (var +) ((lit 1) (app (var g) ((var a)))
                                                                                (app (var g) ((var a))))))))
                                     '(+ g) '() "f" '(+))))))

;; A tail call to anything but the procedure itself is made directly while
;; compiled frames have room left on the stack, and returned to the trampoline as
;; a `TailCall` otherwise. Room is in stack rather than calls: each procedure
;; takes the size of its own frame from the room it is entered with.
(test-group "emit - tail calls between procedures"
  (define (unit-source ast globals)
    (car (generate-unit (lowered-ir (lower-lambda ast)) globals '() "f" '())))
  (define (position source text) (string-contains source text))
  ;; (lambda (x) (g x))
  (define small (unit-source '(lambda (x) #f #f (app (var g) ((var x)))) '(g)))
  (test "the call is made directly, leaving the callee this procedure's room" #t
        (and (string-contains small "$stack.room = $d; return $t") #t))
  (test "or else returned to the trampoline" #t (and (string-contains small "return $tailCall($t") #t))
  (test "the room is tested before the callee, which a call with none need not load" #t
        (< (position small "$d > 0 &&") (position small "?.[$PRIM] !== undefined) {")))
  ;; A mark is `true` or a lambda's descriptor, an object: V8 tests the truth
  ;; of a value that is sometimes an object more slowly than its identity.
  (test "the callee's mark is tested against undefined, not for its truth" #f
        (and (string-contains small "?.[$PRIM]) {") #t))
  (test "a procedure that only tail-calls never moves its frames" #f
        (and (string-contains small "$stack.flushable") #t))
  (test "the procedure declares the room, the marker it tests and the fallback" #t
        (and (string-contains small "$stack = R.stack")
             (string-contains small "$PRIM = R.SCHEME_PRIMITIVE")
             (string-contains small "$tailCall = R.tailCall")
             #t)))

;; Compiled frames are on the JavaScript stack, which holds a few thousand of
;; them. So a procedure that calls takes its frame from the room it is entered
;; with, stores what is left for each callee, and when entered with none moves
;; the compiled frames beneath it to the interpreter's heap stack instead of
;; running.
(test-group "emit - room on the stack, and moving frames to the heap"
  (define (unit-source ast globals)
    (car (generate-unit (lowered-ir (lower-lambda ast)) globals '() "f" '())))
  (define (number-after source marker)
    (let ((start (+ (string-contains source marker) (string-length marker))))
      (let scan ((end start))
        (if (char-numeric? (string-ref source end))
            (scan (+ end 1))
            (string->number (substring source start end))))))
  (define (count-of source text)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains source text from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  ;; (lambda (x) (g x) (g x) 1): two calls whose values are discarded.
  (define calls
    (unit-source '(lambda (x) #f #f (seq ((app (var g) ((var x))) (app (var g) ((var x))) (lit 1))))
                 '(g)))
  ;; The same with six more calls, whose frame is larger.
  (define more
    (unit-source `(lambda (x) #f #f (seq (,@(make-list 8 '(app (var g) ((var x)))) (lit 1)))) '(g)))
  ;; (lambda (x) x): calls nothing.
  (define leaf (unit-source '(lambda (x) #f #f (var x)) '()))
  ;; (lambda (a . r) (g a) 1): a rest parameter.
  (define rest (unit-source '(lambda (a) r #f (seq ((app (var g) ((var a))) (lit 1)))) '(g)))
  (test "a procedure that calls takes its frame from the room it is entered with" #t
        (and (string-contains calls "const $d = $stack.room - ") #t))
  (test "a larger frame takes more" #t
        (> (number-after more "const $d = $stack.room - ") (number-after calls "const $d = $stack.room - ")))
  (test "every call stores the room it leaves for its callee, in both forms" 4
        (count-of calls "$stack.room = $d;\n"))
  (test "and gives it to each step of a pending tail call" #t
        (and (string-contains calls "$settle($t") (string-contains calls ", $d); if ($t") #t))
  (test "entered with no room, the fast form moves the frames beneath it, passing its arguments" #t
        (and (string-contains calls "if ($d < 0 && $stack.flushable && $stack.room < $stack.limit) return $flush($proc$js, [x]);") #t))
  (test "the resumable form never does" 1 (count-of calls "$stack.flushable"))
  (test "a rest parameter is passed on as it arrived" #t
        (and (string-contains rest "return $flush($proc$js, [a, ...r$raw]);") #t))
  (test "and its arguments, which arrive on the stack, take room too" #t
        (and (string-contains rest " - r$raw.length;") #t))
  (test "a procedure that calls nothing takes no room" #f (and (string-contains leaf "$d") #t)))

;; A call whose value is wanted calls the callee directly, and JavaScript's
;; own complaint about calling what is not a function names a temporary --
;; "$t0 is not a function" -- where the interpreter says "application: not a
;; procedure". So the callee is tested first, which also keeps the raw entry
;; from being read off the empty list, JavaScript `null`.
;; A callee may answer with something other than a value: a pending tail call
;; it could not make for want of room, or the sentinel that has the frames
;; beneath a capture, or a move to the heap, record themselves. Telling either
;; from a value at every call was a test of the value's class and a comparison,
;; which made a call 1.10 times as slow as with neither; whatever answers so
;; says so on the stack's record (`compiledStack.unsettled` in
;; src/core/interpreter/unwind.js), and a call looks at nothing else until it
;; does.
(test-group "emit - what a callee answers with other than a value"
  (define (unit-source ast globals)
    (car (generate-unit (lowered-ir (lower-lambda ast)) globals '() "f" '())))
  (define (count-of source text)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains source text from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  ;; (lambda (x) (g (g x))): a call whose value is used.
  (define call (unit-source '(lambda (x) #f #f (app (var g) ((app (var g) ((var x)))))) '(g)))
  (test "each form tests the stack's record once after the call, and nothing else" 2
        (count-of call "if ($stack.unsettled) { "))
  (test "not the value's class" 0 (count-of call "instanceof $TailCall"))
  (test "then settles the value, giving each pending step the room it leaves" 2
        (count-of call " = $settle($t"))
  (test "and only then suspends on the sentinel, in both forms" #t
        (let ((settle (string-contains call "$settle($t"))
              (sentinel (string-contains call "=== $UNWIND) {")))
          (and settle sentinel (< settle sentinel))))
  (test "the sentinel's test is inside the record's, after the settling" 2
        (count-of call ", $d); if ($t"))
  (test "which the procedure declares" #t
        (and (string-contains call "$settle = R.settleAt") #t)))

(test-group "emit - a call to a value that is not a procedure"
  (define (unit-source ast globals)
    (car (generate-unit (lowered-ir (lower-lambda ast)) globals '() "f" '())))
  (define (count-of source text)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains source text from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  ;; (lambda (x) (x 1) 2): a call whose value is discarded.
  (define call (unit-source '(lambda (x) #f #f (seq ((app (var x) ((lit 1))) (lit 2)))) '()))
  (test "a callee that is not a function is reported as the interpreter reports it, in both forms" 2
        (count-of call "if (typeof $t0 !== 'function') $notProc($t0);"))
  (test "before its raw entry is read" #t
        (< (string-contains call "$notProc($t0)") (string-contains call "[$RAW];")))
  (test "which the procedure declares" #t
        (and (string-contains call "$notProc = R.notAProcedure") #t))
  (test "and the call itself is made through the raw entry, directly, or through $foreign" 2
        (count-of call "[$PRIM] ? $t")))

;; A callee with no raw entry is a primitive or a compiled procedure, which
;; takes Scheme values and is called directly, or a JavaScript function, which
;; is called as the interpreter calls one -- its arguments converted -- through
;; `$foreign`.
(test-group "emit - a call to a JavaScript function"
  (define (unit-source ast globals)
    (car (generate-unit (lowered-ir (lower-lambda ast)) globals '() "f" '())))
  (define call (unit-source '(lambda (x) #f #f (seq ((app (var x) ((lit 1))) (lit 2)))) '()))
  (test "goes through $foreign" #t (and (string-contains call "$foreign($t0, [") #t))
  (test "which the procedure declares" #t (and (string-contains call "$foreign = R.callForeign") #t)))

;; A lambda that reads `this` takes its receiver as it is entered, and each
;; read checks that there was one (`R.thisAt`, `R.thisOf` in
;; src/compiler/runtime.js). Neither calls Scheme, captures or returns a
;; pending tail call, so each is a plain JavaScript call: no callee tested, no
;; room stored, no place to suspend.
(test-group "emit - reading this"
  (define (unit-source ast)
    (car (generate-unit (lowered-ir (lower-lambda ast)) '() '() "f" '())))
  (define (count-of source text)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains source text from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  ;; (lambda () this)
  (define reads (unit-source '(lambda () #f #f (var this))))
  (test "the receiver is taken as the procedure is entered, in both forms" 2 (count-of reads "R.thisAt()"))
  (test "and read through the runtime's check" #t (and (string-contains reads "R.thisOf(") #t))
  (test "each a plain call, not a call of what might not be a procedure" #f
        (and (string-contains reads "$notProc") #t))
  (test "so a procedure that calls nothing else takes no room" #f (and (string-contains reads "$d") #t)))

;; `(o.m a)` reads the method at a site of its own and calls it through the
;; runtime's helper for its count of arguments (`invoke1` in
;; src/compiler/runtime.js), which calls a method that is a compiled procedure
;; -- a `define-class` method the tier compiled -- as compiled code calls one.
;; So the call is a call site of the procedure making it: it stores the room it
;; leaves first, and may suspend after.
(test-group "emit - a method's call"
  (define (unit-source ast)
    (car (generate-unit (lowered-ir (lower-lambda ast)) '(js-invoke) '() "f" '(js-invoke))))
  (define (count-of source text)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains source text from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  ;; (lambda (o) (o.m 1) 2)
  (define call
    (unit-source '(lambda (o) #f #f (seq ((app (var js-invoke) ((var o) (lit "m") (lit 1))) (lit 2))))))
  (test "the method is read at the call, and called by the helper of its count of arguments" #t
        (and (string-contains call "$invoke1(o, o.m, 1)") #t))
  (test "the procedure takes its frame from the room it is entered with" #t
        (and (string-contains call "const $d = $stack.room - ") #t))
  (test "and stores the room it leaves before the call, in both forms" 2
        (count-of call "$stack.room = $d;"))
  (test "a place the fast form suspends at" #t
        (and (string-contains call "return $UNWIND; }") #t)))

;; Operands are evaluated left to right, the procedure first, as the
;; interpreter evaluates them: a global read or a boxed local's read written
;; into the call itself would happen after every operand to its right, and see
;; what they assign.
(test-group "emit - operands in order"
  (define (unit-source ast globals)
    (car (generate-unit (lowered-ir (lower-lambda ast)) globals '() "f" '())))
  (define (position source text) (string-contains source text))
  ;; (lambda () (g (h))): the procedure is a global, the argument a call.
  (define nested (unit-source '(lambda () #f #f (app (var g) ((app (var h) ())))) '(g h)))
  ;; (lambda () (g k (h))): a global operand before a call.
  (define global-first (unit-source '(lambda () #f #f (app (var g) ((var k) (app (var h) ())))) '(g h k)))
  ;; (lambda (x) (g x 1)): nothing after the operands can change them.
  (define settled (unit-source '(lambda (x) #f #f (app (var g) ((var x) (lit 1)))) '(g)))
  (define (count-of source text)
    (let loop ((from 0) (n 0))
      (let ((at (string-contains source text from)))
        (if at (loop (+ at 1) (+ n 1)) n))))
  (test "the procedure is read before its argument's call is made" #t
        (< (position nested "= (C0.v ?? G0());") (position nested "(C1.v ?? G1())")))
  (test "a global operand is read before a later operand's call" #t
        (< (position global-first "= (C2.v ?? G2());") (position global-first "(C1.v ?? G1())")))
  (test "operands nothing can change are not copied" 0
        (count-of settled "= x;")))

;; A loop whose variables provably stay inexact runs on raw doubles first,
;; before the ordinary loop, when they arrive inexact; boxes, where an
;; inexact real is an integer (src/core/interpreter/number_representation.js),
;; are made only where a value leaves it. The answers are checked in both tiers
;; by tests/tiers/double_loop_tests.scm.
(test-group "emit - loops on raw doubles"
  (define (source-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '(+ - * < > = vector-ref)))))
  ;; A local is named as it was written; where a procedure binds a name
  ;; again, the later binding's name has a suffix, which a pattern leaves out.
  (define (contains? text part) (and (string-contains text part) #t))
  (define summing
    (source-of '(define (f n) (let loop ((i n) (acc 0.)) (if (< i 0.) acc (loop (- i 1.) (+ i acc)))))))
  (test "a loop over doubles is run on them, raw" #t (contains? summing "$doubles"))
  (test "entered only when its variables arrive inexact" #t
        (contains? summing "instanceof R.Flonum"))
  (test "its arithmetic is JavaScript's, with no test" #t
        (contains? summing " + acc_double"))
  (test "and a value leaving it is boxed" #t
        (contains? summing "return R.inexactReal(acc_double"))
  (test "it leaves at the head of an iteration if an operator is rebound, on a test that is JavaScript's" #t
        (contains? summing ".intact)) { break $leave"))
  ;; A box made, or any call made, in a branch of the loop keeps V8 from
  ;; holding the loop's variables raw: such a loop took 6.6 ns an iteration
  ;; against 0.9.
  (test "and boxes its variables after the loop, not in it" #t
        (< (string-contains summing "return R.inexactReal(acc_double")
           (string-contains summing "i = R.inexactReal(i_double)")))
  ;; Its own, so that JavaScriptCore, which predicts a variable's type from
  ;; every use of it, does not take a raw double for what the ordinary loop
  ;; holds boxed (see the same test of loops on small integers).
  (test "its variables are its own, the ordinary loop's given theirs boxed only when it leaves" '(#t #f)
        (list (contains? summing "acc = R.inexactReal(acc_double);")
              (contains? summing "acc = +(")))
  (test "it leaves by a break, and makes what it returns after the loop" #t
        (< (string-contains summing "continue $doubles")
           (string-contains summing "return R.inexactReal(acc")))
  (test "several ways out are told apart after the loop" #t
        (contains? (source-of '(define (f x)
                                 (let loop ((x x) (k 0))
                                   (cond ((> x 100.) x) ((= k 10) (* x -1.)) (else (loop (* x 2.) (+ k 1)))))))
                   " === 0) { return R.inexactReal(x"))
  (test "a loop counting exactly is not" #f
        (contains? (source-of '(define (f n) (let loop ((i n) (acc 0)) (if (< i 0) acc (loop (- i 1) (+ i acc))))))
                   "$doubles"))
  (test "nor one that calls a procedure, where a continuation could be captured" #f
        (contains? (source-of '(define (f n g) (let loop ((x n)) (if (< x 0.) x (loop (- (g x) 1.))))))
                   "$doubles"))
  ;; Unboxed so that the engine takes the result for a number: JavaScriptCore
  ;; predicts the conditional's value from both arms, one of which has only
  ;; ever seen a box, and compared the loop's doubles by its generic path,
  ;; `sumfp` in benchmarks/r7rs/src 4.7 times as long as with the `+`.
  (test "its variables unboxed as it is entered, a number to the engine" #t
        (contains? summing "i_double = +(typeof i === 'number' ? i : i.value);"))
  (test "a loop reading a double bound outside it holds that raw too, the local left as it was" '(#t #f)
        (let ((source (source-of '(define (f c) (let loop ((z c) (k 0)) (if (= k 3) z (loop (+ (* 2. (* z z)) c) (+ k 1))))))))
          (list (contains? source "c_double = +(typeof c === 'number' ? c :")
                (contains? source "c = R.inexactReal("))))
  (test "a let inside it holding a raw double holds it in a variable of the copy's own" #t
        (contains? (source-of '(define (f c)
                                 (let loop ((z 0.) (k 0))
                                   (if (= k 64) k (let ((zz (* z z))) (if (> zz 4.) k (loop (+ zz c) (+ k 1))))))))
                   "zz_double = (z_double * z_double);"))
  (test "a loop with no inexact constant, whose variables could be doubles only if they arrived so, is not" #f
        (contains? (source-of '(define (f c) (let loop ((z c) (k 0)) (if (= k 3) z (loop (+ (* z z) c) (+ k 1))))))
                   "$doubles"))
  (test "but not an exact bound it only compares with" #f
        (contains? (source-of '(define (f n) (let loop ((x 0.) (i 0)) (if (= i n) x (loop (+ x 1.) (+ i 1))))))
                   "'number' ? n :"))
  ;; A bound the loop compares a double with is held in a double of the copy's
  ;; own, made as it is entered, so the comparison is JavaScript's: the local
  ;; itself, held raw, would fail the entry test whenever it is exact, and
  ;; boxed again after the loop would come back inexact.
  (test "a bound given to it, compared with a double, is held in a double of the copy's own, exact or not"
        '(#t #t #f #t)
        (let ((source (source-of '(define (f c limit)
                                    (let loop ((z 0.) (k 0))
                                      (if (= k 64) k (if (> z limit) k (loop (+ (* z z) c) (+ k 1)))))))))
          (map (lambda (part) (contains? source part))
               '("(typeof limit === 'number' || limit instanceof R.Flonum)"
                 "= +(typeof limit === 'number' ? limit : limit.value);"
                 "limit = typeof limit === 'number'"
                 "(z_double > $u")))))

;; A procedure that only computes, on inexact reals, has a second entry on raw
;; doubles: entered from its head where it does more than one operation on
;; them or calls a procedure, and kept on the procedure for other procedures'
;; entries to call. Its inexact values are JavaScript numbers there, a value
;; read where one was wanted taken for one only if it is inexact. The answers
;; are checked in both tiers by tests/tiers/double_procedure_tests.scm and
;; tests/tiers/raw_entry_tests.scm.
(test-group "emit - procedures on raw doubles"
  (define (source-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f"
                          '(+ - * / < > = vector-ref vector-set! vector sqrt negative?)))))
  (define (contains? text part) (and (string-contains text part) #t))
  (define fib (source-of '(define (fib n) (if (< n 2.) n (+ (fib (- n 1.)) (fib (- n 2.)))))))
  (test "a procedure whose every value is inexact has an entry on raw doubles" #t (contains? fib "$proc$d"))
  (test "entered when its arguments arrive inexact and the global still holds it" '(#t #t)
        (map (lambda (part) (contains? fib part)) '("n instanceof R.Flonum" "=== $proc$js || ")))
  (test "its result boxed once, where it leaves" #t (contains? fib "R.inexactReal($proc$d("))
  (test "its arguments unboxed, a number to the engine" #t
        (contains? fib "$proc$d(+(typeof n === 'number' ? n : n.value), "))
  (test "its arithmetic and comparisons JavaScript's, its calls to itself direct" '(#t #t #t)
        (map (lambda (part) (contains? fib part)) '("(n < (2))" "(n - (1))" "+ $proc$d(")))
  (test "and kept on the procedure, for other entries on raw doubles to call" #t
        (contains? fib "$proc$js.$raw1 = $proc$x;"))
  (test "a tail call to itself loops" #t
        (contains? (source-of '(define (count x limit) (if (> x limit) x (count (+ x 1.) limit))))
                   "continue $raw"))
  (define norm
    (source-of '(define (norm v)
                  (sqrt (+ (* (vector-ref v 0) (vector-ref v 0)) (* (vector-ref v 1) (vector-ref v 1)))))))
  (test "one reading its values from a vector, taking each for an inexact real" '(#t #t #t)
        (map (lambda (part) (contains? norm part)) '("$proc$d(v, " "R.rawDouble(" "R.rawSqrt(")))
  (test "where what it reads is not, the read fails the entry" #t (contains? norm ": R.rawMiss()"))
  ;; A head written in the fast form made `(define (mid a b) (* (+ a b) .5))`
  ;; too large for V8 to inline into its callers, and a loop calling it with
  ;; exact integers 1.32 times as slow.
  (test "the fast form tests the arguments it holds raw, and makes the attempt out of line" '(#t #t #t)
        (map (lambda (part) (contains? fib part))
             '("if ((typeof n === 'number' ? !Number.isInteger(n) : n instanceof R.Flonum)) {"
               "const $v = $proc$h(n);" "if ($v !== R.rawNo) return $v;")))
  (test "unless calls are skipping the entry, which it counts down itself" #t
        (let ((skip (string-contains fib "$proc$s--;"))
              (call (string-contains fib "const $v = $proc$h(n);")))
          (and skip call (< skip call))))
  (test "the attempt counts its failures and attempts, and skips the entry for a while where too many fail" #t
        (contains? norm "if (++$proc$n >= 16 && $proc$n * 256 > $proc$a) { $proc$n = 0; $proc$a = 0; $proc$s = 1048576; }"))
  (test "counting afresh after each 65536 attempts" #t
        (contains? norm "if (++$proc$a === 65536) { $proc$a = 0; $proc$n = 0; }"))
  (test "after a call that ran out of room, it skips the entry for calls in proportion to that room" '(#t #t)
        (map (lambda (part) (contains? norm part)) '("$proc$s = 4 * $stack.room" "$proc$s--")))
  ;; fib's frame: n, $room, the eight fixed slots, the four values its entry
  ;; computes -- the comparison, the two differences and the sum -- and four
  ;; for its widest call, the sum's.
  (test "a call takes a slot for each value its entry computes" '(#t #t)
        (map (lambda (part) (contains? fib part)) '("if ($room < 18) throw R.rawRoom;" ", $room - 18)")))
  ;; Bound to a local before the first call, the second difference is held
  ;; across it: `fibfp` in benchmarks/r7rs/src ran 1.6% slower.
  (test "a value it uses once is computed where it is used" #t
        (contains? fib "return ($proc$d((n - (1)), $room - 18) + $proc$d((n - (2)), $room - 18));"))
  (test "a value it reads twice it reads once" 1
        (let* ((unit (source-of '(define (f v) (* (+ (vector-ref v 0) 1.) (+ (vector-ref v 0) 2.)))))
               (text (substring unit (string-contains unit "const $proc$d") (string-contains unit "const $proc$x"))))
          (let loop ((from 0) (count 0))
            (cond ((string-contains text "v[0]" from) => (lambda (i) (loop (+ i 1) (+ count 1))))
                  (else count)))))
  (test "a value that may be #f is a raw double or #f there" #t
        (contains? (source-of '(define (root a) (if (negative? a) #f (sqrt (* a -2.))))) "R.fromQ($proc$d("))
  (test "a procedure doing one operation is entered only from other entries" '(#f #t)
        (let ((once (source-of '(define (f x) (* x 2.)))))
          (list (contains? once "R.inexactReal($proc$d(") (contains? once "$proc$js.$raw1 = $proc$x;"))))
  (define calls-g
    (parameterize ((raw-callable-globals '(g)))
      (source-of '(define (f v x) (+ (g (* x 2.) v) 1.)))))
  (test "a call of a procedure the unit knows is made to its entry, the mask naming the raw arguments" #t
        (contains? calls-g "?.$raw2 ?? R.rawCalleeMiss)(1, "))
  (test "and where the procedure has none, the caller's entry is skipped at once" #t
        (contains? calls-g "} else if ($e === R.rawAbsent) {"))
  (test "not a procedure that calls one it does not know" #f
        (contains? (source-of '(define (f n g) (if (< n 2.) n (+ (f (- n 1.) g) (g n))))) "$proc$d"))
  (test "nor one that may return an exact value" #f
        (contains? (source-of '(define (f n) (if (< n 2.) 1 (+ (f (- n 1.)) (f (- n 2.)))))) "$proc$d"))
  (test "nor one that writes a vector" #f
        (contains? (source-of '(define (f v x) (vector-set! v 0 (* x 2.)) (* x 3.))) "$proc$d"))
  ;; Its every value could be inexact only if its arguments were: the test as
  ;; it is entered would fail on every call, and cost `fib` in
  ;; benchmarks/r7rs/src 13% built ahead of time.
  (test "nor one with no inexact constant" #f
        (contains? (source-of '(define (fib n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))) "$proc$d"))
  ;; The tier compiles with ways back to a procedure's closure; the entry on
  ;; raw doubles is made after the way back, and the global's holding the
  ;; procedure fails once its closure runs interpreted again.
  (test "and in a unit with ways back, after the way back" #t
        (let* ((lowered (lower-lambda (analyze-lambda '(define (fib n) (if (< n 2.) n (+ (fib (- n 1.)) (fib (- n 2.))))))))
               (source (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                                           (lowered-library-globals lowered) "fib" '(+ - * < > =) 'fallback))))
          (and (string-contains source "$proc$d")
               (< (string-contains source "$fb.which !== false) return") (string-contains source "$proc$h(n);"))))))

;; The same copy of a loop holds its small integers, those in 32 bits: tested
;; as it is entered and at the head of each iteration, and added, subtracted
;; and compared with JavaScript's operators alone, with no call left in the
;; loop for V8 to keep. The answers are checked in both tiers by
;; tests/tiers/small_loop_tests.scm.
(test-group "emit - loops on small integers"
  (define (source-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '(+ - * < > >= = cons)))))
  (define (contains? text part) (and (string-contains text part) #t))
  (define counting
    (source-of '(define (f n) (let loop ((i n) (acc 0)) (if (< i 0) acc (loop (- i 1) (+ i acc)))))))
  (test "a loop counting exactly is run on its small integers" #t (contains? counting "$smalls"))
  (test "entered only when they arrive small" #t
        (contains? counting "if ((typeof i === 'number' && (i | 0) === i) && (typeof acc === 'number' && (acc | 0) === acc)"))
  (test "leaving at the head of an iteration when one no longer is" #t
        (contains? counting "(typeof acc_small === 'number' && (acc_small | 0) === acc_small))) { break $leave"))
  (test "its arithmetic is JavaScript's, with no test" #t (contains? counting "= (i_small - (1));"))
  (test "and its comparisons" #t (contains? counting "= (i_small < (0));"))
  ;; JavaScriptCore predicts a variable's type from every use of it: sharing
  ;; the ordinary loop's variables, the copy's test at the head of an
  ;; iteration made `sum` in benchmarks/r7rs/src 3.2 times as long wherever
  ;; JavaScriptCore inlined its loop into the caller, in Safari as on the shell.
  (test "its variables are its own, the ordinary loop's given theirs only when it leaves" '(#t #t #f)
        (list (contains? counting "i_small = i | 0;")
              (contains? counting "acc = acc_small;")
              (contains? counting "acc = acc | 0;")))
  ;; A comparison's value in the copy is a JavaScript boolean, which an `if`
  ;; tests as it is: JavaScriptCore did not fuse the comparison with a test of
  ;; it against `false`, and ran `sum` in benchmarks/r7rs/src twice as long.
  (test "an if tests a comparison's value as it is" '(#t #f)
        (list (contains? counting "if ($u0) {") (contains? counting "if ($u0 !== false)")))
  ;; Each in a statement of its own, where a debugger stepping through the
  ;; copy stops as it does in the ordinary loop (tests/devtools/stepping_tests.js).
  (test "returning from inside the loop, as the ordinary loop does" #t
        (< (string-contains counting "return acc_small") (string-contains counting "continue $smalls")))
  (test "a counter in a loop on raw doubles is held small there" '(#t #t #t)
        (let ((source (source-of '(define (f c)
                                    (let loop ((z 0.) (k 0))
                                      (if (= k 64) k (if (> z 4.) k (loop (+ (* z z) c) (+ k 1)))))))))
          (map (lambda (part) (contains? source part)) '("$doubles" "(k | 0) === k" "(k_small + (1))"))))
  (test "a variable passed anything else is not held small, and the rest are" '(#t #f)
        (let ((source (source-of '(define (f n) (let loop ((i n) (l '())) (if (< i 0) l (loop (- i 1) (cons i l))))))))
          (list (contains? source "$smalls") (contains? source "(l | 0) === l"))))
  (test "a bound outside the loop it compares with is tested as it is entered" '(#t #t)
        (let ((source (source-of '(define (f n) (let loop ((i 0) (acc 0)) (if (>= i n) acc (loop (+ i 1) (+ acc i))))))))
          (list (contains? source "(n | 0) === n") (contains? source "(i_small >= n)"))))
  ;; Tested, a flonum bound would keep the copy from ever being entered.
  (test "but not one it compares with anything but a small integer" '(#t #t #f)
        (let ((source (source-of '(define (f c limit)
                                    (let loop ((z 0.) (k 0))
                                      (if (= k 64) k (if (> z limit) k (loop (+ (* z z) c) (+ k 1)))))))))
          (map (lambda (part) (contains? source part)) '("$doubles" "(k | 0) === k" "(limit | 0) === limit"))))
  ;; As the loop on complex numbers in `mbrotZ` in benchmarks/r7rs/src: a
  ;; second copy of the rest would cost more than holding the counter gains.
  (test "nor a loop doing arithmetic on anything else" '(#f #f)
        (map (lambda (definition) (contains? (source-of definition) "$smalls"))
             '((define (f n k) (let loop ((i 0) (acc 0)) (if (>= i n) acc (loop (+ i 1) (+ acc (* i k))))))
               (define (f z0 limit)
                 (let loop ((z z0) (c 0))
                   (if (= c 64) c (if (> (* z z) limit) c (loop (+ (* z z) z0) (+ c 1)))))))))
  (test "its variables made 32-bit integers as it is entered, the same values" '(#t #t)
        (map (lambda (part) (contains? counting part)) '("i_small = i | 0;" "acc_small = acc | 0;")))
  (test "nor a loop that calls a procedure" #f
        (contains? (source-of '(define (f n g) (let loop ((i n)) (if (< i 0) i (loop (- (g i) 1))))))
                   "$smalls"))
  (test "nor one with no variable to hold small" #f
        (contains? (source-of '(define (f l) (let loop ((l l) (k 'a)) (if (null? l) k (loop (cdr l) k)))))
                   "$smalls")))

(test-group "emit - loops on complex numbers, as pairs of raw doubles"
  (define (source-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f"
                          '(+ - * < > = real-part imag-part)))))
  (define (contains? text part) (and (string-contains text part) #t))
  ;; How many times a part occurs in a text.
  (define (occurrences text part)
    (let next ((from 0) (n 0))
      (let ((at (string-contains text part from)))
        (if at (next (+ at 1) (+ n 1)) n))))
  ;; The loop of `count` in benchmarks/r7rs/src/mbrotZ.scm, its constants
  ;; written in.
  (define counting
    (source-of '(define (f z0)
                  (let loop ((z z0) (c 0))
                    (if (= c 64)
                        c
                        (let* ((zr (real-part z)) (zi (imag-part z)))
                          (if (> (+ (* zr zr) (* zi zi)) 16.)
                              c
                              (loop (+ (* z z) z0) (+ c 1)))))))))
  (test "a loop over a complex number is run on raw doubles" #t (contains? counting "$doubles"))
  (test "entered when the number arrives an inexact complex, and one bound outside it too" '(#t #t)
        (list (contains? counting "(z instanceof R.Complex && z.exact === false)")
              (contains? counting "(z0 instanceof R.Complex && z0.exact === false)")))
  (test "its parts read as it is entered, numbers to the engine" '(#t #t #t #t)
        (list (contains? counting "z_re_double = +z.real;")
              (contains? counting "z_im_double = +z.imag;")
              (contains? counting "z0_re_double = +z0.real;")
              (contains? counting "z0_im_double = +z0.imag;")))
  ;; `mulComplex` and `addComplex` in src/compiler/runtime.js, which the
  ;; ordinary loop's arithmetic comes to: the same operations in the same
  ;; order give the same doubles.
  (test "a product and a sum, the runtime's arithmetic on the parts, in its order" '(#t #t)
        (list (contains? counting "(((z_re_double * z_re_double) - (z_im_double * z_im_double)) + z0_re_double)")
              (contains? counting "(((z_re_double * z_im_double) + (z_im_double * z_re_double)) + z0_im_double)")))
  (test "a part read is the part" '(#t #t)
        (list (contains? counting "zr_double = z_re_double;")
              (contains? counting "zi_double = z_im_double;")))
  (test "its counter a small integer beside them" #t (contains? counting "c_small = c | 0;"))
  (test "no complex number made but as it leaves" 1 (occurrences counting "new R.Complex("))
  (test "nor the loop itself taken for one, which its calls read" #f (contains? counting "loop_re"))
  (test "leaving, the ordinary loop given the number its parts make" #t
        (contains? counting "z = new R.Complex(z_re_double, z_im_double, false);"))
  ;; Each of `=`, `>`, `+`, `*`, `real-part` and `imag-part`, tested at the
  ;; head of each iteration: the parts are read as a local is, where the
  ;; ordinary loop calls `real-part` and `imag-part`, so they too must still
  ;; be the primitives.
  (test "the operators it does without calling, among them the part readers, intact" 6
        (let* ((at (string-contains counting "if (!("))
               (guard (substring counting at (string-contains counting ")) { break $leave" at))))
          (occurrences guard ".intact")))
  (test "a loop that ends with a part returns that part, made a number after the loop" #t
        (contains? (source-of '(define (f z0 c n)
                                 (let loop ((z z0) (k 0)) (if (= k n) (real-part z) (loop (- (* z z) c) (+ k 1))))))
                   "return R.inexactReal(z_re_double);"))
  (test "not a loop that returns its number" #f
        (contains? (source-of '(define (f z0 c)
                                 (let loop ((z z0) (k 0)) (if (= k 3) z (loop (+ (* z z) c) (+ k 1))))))
                   "z_re_double"))
  (test "nor one that adds a real to it, which the tower does otherwise" #f
        (contains? (source-of '(define (f z0)
                                 (let loop ((z z0) (k 0))
                                   (if (= k 3) (real-part z) (loop (+ (* z z) .5) (+ k 1))))))
                   "z_re_double"))
  (test "nor a variable passed back as it is, which leaves its loop the copy on small integers" '(#f #t)
        (let ((source (source-of '(define (f x) (let loop ((x x) (k 0)) (if (= k 3) k (loop x (+ k 1))))))))
          (list (contains? source "x_re") (contains? source "$smalls"))))
  (test "nor one whose variable starts at an exact constant" #f
        (contains? (source-of '(define (f c)
                                 (let loop ((z 0) (k 0))
                                   (if (= k 3) (real-part z) (loop (+ (* z z) c) (+ k 1))))))
                   "z_re_double"))
  (test "a loop that compares a part with a real bound outside it holds a double of that" #t
        (contains? (source-of '(define (f z0 r)
                                 (let loop ((z z0) (k 0))
                                   (if (> (real-part z) r) k (loop (* z z0) (+ k 1))))))
                   "(z_re_double > $u")))

;; A loop that computes with elements of a vector it writes runs on raw
;; doubles in its copy, which reads each such element first (writes.scm).
(test-group "emit - loops that write vectors, reading first"
  (define (source-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f"
                          '(+ - * < > = vector-ref vector-set!)))))
  (define (contains? text part) (and (string-contains text part) #t))
  ;; How many times a part occurs in a text.
  (define (occurrences text part)
    (let next ((from 0) (n 0))
      (let ((at (string-contains text part from)))
        (if at (next (+ at 1) (+ n 1)) n))))
  ;; The copy of a loop: from the block it leaves to the ordinary loop.
  (define (copy-of text)
    (let ((at (string-contains text "$leave")))
      (if at (substring text at (string-contains text "$loop" at)) "")))
  ;; The innermost loop of `four1` in benchmarks/r7rs/src/fft.scm, ending in
  ;; a call of a procedure, as fft's ends in the next turn of the loop around
  ;; it.
  (define butterflies
    (source-of '(define (f data n mmax wr wi m)
                  (let loop5 ((i m))
                    (if (< i n)
                        (let* ((j (+ i mmax))
                               (tempr (- (* wr (vector-ref data j)) (* wi (vector-ref data (+ j 1)))))
                               (tempi (+ (* wr (vector-ref data (+ j 1))) (* wi (vector-ref data j)))))
                          (vector-set! data j (- (vector-ref data i) tempr))
                          (vector-set! data (+ j 1) (- (vector-ref data (+ i 1)) tempi))
                          (vector-set! data i (+ (vector-ref data i) tempr))
                          (vector-set! data (+ i 1) (+ (vector-ref data (+ i 1)) tempi))
                          (loop5 (+ j mmax)))
                        (g data))))))
  (define copy (copy-of butterflies))
  (test "a loop computing with elements it writes is run on raw doubles" #t (contains? butterflies "$doubles"))
  (test "its eight reads of four elements, each read once, as a double" 4
        (occurrences copy "_double = +(typeof $u"))
  (test "an element read only as an inexact real, raw or a box" #t
        (contains? copy "Number.isInteger($u4) : !($u4 instanceof R.Flonum)) { break $leave1; }"))
  (test "every read before the first write" #t
        (< (string-contains copy "data_4_double = ") (string-contains copy "] = ")))
  (test "a read after a write moved above it where their indices differ, tested as it is entered" '(#t #t #t)
        (list (contains? butterflies "(mmax !== 0)") (contains? butterflies "(mmax !== 1)")
              (contains? butterflies "(mmax !== -1)")))
  (test "an index a sum of small integers, only its range tested" '(#t #t)
        (list (contains? copy "$u3 = (i_small + mmax);")
              (contains? copy "if (!(Array.isArray(data) && $u3 >= 0 && $u3 < data.length)) { break $leave1; }")))
  (test "the reals it multiplies by, bound outside it, tested inexact as it is entered" '(#t #t)
        (list (contains? butterflies "((typeof wr === 'number' && !Number.isInteger(wr)) || wr instanceof R.Flonum)")
              (contains? butterflies "((typeof wi === 'number' && !Number.isInteger(wi)) || wi instanceof R.Flonum)")))
  (test "and held as doubles" '(#t #t)
        (list (contains? butterflies "+(typeof wr === 'number' ? wr : wr.value)")
              (contains? butterflies "+(typeof wi === 'number' ? wi : wi.value)")))
  (test "its arithmetic JavaScript's alone" '(0 0 0)
        (map (lambda (op) (occurrences copy op)) '("$mul(" "$add(" "$sub(")))
  (test "what it writes boxed as an inexact real" #t
        (contains? copy "R.inexactReal((data_3_double - tempr_double))"))
  ;; `<`, `+`, `*`, `-` and `vector-ref`, tested at the head of each
  ;; iteration: the elements are read as `vector-ref` reads them.
  (test "the operators it does without calling, the reader of elements among them, intact" 5
        (let* ((at (string-contains copy "if (!("))
               (guard (substring copy at (string-contains copy ")) { break $leave" at))))
          (occurrences guard ".intact")))
  (test "the call ending it left to the ordinary loop" '(#f #t)
        (list (contains? copy "$tailCall") (contains? butterflies "$tailCall")))
  (test "two vectors, the copy entered only where they are not one" #t
        (contains? (source-of '(define (f from to k n)
                                 (let loop ((i 0))
                                   (if (< i n)
                                       (begin (vector-set! to (+ i 1) (* k (vector-ref from i)))
                                              (vector-set! to i (* k (vector-ref from (+ i 1))))
                                              (loop (+ i 2)))
                                       to))))
                   "(from !== to)"))
  (test "a read after a write of its own element not moved, the copy on the loop's double alone" '(#t #f)
        (let ((source (source-of '(define (f v x n)
                                    (let loop ((i 0) (s 0.))
                                      (if (< i n)
                                          (begin (vector-set! v i s)
                                                 (if (> (vector-ref v i) x) i (loop (+ i 1) (+ s .5))))
                                          i))))))
          (list (contains? source "s_double") (contains? source "v_1"))))
  (test "nor one whose indices differ by the loop's variables, no copy where it calls a procedure" #f
        (contains? (source-of '(define (f v x n)
                                 (let loop ((i 0) (j 1))
                                   (if (< i n)
                                       (begin (vector-set! v i .5)
                                              (vector-set! v j (* x (vector-ref v j)))
                                              (loop (+ i 1) (+ j 1)))
                                       (g v)))))
                   "$leave"))
  (test "an element compared with a real read as it is: an index, often, beside exact elements" #f
        (contains? (source-of '(define (f v x n)
                                 (let loop ((i 0) (s 0.))
                                   (if (< i n)
                                       (if (< (vector-ref v i) x) s (loop (+ i 1) (+ s .5)))
                                       s))))
                   "v_1"))
  (test "an element beside an exact constant, or the loop's variable, read as it is" #f
        (contains? (source-of '(define (f v n)
                                 (let loop ((i 0) (s 0.))
                                   (if (< i n) (loop (+ i 1) (+ (+ s (vector-ref v i)) (* 2 (vector-ref v i)))) s))))
                   "v_1")))

;; A local bound to a constant and never assigned is the constant where it is
;; read (`constant-binding` in ir.scm): an inexact integer in arithmetic is then
;; a double rather than a box read from a variable.
(test-group "lowering - a let-bound constant"
  (define (code-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '(*)))))
  (test "is read as the constant" #t
        (and (string-contains (code-of '(define (f x) (let ((k 2.)) (* x k)))) " * (2))") #t))
  (test "but not when it is assigned" #f
        (and (string-contains (code-of '(define (f x) (let ((k 2.)) (set! k 3.) (* x k)))) " * (2))") #t))
  (test "nor when a procedure inside its body assigns it" #f
        (and (string-contains
              (code-of '(define (f x) (let ((k 2.)) (let ((g (lambda () (set! k 3.)))) (g) (* x k)))))
              " * (2))")
             #t))
  (test "and another name's assignment leaves it a constant" #t
        (and (string-contains (code-of '(define (f x) (let ((k 2.) (j 1)) (set! j 5) (+ (* x k) j))))
                              " * (2))")
             #t))
  (test "nor when only one branch of an if assigns it" #f
        (and (string-contains (code-of '(define (f x c) (let ((k 2.)) (if c (set! k 3.) #f) (* x k))))
                              " * (2))")
             #t))
  (test "nor when an internal definition's procedure assigns it" #f
        (and (string-contains (code-of '(define (f x) (let ((k 2.)) (define (g) (set! k 3.)) (g) (* x k))))
                              " * (2))")
             #t))
  (test "nor when an operand assigns it" #f
        (and (string-contains (code-of '(define (f x) (let ((k 2.)) (list (set! k 3.)) (* x k))))
                              " * (2))")
             #t)))

;; A lambda keeps its parameters as written beside their renamed names, and a
;; letrec its names, for a debugger to show. A list of them is not a core
;; form, though its first name may be a core form's tag: `(set)` is the
;; parameters of `(lambda (set) ...)`, not an assignment.
(test-group "lowering - names that are core forms' tags"
  (define (lowers? definition)
    (lowered-lambda? (lower-lambda (analyze-lambda definition))))
  (test "a parameter named set" #t (lowers? '(define (f set) set)))
  (test "one named lit" #t (lowers? '(define (f lit) lit)))
  (test "ones named app and var" #t (lowers? '(define (f app var) (list app var))))
  (test "an internal definition named set" #t (lowers? '(define (f x) (define (set) x) (set))))
  (test "a set named set, assigned" #t (lowers? '(define (f set) (set! set 1) set))))

;; Where a debugger places the lines of a procedure's code (sourcemap.scm maps
;; each line to its span). A function's entry -- its declarations, its
;; checks of the arguments and the stack, a loop's head -- comes before its
;; first expression, and is placed with it: a step into the procedure stops
;; there, shown at the first expression, and a step over goes past both, as
;; one. A line with no span after an expression is part of that expression's
;; code, and stays unplaced, which a debugger takes as the line before.
(test-group "emit - where a procedure's lines are placed"
  (define call-span (js-obj "filename" "a.scm" "line" 3 "column" 5))
  (define (spanned-app fn args)
    (let ((app (list 'app fn args)))
      (js-set! app "source" call-span)
      app))
  (define unit (generate-unit (lowered-ir (lower-lambda `(lambda (x) #f "f" ,(spanned-app '(var g) '((var x))))))
                              '(g) '() "f" '()))
  (define lines (list->vector (string-split (car unit) "\n")))
  (define spans (list->vector (caddr unit)))
  (define (line-index prefix)
    (let loop ((i 0))
      (cond ((= i (vector-length lines)) #f)
            ((string-prefix? prefix (string-trim (vector-ref lines i))) i)
            (else (loop (+ i 1))))))
  (let ((entry (line-index "if (arguments.length !== 1)")))
    (test "the fast form's check of its arguments is placed at its first expression" #t
          (and entry (eq? (vector-ref spans entry) call-span)))
    (test "and so are its declarations, before it" #t
          (and entry (eq? (vector-ref spans (- entry 1)) call-span))))
  (let ((resume (line-index "({")))
    (test "the resumable form's entry is placed at its first expression too" #t
          (and resume (eq? (vector-ref spans resume) call-span))))
  (test "the factory's lines are not placed" #f
        (vector-ref spans (line-index "let C0"))))

;; Every core form the user wrote carries a span, not only a call; a form's
;; span places the first line of its code, unless the code of a form inside it
;; comes first. So a line of Scheme that calls nothing has code a breakpoint
;; can be bound to, and what follows a form's first line -- the `if` after its
;; test's call, a binding after its value's -- is not placed again, which a
;; debugger would show as a step back to the form's start.
(test-group "emit - where code that calls nothing is placed"
  (define (span line column) (js-obj "filename" "a.scm" "line" line "column" column))
  (define (spanned form at)
    (js-set! form "source" at)
    form)
  ;; The fast form's lines, each with its span.
  (define (placed body)
    (let ((unit (generate-unit (lowered-ir (lower-lambda `(lambda (x) #f "f" ,body))) '(g) '() "f" '())))
      (let loop ((lines (string-split (car unit) "\n")) (spans (caddr unit)) (out '()))
        (if (or (null? lines) (string-prefix? "const $proc$r" (car lines)))
            (reverse out)
            (loop (cdr lines) (cdr spans) (cons (cons (string-trim (car lines)) (car spans)) out))))))
  (define (span-of lines prefix)
    (cond ((find (lambda (line) (string-prefix? prefix (car line))) lines) => cdr)
          (else 'no-such-line)))
  (define s-set (span 2 3))
  (define s-quote (span 3 5))
  (define s-let (span 4 3))
  (define s-if (span 5 3))
  (define s-call (span 5 7))
  (test "an assignment is placed at its set!" #t
        (eq? s-set (span-of (placed (spanned (list 'set 'x (list 'lit 1)) s-set)) "x[0] = 1")))
  (test "a constant returned is placed at its quote" #t
        (eq? s-quote (span-of (placed (spanned (list 'lit 'positive) s-quote)) "return K[")))
  (test "a binding whose value calls nothing is placed at its let" #t
        (eq? s-let (span-of (placed (spanned (list 'let 'y '(var x) (spanned '(app (var g) ((var y))) s-call)) s-let))
                            "y = x")))
  (test "an if whose test calls nothing is placed at its form" #t
        (eq? s-if (span-of (placed (spanned '(if (var x) (lit 1) (lit 2)) s-if)) "if (x !== false)")))
  (let ((lines (placed (spanned (list 'if (spanned '(app (var g) ((var x))) s-call) '(lit 1) '(lit 2)) s-if))))
    (test "an if whose test is a call is placed at the call" #t
          (eq? s-call (span-of lines "$t0 = (C0.v ?? G0())")))
    (test "and its own line, after the call, is not placed again" #f
          (span-of lines "if ($t2 !== false)"))))

;; A call of a global that holds a record's accessor or modifier as the unit is
;; compiled reads or writes the field inline, checking as it runs that the
;; callee is still one of that field and the record of its type, and calling
;; it otherwise. The globals come to `generate-unit` as (global kind . field).
(test-group "records - a record's accessor and modifier inline"
  (define (unit-with records definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered) (lowered-library-globals lowered)
                          "f" '() #f #f records))))
  (define (has? text part) (and (string-contains text part) #t))
  (define accessing (unit-with '((point-x accessor . x)) '(define (f p) (point-x p))))
  (define modifying (unit-with '((set-point-x! modifier . x)) '(define (f p v) (set-point-x! p v))))
  (test "an accessor's call reads the field, the callee checked to be the field's and the record its type's"
        '(#t #t #t)
        (list (has? accessing "?.[$READS] === \"x\"") (has? accessing "instanceof") (has? accessing "p[\"x\"]")))
  (test "a number read through the table of inexacts stored as numbers" #t (has? accessing "R.storedToScheme(p, \"x\", "))
  (test "and anything else is the call" #t (has? accessing "R.callBinding("))
  (test "a modifier's call writes the field" '(#t #t)
        (list (has? modifying "?.[$WRITES] === \"x\"") (has? modifying "p[\"x\"] = v")))
  (test "noting a number stored" #t (has? modifying "R.noteSchemeStore(p, \"x\", v)"))
  (test "a field's name JavaScript would not take as a property's is a string" #t
        (has? (unit-with '((line-starts accessor . line-starts)) '(define (f r) (line-starts r))) "r[\"line-starts\"]"))
  (test "not at another arity" #f (has? (unit-with '((point-x accessor . x)) '(define (f p) (point-x p p))) "$READS"))
  (test "nor of a global that held no accessor" #f (has? (unit-with '() '(define (f p) (point-x p))) "$READS")))

;; A call of a global that holds a record's constructor or predicate as the
;; unit is compiled makes or tests the record inline, checking as it runs that
;; the callee is still a constructor of those fields from those arguments, by
;; the key it carries, or a predicate. The globals come as (global constructor
;; key fields tags) and (global predicate).
(test-group "records - a record's constructor and predicate inline"
  (define (unit-with records definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered) (lowered-library-globals lowered)
                          "f" '() #f #f records))))
  (define (has? text part) (and (string-contains text part) #t))
  (define (before? text first second)
    (let ((i (string-contains text first)) (j (string-contains text second)))
      (and i j (< i j))))
  (define making (unit-with '((make-point constructor "K" (x y) (x y))) '(define (f a b) (make-point a b))))
  (test "a constructor's call makes the record of the callee's type, the callee checked by its key"
        '(#t #t #t #t)
        (list (has? making "?.[$MAKES] === \"K\"") (has? making "new ($") (has? making "[\"x\"] = a")
              (has? making "[\"y\"] = b")))
  (test "noting an inexact number stored" #t (has? making "a instanceof R.Flonum && R.noteSchemeStore("))
  (test "and anything else is the call" #t (has? making "R.callBinding("))
  (define swapping (unit-with '((make-swapped constructor "K" (x y) (y x))) '(define (f a b) (make-swapped a b))))
  (test "the fields set in field order, each from its argument" '(#t #t #t)
        (list (has? swapping "[\"x\"] = b") (has? swapping "[\"y\"] = a")
              (before? swapping "[\"x\"] = b" "[\"y\"] = a")))
  (test "a field the constructor leaves out set to undefined, in its place" '(#t #t)
        (let ((partial (unit-with '((make-partial constructor "K" (x y) (y))) '(define (f a) (make-partial a)))))
          (list (has? partial "[\"x\"] = undefined") (before? partial "[\"x\"] = undefined" "[\"y\"] = a"))))
  (test "a key JavaScript must escape, escaped" #t
        (has? (unit-with '((make-point constructor "[\"x\"]" (x) (x))) '(define (f a) (make-point a)))
              "=== \"[\\\"x\\\"]\""))
  (test "not at another arity" #f
        (has? (unit-with '((make-point constructor "K" (x y) (x y))) '(define (f a) (make-point a))) "$MAKES"))
  (define testing (unit-with '((point? predicate)) '(define (f p) (point? p))))
  (test "a predicate's call tests the record's type, the callee checked to be a predicate" '(#t #t #t)
        (list (has? testing "?.[$TESTS] === true") (has? testing "p instanceof") (has? testing "R.callBinding(")))
  (test "not at another arity" #f (has? (unit-with '((point? predicate)) '(define (f p) (point? p p))) "$TESTS")))

;; Reading a field inline holds the value read, and making a record holds the
;; record, in a temporary of its own, written and read inside the one
;; expression. No call can suspend the procedure between the two, so no frame
;; needs it: one saved at a call before it holds what is read after the call
;; and nothing else -- in a loop, too, where anything a frame is wrongly given
;; is live at every call in every arm.
(test-group "records - what an inline read or make holds for itself, no frame saves"
  (define (unit-with records definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered) (lowered-library-globals lowered)
                          "f" '() #f #f records))))
  ;; What the frame the twin saves at its first resume point holds: what its
  ;; class's constructor is given.
  (define (first-frame text)
    (let* ((at (string-contains text "R.reify($proc$r, "))
           (open (string-contains text "(" (string-contains text "new $S" at))))
      (substring text (+ open 1) (string-contains text ")" open))))
  (test "a call before a field is read" "p"
        (first-frame (unit-with '((point-x accessor . x)) '(define (f p) (g) (point-x p)))))
  (test "a call before a record is made" "a, b"
        (first-frame (unit-with '((make-point constructor "K" (x y) (x y))) '(define (f a b) (g) (make-point a b)))))
  (test "a call in a loop that reads fields" "p_2"
        (first-frame (unit-with '((point-x accessor . x) (point-next accessor . next))
                                '(define (f p) (let loop ((p p)) (g) (if (point-x p) (loop (point-next p)) p)))))))

;; A rest parameter the procedure neither assigns nor lets a nested procedure
;; capture stays, in the fast form, the array of the arguments, until it is
;; used as a list: `null?`, `pair?` and `car` of it, and of its tails by
;; `cdr`, read the array, while it has not been made a list that might since
;; have been changed; anything else makes it, once.
(test-group "a rest parameter, a list only where it must be"
  (define (fast-text definition)
    (let* ((lowered (lower-lambda (analyze-lambda definition)))
           (text (car (generate-unit (lowered-ir lowered) (lowered-globals lowered) (lowered-library-globals lowered)
                                     "f" (lowered-globals lowered))))
           (start (string-contains text "const $proc = "))
           (end (string-contains text "const $proc$r = ")))
      (substring text start end)))
  (define (has? text part) (and (string-contains text part) #t))
  (define taken-apart (fast-text '(define (f a . b) (if (null? b) a (car (cdr b))))))
  (test "the arguments are not made a list on entry" #f (has? taken-apart "let b = R.listFrom(b$raw)"))
  (test "null? of it is the array's length, while it is not a list made" #t
        (has? taken-apart "b == null ? b$raw.length === 0"))
  (test "car of a tail is an element" #t (has? taken-apart "b$raw.length > 1 ? b$raw[1]"))
  (test "and otherwise the list, made, is taken apart by what the names hold" #t
        (has? taken-apart "(b ??= R.listFrom(b$raw))"))
  (test "used as a list, it is made" #t
        (has? (fast-text '(define (f . b) (length b))) "(b ??= R.listFrom(b$raw))"))
  (test "saved in a frame, it is made" #t
        (has? (fast-text '(define (f . b) (g) (car b))) "new $S0((b ??= R.listFrom(b$raw)))"))
  (test "but assigned, it is a list from the start, in a box as any variable assigned is" #t
        (has? (fast-text '(define (f . b) (set! b (cdr b)) (car b))) "let b = [R.listFrom(b$raw)]"))
  (test "and so it is if a nested procedure captures it" #t
        (has? (fast-text '(define (f . b) (lambda () b))) "let b = R.listFrom(b$raw)")))

(test-group "resumable forms made when first needed"
  ;; A unit generated so (`generate-unit`'s fifth option), and the code of
  ;; each of its procedures' resumable forms, generated later from what it
  ;; kept (`late-twin-code`).
  (define (late-unit-of definition)
    (let* ((lowered (lower-lambda (analyze-lambda definition)))
           (unit (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                                (lowered-library-globals lowered) "f" '() #f #f '() '() #t)))
      (cons (car unit) (find late-unit? (cadr unit)))))
  (define (has? text part) (and (string-contains text part) #t))
  (define nested '(define (f x y) (lambda (z) (set! y (+ y 1)) (list x y (g z)))))
  (test "the unit has a stub in each resumable form's place, and no resumable form" '(#t #t #f)
        (let ((text (car (late-unit-of nested))))
          (list (has? text "$fn0$r = { \"anonymous\": function ($pc, $f, $r) { return ($T0 ?? ($T0 = R.lateTwin($L, 0, E, $F)))($pc, $f, $r, $fn0$r); } }")
                (has? text "const $F = { $mk$fn0 };")
                (has? text "switch ($pc)"))))
  (test "a nested procedure's stub is the unit's, made once, not its factory's" '(#f #t)
        (let* ((text (car (late-unit-of nested)))
               (start (string-contains text "function $mk$fn0"))
               (factory (substring text start (+ (string-contains text "\n}" start) 2))))
          (list (has? factory "$fn0$r =") (has? text "const $fn0$r ="))))
  ;; The first point is the call of `+`, which is not inlined here. A nested
  ;; procedure's frames save its free variables too, which its resumable
  ;; form, outside its factory, finds in them.
  (test "the fast form saves at each suspension point what is live after it" '(#t #t)
        (let ((text (car (late-unit-of nested))))
          (list (has? text "R.reify($fn0$r, 1, new $S0(z, y, x))")
                (has? text "R.reify($fn0$r, 2, new $S1($t3, $t4, x))"))))
  (test "the resumable form made later takes the stub, and finds the rest in the frame" '(#t #t #t #t #t)
        (let* ((late (cdr (late-unit-of nested)))
               (text (car (late-twin-code late 0))))
          (list (has? text "function ($pc, $f, $r, $fn0$r)")
                (has? text "z, y, x, $fn0 } = $f);")
                (has? text "switch ($pc)")
                (has? text "case 1:")
                (has? text "return $late;"))))
  ;; `n` is read only before the first call, by `<`, which is not inlined here.
  (test "a procedure bound by letrec finds itself in its frames" #t
        (let ((text (car (late-unit-of '(define (f n)
                                          (letrec ((walk (lambda (i) (if (< i n) (cons (g i) (walk (+ i 1))) '()))))
                                            walk))))))
          (has? text "new $S0(i, walk)")))
  (test "and saves its own frames as the stub, with constructors of its own" '(#t #t)
        (let ((text (car (late-twin-code (cdr (late-unit-of nested)) 0))))
          (list (has? text "R.reify($fn0$r, 1, new $S0(")
                (has? text "function $S0("))))
  ;; The nested procedure never suspends, so has no resumable form, and the
  ;; procedure itself is the first numbered.
  (test "a procedure making a procedure once resumed takes its factory from the unit's" '(#t #t)
        (let ((text (car (late-twin-code (cdr (late-unit-of '(define (f x) (list (g x) (lambda () x))))) 0))))
          (list (has? text "} = F;") (has? text "$mk$fn"))))
  (test "a loop that is not inlined jumps to its resumable form's first block, made later" #t
        (let ((late (cdr (late-unit-of '(define (f n) (let loop ((i 0)) (if (< i n) (loop (+ i 1)) loop)))))))
          (any (lambda (i) (has? (car (late-twin-code late i)) "$pc = 0; continue;"))
               (iota (length (late-unit-procedures late))))))
  (test "without the option, the unit makes its resumable forms with their fast forms" '(#t #f)
        (let* ((lowered (lower-lambda (analyze-lambda nested)))
               (text (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                                         (lowered-library-globals lowered) "f" '()))))
          (list (has? text "switch ($pc)") (has? text "R.lateTwin")))))

(test-group "a nested procedure's resumable form, made once for its lambda"
  ;; Generated with every resumable form made with its fast form, as the
  ;; prebuilt tables and builds ahead of time make them.
  (define (unit-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '()))))
  (define (has? text part) (and (string-contains text part) #t))
  (define (factory-of text)
    (let ((start (string-contains text "function $mk$fn0")))
      (substring text start (+ (string-contains text "\n}" start) 2))))
  (define nested '(define (f x y) (lambda (z) (set! y (+ y 1)) (list x y (g z)))))
  (test "it is the unit's, outside the factory, which makes only the procedure" '(#t #f #f)
        (let ((text (unit-of nested)))
          (list (has? text "const $fn0$r = { \"anonymous\": function ($pc, $f, $r) {")
                (has? (factory-of text) "$fn0$r =")
                (has? (factory-of text) ".$resume"))))
  (test "and restores the free variables from the frame, as locals of its own" '(#t #t)
        (let ((text (unit-of nested)))
          (list (has? text "R.reify($fn0$r, 1, new $S0(z, y, x))")
                (has? (substring text (string-contains text "const $fn0$r") (string-length text))
                      "z, y, x, $fn0 } = $f);"))))
  (test "a nested procedure that never suspends has none" '(#f #f)
        (let ((text (unit-of '(define (f x) (lambda (y) (if y x y))))))
          (list (has? text "$fn0$r") (has? text "R.reify")))))

(test-group "a nested procedure, its fast form alone"
  (define (unit-of definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '()))))
  (define (has? text part) (and (string-contains text part) #t))
  (define (factory-of text)
    (let ((start (string-contains text "function $mk$fn0")))
      (substring text start (+ (string-contains text "\n}" start) 2))))
  (define nested '(define (f x) (lambda (y . z) (g x y z))))
  (test "the factory makes the fast form its own raw entry, marks it with its lambda's descriptor, and returns it"
        '(#t #t #f)
        (let ((factory (factory-of (unit-of nested))))
          (list (has? factory "$fn0[$RAW] = $fn0; $fn0[$PRIM] = $fn0$i;")
                (has? factory "return $fn0;")
                (has? factory "markProcedure"))))
  (test "the descriptor is the unit's, made once" #t
        (has? (unit-of nested) "const $fn0$i = R.compiledLambda(\"anonymous\", E, true);"))
  (test "the unit's own procedure still faces JavaScript" #t
        (has? (unit-of nested) "const $proc$js = R.markProcedure($proc, \"f\", E);"))
  (test "a call with no raw entry calls directly whatever is marked as taking Scheme values" '(#t #f)
        (let ((text (unit-of '(define (f h) (list (h 1))))))
          (list (has? text "[$PRIM] ? ") (has? text "[$PRIM] === true"))))
  ;; A procedure of no free variables is made once, kept on its factory, which
  ;; a resumable form made later shares; one of free variables, each time.
  (test "a procedure over no variables is made once, and kept on its factory" '(#t #f)
        (let ((text (unit-of '(define (f l) (g (lambda (a b) (< a b)) l)))))
          (list (has? text "($mk$fn0.$one ??= $mk$fn0())") (has? text "= $mk$fn0();"))))
  (test "one over a variable is made each time, of it" '(#f #t)
        (let ((text (unit-of '(define (f k l) (g (lambda (a) (< a k)) l)))))
          (list (has? text "$one") (has? text "$mk$fn0(k)")))))

(test-group "inline - P2.1 numeric, pair, bytevector, and string expansions"
  (define (parts name args)
    (let* ((nodes (map (lambda (a) (list 'local a #f #f)) args))
           (entry (inline-expansion name nodes))
           (test (and entry ((caddr entry) (map js args))))
           (val (and entry (cadddr entry))))
      (list (and test (expr->string test))
            (cond ((not entry) #f)
                  ((pair? val) (expr->string ((cdr val) (map js args) "$h" nodes)))
                  (else (expr->string (val (map js args))))))))
  (test "list of 3 expands directly to nested R.Cons without a shape test"
        '(#f "new R.Cons(a, new R.Cons(b, new R.Cons(c, null)))")
        (parts 'list '(a b c)))
  (test "list of 0 expands to null"
        '(#f "null")
        (parts 'list '()))
  (test "set-car! and set-cdr! check Cons and mutate directly"
        '(("p instanceof R.Cons" "(p.car = x, null)")
          ("p instanceof R.Cons" "(p.cdr = x, null)"))
        (list (parts 'set-car! '(p x)) (parts 'set-cdr! '(p x))))
  (test "bytevector? and eof-object? are total inline checks"
        '(("#f" "x instanceof Uint8Array") ("#f" "x === R.EOF_OBJECT"))
        (list (list (if (car (parts 'bytevector? '(x))) "yes" "#f") (cadr (parts 'bytevector? '(x))))
              (list (if (car (parts 'eof-object? '(x))) "yes" "#f") (cadr (parts 'eof-object? '(x))))))
  (test "bytevector-u8-ref uses Uint8Array and uint32 index test"
        '("bv instanceof Uint8Array && typeof i === 'number' && (i >>> 0) === i && i < bv.length" "bv[i]")
        (parts 'bytevector-u8-ref '(bv i)))
  (test "bytevector-u8-set! also checks byte range 0..255"
        '("bv instanceof Uint8Array && typeof i === 'number' && (i >>> 0) === i && i < bv.length && typeof b === 'number' && (b & 255) === b"
          "(bv[i] = b, undefined)")
        (parts 'bytevector-u8-set! '(bv i b)))
  (test "unary minus handles exact 0, numbers, and Flonum boxes"
        '("typeof x === 'number' || x instanceof R.Flonum"
          "(typeof x === 'number' ? (x === 0 ? 0 : -x) : new R.Flonum(-x.value))")
        (parts '- '(x)))
  (test "N-ary string-append builds a fresh SchemeString via +"
        '("(typeof a === 'string' || a instanceof R.SchemeString) && (typeof b === 'string' || b instanceof R.SchemeString) && (typeof c === 'string' || c instanceof R.SchemeString)"
          "new R.SchemeString((typeof a === 'string' ? a : a.toString()) + (typeof b === 'string' ? b : b.toString()) + (typeof c === 'string' ? c : c.toString()))")
        (parts 'string-append '(a b c)))
  (test "SRFI 151 bitwise-and/ior/xor inline 32-bit fast path with runtime fallback"
        '("((typeof a === 'number' && typeof b === 'number' && (a | 0) === a && (b | 0) === b) ? (a & b) : $h(a, b))"
          "((typeof a === 'number' && typeof b === 'number' && (a | 0) === a && (b | 0) === b) ? (a | b) : $h(a, b))"
          "((typeof a === 'number' && typeof b === 'number' && (a | 0) === a && (b | 0) === b) ? (a ^ b) : $h(a, b))")
        (list (cadr (parts 'bitwise-and '(a b)))
              (cadr (parts 'bitwise-ior '(a b)))
              (cadr (parts 'bitwise-xor '(a b)))))
  (test "SRFI 151 bitwise-not inlines 32-bit ~x"
        '("typeof x === 'number' && (x | 0) === x" "~x")
        (parts 'bitwise-not '(x)))
  (test "SRFI 151 bit-set? inlines 32-bit shift-and-mask with runtime fallback"
        "((typeof k === 'number' && (k >>> 0) === k && k < 32 && typeof i === 'number' && (i | 0) === i) ? (((i >> k) & 1) !== 0) : $h(k, i))"
        (cadr (parts 'bit-set? '(k i))))
  (test "string-length inlines string or SchemeString .length"
        '("typeof s === 'string' || s instanceof R.SchemeString" "s.length")
        (parts 'string-length '(s)))
  (test "string-ref inlines bounds check and R.makeChar(s.codePointAt(i))"
        '("(typeof s === 'string' || s instanceof R.SchemeString) && typeof i === 'number' && (i >>> 0) === i && i < s.length"
          "R.makeChar(s.codePointAt(i))")
        (parts 'string-ref '(s i)))
  (test "string-set! checks SchemeString mutability, bounds, and Char"
        '("s instanceof R.SchemeString && typeof i === 'number' && (i >>> 0) === i && i < s.length && c instanceof R.Char"
          "(s.setChar(i, c.codePoint), undefined)")
        (parts 'string-set! '(s i c))))

(test-group "case dispatch to switch and ranges"
  (define (compile-closed-case definition)
    (let* ((lowered (lower-lambda (analyze-lambda definition)))
           (ir (lowered-ir lowered))
           (globals (lowered-globals lowered))
           (lib-globals (lowered-library-globals lowered))
           (guarded (filter (lambda (g) (memq (global-written-name lib-globals g) (inline-expansion-names))) globals)))
      (car (generate-unit ir globals lib-globals "test" guarded #f #f '() guarded))))

  (test "multi-clause character case compiles to switch on codePoint"
        #t
        (let ((code (compile-closed-case
                      '(define (f c)
                         (case c
                           ((#\a #\b) 1)
                           ((#\0 #\1 #\2) 2)
                           (else 3))))))
          (and (string-contains code "switch ((")
               (string-contains code "instanceof R.Char ? ")
               (string-contains code ".codePoint : -1)")
               (string-contains code "case 97:")
               (string-contains code "case 48:")
               #t)))

  (test "exact integer case compiles to switch on typeof number"
        #t
        (let ((code (compile-closed-case
                      '(define (f n)
                         (case n
                           ((1 2) 'a)
                           ((3) 'b)
                           (else 'c))))))
          (and (string-contains code "switch ((typeof ")
               (string-contains code "case 1:")
               (string-contains code "case 3:")
               #t)))

  (test "large 26-clause symbol case compiles to Map lookup + switch"
        #t
        (let ((code (compile-closed-case
                      '(define (f s)
                         (case s
                           ((s0) 0) ((s1) 1) ((s2) 2) ((s3) 3) ((s4) 4) ((s5) 5)
                           ((s6) 6) ((s7) 7) ((s8) 8) ((s9) 9) ((s10) 10) ((s11) 11)
                           ((s12) 12) ((s13) 13) ((s14) 14) ((s15) 15) ((s16) 16) ((s17) 17)
                           ((s18) 18) ((s19) 19) ((s20) 20) ((s21) 21) ((s22) 22) ((s23) 23)
                           ((s24) 24) ((s25) 25)
                           (else -1))))))
          (and (string-contains code "new Map([")
               (string-contains code "switch ($sw")
               #t)))

  (test "small multi-datum symbol case collapses eqv? disjunction into ||"
        #t
        (let ((code (compile-closed-case
                      '(define (f s)
                         (case s
                           ((a b c) 1)
                           (else 2))))))
          (and (string-contains code " === ")
               (string-contains code " || ")
               #t))))

;; `apply` of the primitive calls the procedure through the runtime's
;; `applyList` and the rest, which take a short list apart into the call
;; (`apply-expansions` in inline.scm): at a call site, its pending tail call
;; run out as a call's is; in tail position, as a tail call -- directly while
;; there is room, otherwise returned to the trampoline as `apply`'s pending
;; call (`emit-tail-apply!`). Guarded on the binding, as every expansion is.
(test-group "emit - apply"
  (define (unit-text guarded definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" guarded))))
  (define (has? text part) (and (string-contains text part) #t))
  (define for-value (unit-text '(apply) '(define (f g l) (list (apply g 1 l)))))
  (define in-tail (unit-text '(apply) '(define (f g l) (apply g l))))
  (test "for its value, the helper of one argument before the list, guarded" #t
        (has? for-value "=== P1) ? ($applyList1(g, 1, l)) : R.callBinding("))
  (test "and its pending tail call run out" #t
        (has? for-value "$applyList1(g, 1, l)) : R.callBinding((C1.v ?? G1()), [g, 1, l]);\n  if ($stack.unsettled) { $t1 = $settle($t1, $d);"))
  (test "in tail position, the helper returned while there is room" #t
        (has? in-tail "=== P0) && $d > 0) { $stack.room = $d; return $applyList(g, l); }"))
  (test "and otherwise a tail call of apply" #t
        (has? in-tail "return $tailCall($t0, [g, l]);"))
  (test "two and three operands before the list have helpers, four none" '(#t #t #f)
        (map (lambda (definition) (has? (unit-text '(apply) definition) "$applyList"))
             '((define (f g l) (list (apply g 1 2 l)))
               (define (f g l) (list (apply g 1 2 3 l)))
               (define (f g l) (list (apply g 1 2 3 4 l))))))
  (test "apply not known to be the primitive is called" #f
        (has? (unit-text '() '(define (f g l) (apply g l))) "$applyList"))
  (test "in a loop placed for its value, a call that gives the loop its value" '(#t #f)
        (let ((text (unit-text '(apply) '(define (f g l)
                                           (+ 1 (let loop ((i 0))
                                                  (if (< i 3) (loop (+ i 1)) (apply g l))))))))
          (list (has? text "$applyList(g, l)") (has? text "return $applyList")))))

(test-group "emit - literal comparisons"
  ;; The unit of a definition, with `guarded` taken for their procedures and
  ;; `fixed` taken so with no test that they still are.
  (define (unit-text guarded fixed definition)
    (let ((lowered (lower-lambda (analyze-lambda definition))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" guarded #f #f '() fixed))))
  (define (has? text part) (and (string-contains text part) #t))
  (define (fixed-text name definition) (unit-text (list name) (list name) definition))
  (test "equal? against a list, its structure compared where it is written" '(#t #t #f)
        (let ((text (fixed-text 'equal? '(define (f x) (equal? x '(a 3))))))
          (list (has? text "(x instanceof R.Cons && x.car === K[")
                (has? text "].car && x.cdr instanceof R.Cons && x.cdr.car === 3 && x.cdr.cdr === null)")
                (has? text "R.callBinding"))))
  (test "the literal first" #t
        (has? (fixed-text 'equal? '(define (f x) (equal? '(a 3) x))) "(x instanceof R.Cons && x.car === K["))
  (test "a symbol, an integer, a character, the empty list, a boolean" '(#t #t #t #t #t)
        (map (lambda (definition) (has? (fixed-text 'equal? definition) "(x === "))
             '((define (f x) (equal? x 'a)) (define (f x) (equal? x -7)) (define (f x) (equal? x #\a))
               (define (f x) (equal? x '())) (define (f x) (equal? x #t)))))
  (test "a string, a vector, an inexact number, a large integer, a large list: called" '(#f #f #f #f #f)
        (map (lambda (definition) (has? (fixed-text 'equal? definition) "x === "))
             '((define (f x) (equal? x "a")) (define (f x) (equal? x '#(a))) (define (f x) (equal? x 1.5))
               (define (f x) (equal? x 9007199254740993))
               (define (f x) (equal? x '(a b c d e f))))))
  (test "taken for the procedure but not fixed, guarded by its binding" #t
        (has? (unit-text '(equal?) '() '(define (f x) (equal? x 'a))) "=== P0) ? (x === K[0]) : R.callBinding("))
  (test "memv answering the literal's own tail" #t
        (has? (fixed-text 'memv '(define (f x) (memv x '(1 2))))
              "(x === 1 ? K[0] : x === 2 ? K[0].cdr : false)"))
  (test "memq of symbols" #t
        (has? (fixed-text 'memq '(define (f x) (memq x '(p q))))
              "(x === K[0].car ? K[0] : x === K[0].cdr.car ? K[0].cdr : false)"))
  (test "member of a list among its items" #t
        (has? (fixed-text 'member '(define (f x) (member x '(p (q)))))
              ": x instanceof R.Cons && x.car === K[0].cdr.car.car && x.cdr === null ? K[0].cdr : false)"))
  (test "nine items, a string among them, an improper list: called" '(#f #f #f)
        (map (lambda (definition) (has? (fixed-text 'memv definition) "x === "))
             '((define (f x) (memv x '(1 2 3 4 5 6 7 8 9))) (define (f x) (memv x '(1 "a")))
               (define (f x) (memv x '(1 . 2)))))))

(test-group "emit - a chain of clauses"
  ;; The shape `match` expands to (src/extras/scheme/match.scm): each clause a
  ;; loop entered once, a failure going round it with its flag false, which
  ;; goes on to the next clause.
  (define text
    (let ((lowered (lower-lambda (analyze-lambda
                                  '(define (f x)
                                     (let clause ((first #t))
                                       (if first
                                           (if (pair? x) (car x) (clause #f))
                                           (let clause2 ((first2 #t))
                                             (if first2
                                                 (if (null? x) 0 (clause2 #f))
                                                 'other)))))))))
      (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                          (lowered-library-globals lowered) "f" '()))))
  (test "both loops placed inside the procedure, no closure made" '(#f #t #t)
        (list (and (string-contains text "$mk$") #t)
              (and (string-contains text "$loop1: for (;;)") #t)
              (and (string-contains text "$loop2: for (;;)") #t))))
