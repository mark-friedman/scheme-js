;;; inline.scm -- inline expansions for primitives, used by the emitter.
;;;
;;; Profiling the first compiler tier put 25% of its runtime in primitive calls
;;; and only 17% in the generated code itself. A call such as `(+ a b)` was
;;; going through a variadic primitive that allocates a rest array, type-checks
;;; each argument and dispatches across the numeric tower -- all to add two
;;; integers.
;;;
;;; Each entry here gives a fast path for the overwhelmingly common operand
;;; shape and falls back to the real primitive for everything else, so the
;;; numeric tower's semantics are preserved rather than approximated: a
;;; rational, a flonum, a complex or a wrong type all take the fallback and
;;; behave exactly as they do in the interpreter.
;;;
;;; Every expansion is also guarded on the binding, by the emitter. Scheme
;;; allows `+` to be redefined, so an expansion is used only while `+` still
;;; denotes the primitive, and otherwise calls through whatever `+` is bound to
;;; now. The guard is normally one property load, on a cell the interpreter
;;; clears the first time anything rebinds the name
;;; (`src/core/interpreter/primitive_bindings.js`).
;;;
;;; An entry is (name arity test value), or (name arity test value applies?),
;;; and a name may have an entry for each of several arities.
;;; `test` and `value` take the operands, as expressions in the emitter's
;;; representation (see `emit.scm`), and return an expression: `test` the
;;; run-time condition under which the fast path is valid, or #f when it always
;;; is; `value` the fast path itself. A `value` that is a symbol instead names
;;; the runtime helper the fast path calls with the operands, by the local name
;;; generated code knows it by (`runtime-constants` in `emit.scm`), so that the
;;; emitter declares the helper where it is used; and one that is a pair, of
;;; such a name and a procedure, is an expression the procedure makes of the
;;; operands, the helper's name and the operands' IR nodes, for a fast path
;;; that calls the helper only for some of its operands, or, with #f for the
;;; name, for one that reads what its operands are at compile time. `applies?`,
;;; where there is one, takes the operands' IR nodes and decides at compile
;;; time whether to expand the call at all, for an expansion that is only worth
;;; having for some operands.

;; /**
;;  * The JavaScript literal of an operand that is an inexact real constant,
;;  * which is a double in arithmetic, though an integral one is boxed where it
;;  * is a value (`constant` in emit.scm); #f for any other operand.
;;  * @param {list} node - The operand's IR node.
;;  * @returns {list|boolean} An expression, or #f.
;;  */
(define (inexact-literal node)
  (and (eq? (car node) 'const)
       (let ((v (cadr node)))
         (and (real? v) (inexact? v) (js "(" (js-number v) ")")))))

;; /**
;;  * Expressions joined by `&&`, or `true` for none.
;;  * @param {list} exprs - The expressions.
;;  * @returns {list} An expression.
;;  */
(define (all-of exprs)
  (if (null? exprs)
      (js "true")
      (fold (lambda (e acc) (js acc " && " e)) (car exprs) (cdr exprs))))

;; /**
;;  * A binary operation one of whose operands is an inexact constant: inline
;;  * on the other's double, whether that operand is a number or a box, since
;;  * the result is inexact whatever it is -- `fibfp` in benchmarks/r7rs/src
;;  * passes boxes to `(- n 1.)` and `(< n 2.)` on every call -- and otherwise,
;;  * for a BigInt, a rational, a complex number or a wrong type, the runtime's.
;;  * Two constants are computed on their doubles alone.
;;  * @param {list} ops - The operand expressions.
;;  * @param {list} nodes - Their IR nodes, at least one an inexact constant.
;;  * @param {string} op - The JavaScript operator.
;;  * @param {symbol} helper - The runtime operation's local name.
;;  * @param {procedure} finish - The result made of the operator's expression
;;  *   on the two doubles.
;;  * @returns {list} An expression.
;;  */
(define (against-inexact-constant ops nodes op helper finish)
  (let* ((ka (inexact-literal (car nodes)))
         (kb (inexact-literal (cadr nodes)))
         (on (lambda (a b) (finish (js (or ka a) " " op " " (or kb b))))))
    (if (and ka kb)
        (on ka kb)
        (let ((x (if ka (cadr ops) (car ops)))
              (on-x (lambda (v) (if ka (on ka v) (on v kb)))))
          (js "(typeof " x " === 'number' ? " (on-x x)
              " : " x " instanceof R.Flonum ? " (on-x (js (property-object x) ".value"))
              " : " helper "(" (car ops) ", " (cadr ops) "))")))))

;; /**
;;  * Whether either of two operands is an inexact constant.
;;  * @param {list} nodes - The operands' IR nodes.
;;  * @returns {boolean}
;;  */
(define (inexact-constant-operand? nodes)
  (or (inexact-literal (car nodes)) (inexact-literal (cadr nodes))))

;; /**
;;  * A binary arithmetic operation: inline, the JavaScript operator on two
;;  * numbers whose result needs no deciding -- one that is not an integer, an
;;  * inexact real, or an integer in the safe range of two integers, an exact
;;  * integer -- which V8 keeps in a register; otherwise the runtime's, which
;;  * decides exactness, boxes an inexact integer, takes BigInts and boxes, and
;;  * hands anything else to the primitive (`add` and the rest in
;;  * src/compiler/runtime.js). A product of zero is decided by the runtime,
;;  * which gives exact zero rather than JavaScript's -0. Against an inexact
;;  * constant the result is inexact, and is boxed where it is an integer
;;  * (`against-inexact-constant`).
;;  *
;;  * A sum or difference is tested first for two integers of 32 bits
;;  * (`small-integers-test`), whose sum or difference is a safe integer and so
;;  * an exact one. The test is the cheapest V8 knows, and once it holds V8
;;  * keeps the operands and the result as 32-bit integers, checking only for
;;  * overflow, where the general test's calls on the result kept them doubles:
;;  * `sum`, a loop adding small integers, then ran its loop at plain
;;  * JavaScript's speed, from 1.8 times its time. The test is an alternative
;;  * within the one condition rather than a conditional of its own before the
;;  * general one: as fast, and with the operation written once, `triangl`,
;;  * whose procedure grew past what V8 would inline the other way, ran level
;;  * rather than 3% slower, and `array1` 1.22x rather than 1.09x. A product of
;;  * two such integers may be beyond the safe range, so it has the general test
;;  * alone.
;;  * @param {string} name - The Scheme name.
;;  * @param {string} op - The JavaScript operator.
;;  * @param {symbol} local - The runtime operation's local name.
;;  * @returns {list} A table entry.
;;  */
(define (numeric-arithmetic name op local)
  (list name 2 (lambda (ops) #f)
        (cons local
              (lambda (ops helper nodes)
                (if (inexact-constant-operand? nodes)
                    (against-inexact-constant ops nodes op helper
                                              (lambda (e) (js "R.inexactReal(" e ")")))
                    (let* ((a (car ops)) (b (cadr ops))
                           (r (js "(" a " " op " " b ")"))
                           (variable (filter-map (lambda (operand node)
                                                   (and (not (safe-integer-constant? node)) operand))
                                                 ops nodes))
                           (numbers (map (lambda (x) (js "typeof " x " === 'number'")) variable))
                           (general (general-arithmetic-check op variable r))
                           (small (and (member op '("+" "-")) (small-integers-check ops nodes)))
                           (otherwise (js " ? " r " : " helper "(" a ", " b ")")))
                      (cond ((eq? small 'always) r)
                            ;; Factor the common `typeof x === 'number'` checks out once so
                            ;; both the 32-bit fast check and the general check share them,
                            ;; keeping each arithmetic site compact for JIT inlining budgets.
                            (small (js "(" (all-of (append numbers (list (js "((" small ") || (" general "))")))) ")" otherwise))
                            (else (js "(" (all-of (append numbers (list general))) ")" otherwise)))))))))

;; /**
;;  * The general value check that two operands' sum, difference or product is
;;  * the JavaScript operator's, once their non-constant operands are known to
;;  * be JavaScript numbers: a result that is not an integer, or is a safe one
;;  * of two integers -- and not zero, for a product. What an operand that is a
;;  * safe exact integer constant makes true is left out, that the generated
;;  * code holds no more than it must: `(- n 1)` asks nothing of the 1.
;;  * @param {string} op - The JavaScript operator.
;;  * @param {list} variable - The non-constant operand expressions.
;;  * @param {list} r - The operator's expression.
;;  * @returns {list} An expression.
;;  */
(define (general-arithmetic-check op variable r)
  (let* ((integers (map (lambda (x) (js "Number.isInteger(" x ")")) variable))
         (exact (all-of (append (list (js "Number.isSafeInteger(" r ")"))
                                (if (string=? op "*") (list (js r " !== 0")) '())
                                integers))))
    (js "(!Number.isInteger(" r ") || (" exact "))")))

;; /**
;;  * Whether an operand is a constant exact integer in the safe range, which
;;  * is a JavaScript number.
;;  * @param {list} node - The operand's IR node.
;;  * @returns {boolean}
;;  */
(define (safe-integer-constant? node)
  (and (eq? (car node) 'const)
       (exact-integer? (cadr node))
       (<= -9007199254740991 (cadr node) 9007199254740991)))

;; /**
;;  * The bitwise check that two operands, once known to be JavaScript numbers,
;;  * are 32-bit signed integers: `always` where both are constants that are,
;;  * #f where either is a constant that is not, and otherwise a `(x | 0) === x`
;;  * check of those that are not constants. The caller ensures `typeof x ===
;;  * 'number'` precedes this so `|` never meets a BigInt.
;;  * @param {list} ops - The operand expressions.
;;  * @param {list} nodes - Their IR nodes.
;;  * @returns {list|symbol|boolean} An expression, `always` or #f.
;;  */
(define (small-integers-check ops nodes)
  (let ((tests (map (lambda (op node)
                      (if (eq? (car node) 'const)
                          (let ((v (cadr node)))
                            (and (exact-integer? v) (<= -2147483648 v 2147483647) 'always))
                          (js "(" op " | 0) === " op)))
                    ops nodes)))
    (cond ((memq #f tests) #f)
          ((every (lambda (t) (eq? t 'always)) tests) 'always)
          (else (all-of (remove (lambda (t) (eq? t 'always)) tests))))))

;; /**
;;  * A numeric comparison: inline, the JavaScript operator on two numbers,
;;  * which compares across exactness as the tower does -- `=` as `===` agrees
;;  * on NaN, and every ordering with a NaN is false -- and against an inexact
;;  * constant on a box's double too (`against-inexact-constant`); otherwise
;;  * the runtime's (`lt` and the rest in src/compiler/runtime.js).
;;  * @param {string} name - The Scheme name.
;;  * @param {string} op - The JavaScript operator.
;;  * @param {symbol} local - The runtime operation's local name.
;;  * @returns {list} A table entry.
;;  */
(define (numeric-comparison name op local)
  (list name 2 (lambda (ops) #f)
        (cons local
              (lambda (ops helper nodes)
                (if (inexact-constant-operand? nodes)
                    (against-inexact-constant ops nodes op helper (lambda (e) e))
                    (let ((a (car ops)) (b (cadr ops)))
                      (js "(typeof " a " === 'number' && typeof " b " === 'number') ? "
                          a " " op " " b " : " helper "(" a ", " b ")")))))))

;; /**
;;  * An expansion whose fast path is exactly what the primitive computes for
;;  * every input, so only the binding guard applies.
;;  * @param {string} name - The Scheme name.
;;  * @param {integer} arity - Its argument count.
;;  * @param {procedure} value - Operands to the fast-path expression.
;;  * @returns {list} A table entry.
;;  */
(define (total name arity value)
  (list name arity (lambda (ops) #f) value))

;; /**
;;  * Whether an operand is an inexact complex number, whose parts are doubles
;;  * (src/core/primitives/complex.js).
;;  * @param {list} ops - The operands.
;;  * @returns {list} An expression.
;;  */
(define (inexact-complex-test ops)
  (js (car ops) " instanceof R.Complex && " (property-object (car ops)) ".exact === false"))

;; /**
;;  * When an exact division's fast path holds: two integers held as numbers --
;;  * not an integral inexact, which is a box, nor a BigInt -- and a divisor
;;  * that is not zero, for which `%` is exact.
;;  * @param {list} ops - The operands.
;;  * @returns {list} An expression.
;;  */
(define (exact-division-test ops)
  (let ((a (car ops)) (b (cadr ops)))
    (js "typeof " a " === 'number' && typeof " b " === 'number'"
        " && Number.isInteger(" a ") && Number.isInteger(" b ") && " b " !== 0")))

;; /**
;;  * Whether an operand is a constant whose identity is its value: a symbol, a
;;  * boolean, the empty list or a character. `eqv?` against one is JavaScript
;;  * `===`, since symbols are interned, two are immediates, and there is one
;;  * character object a code point (src/core/primitives/char_class.js).
;;  * @param {list} node - An operand's IR node.
;;  * @returns {boolean}
;;  */
(define (identity-constant? node)
  (and (eq? (car node) 'const)
       (let ((value (cadr node)))
         (or (symbol? value) (boolean? value) (null? value) (char? value)))))

;; /**
;;  * Whether `eqv?` against an operand is JavaScript `===`: against a constant
;;  * whose identity is its value, or an exact integer in the safe range. That
;;  * is a JavaScript number, and the one value `===` to it is the same
;;  * integer: an inexact integer is boxed, an inexact fraction is not an
;;  * integer, an exact integer is a number whenever it fits in one, and a zero
;;  * exact arithmetic makes is never -0 (a product's in
;;  * src/core/interpreter/number_representation.js, a quotient's `+ 0` in
;;  * "Exact division" here), so `===` is `eqv?`'s own test there, `Object.is`.
;;  * Against any other number it is not: an inexact number compares by value,
;;  * a BigInt by `eqv?`'s test.
;;  * @param {list} node - An operand's IR node.
;;  * @returns {boolean}
;;  */
(define (eqv-by-identity? node)
  (or (identity-constant? node) (safe-integer-constant? node)))

;; ---------------------------------------------------------------------------
;; Characters, and what a value is
;; ---------------------------------------------------------------------------
;;
;; There is one character object a code point, so two characters are equal as
;; one object, and are ordered by their code points, as R7RS orders them,
;; through `char->integer`. A reader asks it of every character it reads, and
;; a printer what each value it writes is; called, each cost a call through
;; the primitive and, for a comparison, the list its rest parameter makes. A
;; comparison is expanded for two characters and for three -- a reader's
;; `(char<=? #\a c #\z)` -- and taken only when every operand is a
;; character; a type test is what the primitive computes, for any value.

;; /**
;;  * Whether every operand is a character.
;;  * @param {list} ops - The operand expressions.
;;  * @returns {list} An expression.
;;  */
(define (all-characters ops)
  (all-of (map (lambda (op) (js op " instanceof R.Char")) ops)))

;; /**
;;  * A relation of each operand to the next, all of them holding.
;;  * @param {list} ops - The operand expressions.
;;  * @param {procedure} relation - Two operands to an expression.
;;  * @returns {list} An expression.
;;  */
(define (each-to-next ops relation)
  (let ((pairs (map relation (drop-right ops 1) (cdr ops))))
    (fold (lambda (r acc) (js acc " && " r)) (car pairs) (cdr pairs))))

;; /**
;;  * A comparison of characters at an arity, by a relation of two.
;;  * @param {symbol} name - The Scheme name.
;;  * @param {integer} arity - How many characters.
;;  * @param {procedure} relation - Two operands to an expression.
;;  * @returns {list} A table entry.
;;  */
(define (character-comparison name arity relation)
  (list name arity all-characters (lambda (ops) (each-to-next ops relation))))

;; /**
;;  * The entries of a comparison of characters, for two and for three.
;;  * @param {symbol} name - The Scheme name.
;;  * @param {procedure} relation - Two operands to an expression.
;;  * @returns {list} Table entries.
;;  */
(define (character-comparisons name relation)
  (list (character-comparison name 2 relation) (character-comparison name 3 relation)))

;; /**
;;  * The relation of two characters' code points by a JavaScript operator.
;;  * @param {string} op - The operator.
;;  * @returns {procedure}
;;  */
(define (by-code-point op)
  (lambda (a b) (js a ".codePoint " op " " b ".codePoint")))

;; /**
;;  * The entries for characters and for what a value is.
;;  */
(define character-expansions
  (append
    (character-comparisons 'char=? (lambda (a b) (js a " === " b)))
    (character-comparisons 'char<? (by-code-point "<"))
    (character-comparisons 'char>? (by-code-point ">"))
    (character-comparisons 'char<=? (by-code-point "<="))
    (character-comparisons 'char>=? (by-code-point ">="))
    (list
      (list 'char->integer 1 all-characters (lambda (ops) (js (car ops) ".codePoint")))
      (total 'char? 1 (lambda (ops) (js (car ops) " instanceof R.Char")))
      (total 'symbol? 1 (lambda (ops) (js (car ops) " instanceof R.SchemeSymbol")))
      ;; A string JavaScript made is a string too.
      (total 'string? 1 (lambda (ops) (js "typeof " (car ops) " === 'string' || " (car ops) " instanceof R.SchemeString")))
      (total 'vector? 1 (lambda (ops) (js "Array.isArray(" (car ops) ")")))
      (total 'boolean? 1 (lambda (ops) (js "typeof " (car ops) " === 'boolean'")))
      ;; Every procedure is a function: a closure, a continuation, a
      ;; primitive, a compiled procedure, a JavaScript function.
      (total 'procedure? 1 (lambda (ops) (js "typeof " (car ops) " === 'function'"))))))

;; /**
;;  * Whether an operand is a real held as a number -- an exact integer, or an
;;  * inexact real that is not an integer -- or an inexact integer, held in a
;;  * box of its double. A BigInt, a rational and a complex number are objects
;;  * of their own.
;;  * @param {list} ops - The operand, as an expression.
;;  * @returns {list} An expression.
;;  */
(define (held-double-test ops)
  (js "typeof " (car ops) " === 'number' || " (car ops) " instanceof R.Flonum"))

;; /**
;;  * Whether an operand is an integer held as a number -- an exact integer in
;;  * the safe range -- or an inexact integer's box.
;;  * @param {list} ops - The operand, as an expression.
;;  * @returns {list} An expression.
;;  */
(define (held-integer-test ops)
  (js "Number.isInteger(" (car ops) ") || " (car ops) " instanceof R.Flonum"))

;; /**
;;  * The double an operand that passed `held-double-test` or
;;  * `held-integer-test` holds: the number, or its box's.
;;  * @param {list} op - The operand's expression.
;;  * @returns {list} An expression.
;;  */
(define (held-double op)
  (js "(typeof " op " === 'number' ? " op " : " (property-object op) ".value)"))

;; /**
;;  * The test that a vector and an index are an array and an index inside it:
;;  * an exact unsigned 32-bit integer, which is a JavaScript number, below the
;;  * length. Using `(i >>> 0) === i` after `typeof i === 'number'` checks both
;;  * integrality and non-negativity without a `Number.isInteger` call, keeping
;;  * vector-heavy loops compact for JIT inlining budgets while still rejecting
;;  * BigInts, boxed inexact integers (`Flonum`), negative numbers, and floats.
;;  * An index written as a natural number needs only the bound.
;;  * @param {list} ops - The vector and the index, as expressions.
;;  * @returns {list} An expression.
;;  */
(define (vector-index-test ops)
  (let ((v (car ops)) (i (cadr ops)))
    (js "Array.isArray(" v ") && "
        (if (natural-literal? i) '() (js "typeof " i " === 'number' && (" i " >>> 0) === " i " && "))
        i " < " (property-object v) ".length")))

;; /**
;;  * Whether an operand is a natural number written out.
;;  * @param {list} op - The operand's expression.
;;  * @returns {boolean}
;;  */
(define (natural-literal? op)
  (and (pair? op) (null? (cdr op)) (string? (car op))
       (let ((n (string->number (car op))))
         (and n (exact-integer? n) (>= n 0)))))

;; /**
;;  * An operand as what a property is read of: in parentheses if it is a
;;  * number written out, since JavaScript reads `1.car` as a malformed number
;;  * and `-2.cdr` as the negation of a property of 2.
;;  * @param {list} op - The operand's expression.
;;  * @returns {list} An expression.
;;  */
(define (property-object op)
  (let ((first (and (pair? op) (car op))))
    (if (and (string? first)
             (> (string-length first) 0)
             (let ((c (string-ref first 0)))
               (or (char-numeric? c) (char=? c #\-))))
        (js "(" op ")")
        op)))

;; /**
;;  * Unary negation of a JavaScript expression, parenthesizing a negative
;;  * numeric literal so `-` never merges with a leading `-` into `--`.
;;  * @param {list} op - The operand's expression.
;;  * @returns {list} An expression.
;;  */
(define (negate-js op)
  (if (and (pair? op) (null? (cdr op)) (string? (car op))
           (> (string-length (car op)) 0)
           (char=? (string-ref (car op) 0) #\-))
      (js "-(" op ")")
      (js "-" op)))

;; /**
;;  * Binary `min` or `max` expansion: against an inexact constant uses `Math.min`
;;  * / `Math.max` with `R.inexactReal`; on two 32-bit exact integers uses a direct
;;  * ternary; otherwise delegates to the 2-arg runtime helper (`R.min2`/`R.max2`)
;;  * which handles mixed exactness contagion, `Flonum` boxes, `NaN`, and tower
;;  * fallbacks without rest-array allocation.
;;  * @param {symbol} name - `'min` or `'max`.
;;  * @param {string} cmp - `"<"` or `">"`.
;;  * @param {string} math-fn - `"Math.min"` or `"Math.max"`.
;;  * @param {symbol} local - Runtime helper local (`$min2` or `$max2`).
;;  * @returns {list} A table entry.
;;  */
(define (numeric-extrema name cmp math-fn local)
  (list name 2 (lambda (ops) #f)
        (cons local
              (lambda (ops helper nodes)
                (let ((ka (inexact-literal (car nodes)))
                      (kb (inexact-literal (cadr nodes)))
                      (a (car ops)) (b (cadr ops)))
                  (cond
                    ((and ka kb) (js "R.inexactReal(" math-fn "(" ka ", " kb "))"))
                    ((or ka kb)
                     (let* ((x (if ka b a))
                            (on-x (lambda (v)
                                    (js "R.inexactReal(" math-fn "(" (if ka ka v) ", " (if ka v kb) "))"))))
                       (js "(typeof " x " === 'number' ? " (on-x x)
                           " : " x " instanceof R.Flonum ? " (on-x (js (property-object x) ".value"))
                           " : " helper "(" a ", " b "))")))
                    (else
                     (let* ((small (small-integers-check ops nodes))
                            (variable (filter-map (lambda (operand node)
                                                    (and (not (safe-integer-constant? node)) operand))
                                                  ops nodes))
                            (numbers (map (lambda (x) (js "typeof " x " === 'number'")) variable)))
                       (cond
                         ((eq? small 'always) (js "(" a " " cmp " " b " ? " a " : " b ")"))
                         (small (js "(" (all-of (append numbers (list small)))
                                    " ? (" a " " cmp " " b " ? " a " : " b ") : "
                                    helper "(" a ", " b "))"))
                         (else (js helper "(" a ", " b ")")))))))))))

;; /**
;;  * A unary real math function (`sin`, `cos`, `tan`, `exp`, `atan`) whose result
;;  * is always an inexact real on any held number or `Flonum`.
;;  * @param {symbol} name - The Scheme name.
;;  * @param {string} math-fn - The `Math.*` function name.
;;  * @returns {list} A table entry.
;;  */
(define (unary-real-math name math-fn)
  (list name 1 held-double-test
        (lambda (ops) (js "R.inexactReal(" math-fn "(" (held-double (car ops)) "))"))))

;; /**
;;  * A unary rounding primitive (`floor`, `ceiling`, `truncate`): exact integers
;;  * and `Flonum` boxes return themselves unchanged; non-integral doubles round
;;  * and box as an inexact real.
;;  * @param {symbol} name - The Scheme name.
;;  * @param {string} math-fn - The `Math.*` function name.
;;  * @returns {list} A table entry.
;;  */
(define (unary-rounding name math-fn)
  (list name 1 held-double-test
        (lambda (ops)
          (let ((x (car ops)))
            (js "(typeof " x " === 'number' ? (Number.isInteger(" x ") ? " x
                " : R.inexactReal(" math-fn "(" x "))) : " x ")")))))

;; /**
;;  * Whether an operand is a JavaScript string literal written out.
;;  * @param {list} op - The operand's expression.
;;  * @returns {boolean}
;;  */
(define (string-literal? op)
  (and (pair? op) (null? (cdr op)) (string? (car op))
       (>= (string-length (car op)) 2)
       (char=? (string-ref (car op) 0) #\")))

;; /**
;;  * The test that a bytevector and an index are a `Uint8Array` and an exact
;;  * unsigned 32-bit integer inside it.
;;  * @param {list} ops - The bytevector and index (plus optional byte value).
;;  * @returns {list} An expression.
;;  */
(define (bytevector-index-test ops)
  (let ((bv (car ops)) (i (cadr ops)))
    (js bv " instanceof Uint8Array && "
        (if (natural-literal? i) '() (js "typeof " i " === 'number' && (" i " >>> 0) === " i " && "))
        i " < " (property-object bv) ".length")))

;; /**
;;  * `(values e1 ... ek)` of one value, which is the value itself, and of 2
;;  * through 8, a `Values` made directly rather than by the primitive, which
;;  * makes a rest array of its arguments and is called through a call site:
;;  * the values a procedure returns to a `let-values` that takes them apart
;;  * where it is written (`lower-values-in-place` in ir.scm).
;;  */
(define values-expansions
  (cons (total 'values 1 (lambda (ops) (car ops)))
        (map (lambda (arity)
               (total 'values arity
                      (lambda (ops) (js "new R.Values([" (join-exprs ops ", ") "])"))))
             (iota 7 2))))

;; /**
;;  * `(apply f a ... list)` with up to three arguments before the list, a call
;;  * of the runtime's `applyList` and the rest, which call `f` with the list's
;;  * elements as its arguments where its entry takes Scheme values, and leave
;;  * anything else to the primitive (src/compiler/runtime.js). Each is a call
;;  * site (`call-site-expansion?`), since what it calls may capture a
;;  * continuation or move its frames to the heap. In tail position the call
;;  * is a tail call (`emit-tail-apply!` in emit.scm).
;;  */
(define apply-expansions
  (map (lambda (arity helper) (total 'apply arity helper))
       '(2 3 4 5)
       '($applyList $applyList1 $applyList2 $applyList3)))

;; ---------------------------------------------------------------------------
;; Comparisons against a literal
;; ---------------------------------------------------------------------------
;;
;; Called, `equal?` walks both of its operands, asking at each step what kind
;; of value each is, though one of them is a datum written into the program:
;; 45 ns against a list of three (`run_codegen.js`'s `match-and-quasiquote`
;; group). Against a small literal whose leaves `===` compares as `eqv?` does
;; -- symbols, booleans, the empty list, characters, exact integers in the
;; safe range (`eqv-by-identity?`) -- the walk is written out where the call
;; is: a test that the operand is a pair for each of the literal's pairs, and
;; a `===` for each leaf, against the leaf written out or, for a symbol or a
;; character, read from the literal itself. `member`, `memv` and `memq` of a
;; short literal list of such data test each item so and answer the literal's
;; own tail, as they do called. All four are `(scheme core)`'s procedures
;; written in Scheme, which `(scheme base)` exports, not primitives, so they
;; are expanded only where the name is that procedure for good
;; (`library-procedure-globals` in driver.scm).

;; The most pairs and leaves a literal `equal?` compares with where it is
;; written: the code is one test for each.
(define literal-comparison-size 12)

;; The most items a literal list `member`, `memv` or `memq` looks in where it
;; is written.
(define literal-membership-items 8)

;; /**
;;  * Whether `===` against a datum is `eqv?`'s test: the datum's identity is
;;  * its value, or it is an exact integer in the safe range, which is a
;;  * JavaScript number (`eqv-by-identity?`).
;;  * @param {*} datum - The datum.
;;  * @returns {boolean}
;;  */
(define (identity-datum? datum)
  (or (symbol? datum) (boolean? datum) (null? datum) (char? datum)
      (and (exact-integer? datum) (<= -9007199254740991 datum 9007199254740991))))

;; /**
;;  * Whether a datum is one `equal?` compares with where it is written: pairs
;;  * and leaves `identity-datum?` holds of, no more than
;;  * `literal-comparison-size` of them, so that a circular literal is not one.
;;  * @param {*} datum - The datum.
;;  * @returns {boolean}
;;  */
(define (comparable-literal? datum)
  (define (left datum budget)
    (cond ((<= budget 0) #f)
          ((pair? datum) (let ((rest (left (car datum) (- budget 1)))) (and rest (left (cdr datum) rest))))
          ((identity-datum? datum) (- budget 1))
          (else #f)))
  (and (left datum literal-comparison-size) #t))

;; /**
;;  * Whether an operand is a constant `comparable-literal?` holds of.
;;  * @param {list} node - The operand's IR node.
;;  * @returns {boolean}
;;  */
(define (comparable-constant? node)
  (and (eq? (car node) 'const) (comparable-literal? (cadr node))))

;; /**
;;  * Whether an operand is a constant proper list of no more than
;;  * `literal-membership-items` items, each of which `item?` holds of.
;;  * @param {procedure} item? - What each item must be.
;;  * @returns {procedure} A test of the operands' IR nodes, for the list's.
;;  */
(define (literal-list-of item?)
  (lambda (nodes)
    (let ((list-node (cadr nodes)))
      (and (eq? (car list-node) 'const)
           (let each ((items (cadr list-node)) (count 0))
             (cond ((null? items) #t)
                   ((and (pair? items) (< count literal-membership-items) (item? (car items)))
                    (each (cdr items) (+ count 1)))
                   (else #f)))))))

;; /**
;;  * The test that a value is `equal?` to a datum `comparable-literal?` holds
;;  * of, as JavaScript.
;;  * @param {list} value - The value's expression, read more than once.
;;  * @param {*} datum - The datum.
;;  * @param {list} literal - The datum's own expression, for a leaf that is
;;  *   read from it.
;;  * @returns {list} An expression.
;;  */
(define (equal-to-datum value datum literal)
  (cond ((pair? datum)
         (let ((at (property-object value)))
           (js value " instanceof R.Cons && "
               (equal-to-datum (js at ".car") (car datum) (js literal ".car")) " && "
               (equal-to-datum (js at ".cdr") (cdr datum) (js literal ".cdr")))))
        ((null? datum) (js value " === null"))
        ((boolean? datum) (js value (if datum " === true" " === false")))
        ((exact-integer? datum) (js value " === " (number->string datum)))
        (else (js value " === " literal))))

;; /**
;;  * `(equal? a b)` with an operand `comparable-constant?`, the other compared
;;  * with its structure.
;;  * @param {list} ops - The operand expressions.
;;  * @param {boolean} helper - No helper.
;;  * @param {list} nodes - The operands' IR nodes.
;;  * @returns {list} An expression.
;;  */
(define (literal-equal ops helper nodes)
  (if (comparable-constant? (cadr nodes))
      (equal-to-datum (car ops) (cadr (cadr nodes)) (cadr ops))
      (equal-to-datum (cadr ops) (cadr (car nodes)) (car ops))))

;; /**
;;  * `(member x list)`, `(memv x list)` or `(memq x list)` of a literal list:
;;  * each item tested in turn, the list's own tail at the first found, #f if
;;  * none is.
;;  * @param {list} ops - The operand expressions.
;;  * @param {boolean} helper - No helper.
;;  * @param {list} nodes - The operands' IR nodes.
;;  * @returns {list} An expression.
;;  */
(define (literal-membership ops helper nodes)
  (let each ((items (cadr (cadr nodes))) (tail (cadr ops)))
    (if (null? items)
        (js "false")
        (js (equal-to-datum (car ops) (car items) (js tail ".car")) " ? " tail " : "
            (each (cdr items) (js tail ".cdr"))))))

;; /**
;;  * The comparisons against a literal: `equal?` with one operand a literal
;;  * `comparable-literal?` holds of, `memv` and `memq` of a literal list of
;;  * data `identity-datum?` holds of, `member` of one of data
;;  * `comparable-literal?` holds of. Nothing need be true of the other
;;  * operand, so each expansion is always valid.
;;  */
(define literal-comparison-expansions
  (list (list 'equal? 2 (lambda (ops) #f) (cons #f literal-equal)
              (lambda (nodes) (any comparable-constant? nodes)))
        (list 'memv 2 (lambda (ops) #f) (cons #f literal-membership) (literal-list-of identity-datum?))
        (list 'memq 2 (lambda (ops) #f) (cons #f literal-membership) (literal-list-of identity-datum?))
        (list 'member 2 (lambda (ops) #f) (cons #f literal-membership)
              (literal-list-of comparable-literal?))))

;; /**
;;  * Fixed-arity `(list e1 ... ek)` expansions for 0 through 8 arguments,
;;  * building nested `new R.Cons(...)` cells directly without a rest array or
;;  * generic call site.
;;  */
(define list-expansions
  (map (lambda (arity)
         (total 'list arity
                (lambda (ops)
                  (fold-right (lambda (op tail) (js "new R.Cons(" op ", " tail ")"))
                              (js "null")
                              ops))))
       (iota 9)))

;; /**
;;  * Fixed-arity `(vector e1 ... ek)` expansions for 0 through 8 arguments: a
;;  * vector is a JavaScript array (`vector` in src/core/primitives/vector.js
;;  * answers its rest array), so an array written out is a fresh one, made
;;  * with no rest array and no call. `ray` in benchmarks/r7rs/src builds a
;;  * point so at every intersection it finds, in tail position, where the
;;  * call was a pending tail call.
;;  */
(define vector-expansions
  (map (lambda (arity)
         (total 'vector arity (lambda (ops) (js "[" (join-exprs ops ", ") "]"))))
       (iota 9)))

;; /**
;;  * Fixed-arity `(string-append s1 ... sk)` expansions for 0 through 8
;;  * arguments, chaining JavaScript `+` into a fresh mutable `R.SchemeString`
;;  * while omitting redundant type/toString checks on string literals.
;;  */
(define string-append-expansions
  (cons
    (total 'string-append 0 (lambda (ops) (js "new R.SchemeString(\"\")")))
    (map (lambda (arity)
           (list 'string-append arity
                 (lambda (ops)
                   (let ((vars (remove string-literal? ops)))
                     (and (pair? vars)
                          (all-of (map (lambda (s)
                                         (js "(typeof " s " === 'string' || " s " instanceof R.SchemeString)"))
                                       vars)))))
                 (lambda (ops)
                   (let ((parts (map (lambda (s)
                                       (if (string-literal? s)
                                           s
                                           (js "(typeof " s " === 'string' ? " s " : " (property-object s) ".toString())")))
                                     ops)))
                     (js "new R.SchemeString("
                         (fold (lambda (e acc) (js acc " + " e)) (car parts) (cdr parts))
                         ")")))))
         (iota 8 1))))

;; ---------------------------------------------------------------------------
;; JavaScript objects
;; ---------------------------------------------------------------------------
;;
;; Dot notation and object literals read as calls of primitives: `o.p` as
;; `(js-ref o "p")`, `(set! o.p v)` as `(js-set! o "p" v)`, `(o.m a)` as
;; `(js-invoke o "m" a)` (reader.scm, expander.scm), and `#{(k v) ...}` as
;; `(js-obj 'k v ...)`. Each primitive reads, writes or calls `obj[prop]` with
;; the name it is given as it runs, so every property any program in the
;; process reads is read at one site, which V8 looks up by hashing once it has
;; seen more than four shapes of object, and every method called is called
;; from one. Where the name is a string written in the code, as dot notation
;; always writes it, the read, the write and the method's lookup are the
;; code's own instead, each at a site of its own that keeps to the shapes of
;; objects it meets; an object literal is a JavaScript one, made with its
;; shape known; and the arguments are passed as JavaScript passes them, with
;; no array.
;;
;; The conversions are the primitives' own: a value read is converted by
;; `storedToScheme`, a value stored by `storable` and noted by
;; `noteSchemeStore` (src/core/interpreter/js_interop.js,
;; src/extras/primitives/interop.js), and a method or constructor is called by
;; the runtime's fixed-arity helpers, which convert its arguments and result
;; as `js-invoke` and `js-new` do and keep compiled frames from moving while it
;; runs (`invoke0` and the rest in src/compiler/runtime.js); a method that is a
;; compiled procedure they call as compiled code calls one, so a method's call
;; is a call site (`call-site-expansion?`). Anything else --
;; no object, no function, a name computed as the code runs -- is the
;; primitive's, which signals its errors.

;; /**
;;  * Whether an operand is a string written in the code: a property's name.
;;  * @param {list} node - The operand's IR node.
;;  * @returns {boolean}
;;  */
(define (property-name-node? node)
  (and (eq? (car node) 'const) (string? (cadr node))))

;; /**
;;  * Whether a string can follow a `.` in JavaScript: an identifier of ASCII
;;  * letters, digits, `$` and `_`, not beginning with a digit. JavaScript's
;;  * reserved words are property names too.
;;  * @param {string} s - The name.
;;  * @returns {boolean}
;;  */
(define (dot-name? s)
  (and (> (string-length s) 0)
       (let ((ascii-word? (lambda (c)
                            (or (char<=? #\a c #\z) (char<=? #\A c #\Z) (char=? c #\$) (char=? c #\_)))))
         (and (ascii-word? (string-ref s 0))
              (string-every (lambda (c) (or (ascii-word? c) (char<=? #\0 c #\9))) s)))))

;; /**
;;  * A property of an object, as JavaScript reads or writes it by a name
;;  * written in the code: `o.name`, or `o["name"]` where the name is no
;;  * identifier, which V8 compiles to the same named access.
;;  * @param {list} object - The object's expression.
;;  * @param {string} name - The property's name.
;;  * @returns {list} An expression.
;;  */
(define (named-property object name)
  (if (dot-name? name)
      (js (property-object object) "." name)
      (js (property-object object) "[" (js-string name) "]")))

;; /**
;;  * The test that an operand is an object a property can be read of, as the
;;  * primitives require: neither null, which is also the empty list, nor
;;  * undefined.
;;  * @param {list} ops - The object first.
;;  * @returns {list} An expression.
;;  */
(define (property-holder-test ops)
  (js (car ops) " != null"))

;; /**
;;  * Whether an operand is written as a JavaScript value Scheme would store
;;  * as it is: a string literal, a boolean, null or undefined. Any other is
;;  * made `storable` as it is stored.
;;  * @param {list} op - The operand's expression.
;;  * @returns {boolean}
;;  */
(define (stored-as-written? op)
  (or (string-literal? op)
      (and (pair? op) (null? (cdr op)) (string? (car op))
           (member (car op) '("true" "false" "null" "undefined")))))

;; /**
;;  * The keys of a `js-obj` call whose keys are all written in the code, each
;;  * a symbol or a string, as JavaScript strings, or #f. A key `__proto__`
;;  * sets an object literal's prototype rather than a property, so a call
;;  * with one is left to the primitive, which assigns it.
;;  * @param {list} nodes - The call's operands' IR nodes, keys and values
;;  *   alternating.
;;  * @returns {list|boolean}
;;  */
(define (object-literal-keys nodes)
  (let loop ((nodes nodes) (keys '()))
    (cond ((null? nodes) (reverse keys))
          ((null? (cdr nodes)) #f)
          (else
           (let* ((node (car nodes))
                  (key (and (eq? (car node) 'const)
                            (cond ((symbol? (cadr node)) (symbol->string (cadr node)))
                                  ((string? (cadr node)) (cadr node))
                                  (else #f)))))
             (and key
                  (not (string=? key "__proto__"))
                  (loop (cddr nodes) (cons key keys))))))))

;; /**
;;  * The values of a `js-obj` call, every second operand.
;;  * @param {list} ops - Keys and values alternating.
;;  * @returns {list}
;;  */
(define (object-literal-values ops)
  (if (null? ops) '() (cons (cadr ops) (object-literal-values (cddr ops)))))

;; /**
;;  * The most arguments a method called or a class constructed inline is
;;  * given: one more than `fillRect` takes. Beyond, the primitive.
;;  */
(define most-inline-arguments 5)

;; /**
;;  * The name an operand that is a property's name writes (`property-name-node?`).
;;  * @param {list} node - The operand's IR node.
;;  * @returns {string}
;;  */
(define (property-name node) (cadr node))

;; /**
;;  * The entries for reading, writing and calling JavaScript objects. Each
;;  * names the property by its operand's IR node, so its value is the form
;;  * that is given the nodes, with the runtime value it calls.
;;  */
(define interop-expansions
  (append
    (list
      (list 'js-ref 2 property-holder-test
            (cons '$stored
                  (lambda (ops helper nodes)
                    (let ((o (car ops)))
                      (js helper "(" o ", " (cadr ops) ", "
                          (named-property o (property-name (cadr nodes))) ")"))))
            (lambda (nodes) (property-name-node? (cadr nodes))))
      (list 'js-set! 3 property-holder-test
            (cons '$storable
                  (lambda (ops helper nodes)
                    (let ((o (car ops)) (key (cadr ops)) (v (caddr ops)))
                      (js "(" (named-property o (property-name (cadr nodes))) " = "
                          (if (stored-as-written? v) v (js helper "(" v ")"))
                          (if (stored-as-written? v)
                              '()
                              (js ", (typeof " v " === 'number' || " v " instanceof R.Flonum) && R.noteSchemeStore("
                                  o ", " key ", " v ")"))
                          ", undefined)"))))
            (lambda (nodes) (property-name-node? (cadr nodes))))
      (total 'js-null? 1 (lambda (ops) (js (car ops) " === null")))
      (total 'js-undefined? 1 (lambda (ops) (js (car ops) " === undefined")))
      ;; What JavaScript will see: a Scheme string arrives as a string.
      (total 'js-typeof 1
             (lambda (ops)
               (let ((x (car ops)))
                 (js "(" x " instanceof R.SchemeString ? \"string\" : typeof " x ")")))))
    ;; A method's call and a construction, of each arity inline.
    (map (lambda (n helper)
           (list 'js-invoke (+ n 2) property-holder-test
                 (cons helper
                       (lambda (ops helper nodes)
                         (let ((o (car ops)))
                           (js helper "(" o ", " (named-property o (property-name (cadr nodes)))
                               (append-map (lambda (a) (js ", " a)) (cddr ops)) ")"))))
                 (lambda (nodes) (property-name-node? (cadr nodes)))))
         (iota (+ most-inline-arguments 1))
         '($invoke0 $invoke1 $invoke2 $invoke3 $invoke4 $invoke5))
    (map (lambda (n helper)
           (list 'js-new (+ n 1)
                 (lambda (ops) (js "typeof " (car ops) " === 'function'"))
                 helper))
         (iota (+ most-inline-arguments 1))
         '($construct0 $construct1 $construct2 $construct3 $construct4 $construct5))
    ;; An object literal of keys written in the code, of up to sixteen
    ;; properties: JavaScript's own literal.
    (map (lambda (n)
           (list 'js-obj (* 2 n) (lambda (ops) #f)
                 (cons '$storable
                       (lambda (ops helper nodes)
                         (js "{"
                             (join-exprs (map (lambda (key value)
                                                (js (if (dot-name? key) key (js-string key)) ": "
                                                    (if (stored-as-written? value) value (js helper "(" value ")"))))
                                              (object-literal-keys nodes)
                                              (object-literal-values ops))
                                         ", ")
                             "}")))
                 object-literal-keys))
         (iota 17))))

;; /**
;;  * Binary SRFI 151 bitwise expansion (`bitwise-and`, `bitwise-ior`,
;;  * `bitwise-xor`): runs JavaScript's 32-bit operator inline when both
;;  * operands are 32-bit signed integers, and calls the direct 2-arg runtime
;;  * helper (`R.bitAnd` / `R.bitIor` / `R.bitXor`) otherwise for 53-bit integers,
;;  * BigInts, and type errors.
;;  * @param {symbol} name - The Scheme name.
;;  * @param {string} op - The JavaScript operator (`"&"`, `"|"`, `"^"`).
;;  * @param {symbol} local - The runtime helper's local name.
;;  * @returns {list} A table entry.
;;  */
(define (bitwise-binary name op local)
  (list name 2 (lambda (ops) #f)
        (cons local
              (lambda (ops helper nodes)
                (let* ((a (car ops)) (b (cadr ops))
                       (small (small-integers-check ops nodes))
                       (variable (filter-map (lambda (operand node)
                                               (and (not (safe-integer-constant? node)) operand))
                                             ops nodes))
                       (numbers (map (lambda (x) (js "typeof " x " === 'number'")) variable)))
                  (cond ((eq? small 'always) (js "(" a " " op " " b ")"))
                        ((not small) (js helper "(" a ", " b ")"))
                        (else (js "((" (all-of (append numbers (list small))) ") ? ("
                                  a " " op " " b ") : " helper "(" a ", " b "))"))))))))

;; /**
;;  * SRFI 151 bitwise expansions registered under both their public library names
;;  * and their internal `%`-prefixed primitive names (so both `(srfi 151)` itself
;;  * and its importers inline them).
;;  */
(define bitwise-expansions
  (append-map
    (lambda (pair)
      (let ((pub (car pair)) (priv (cdr pair)))
        (append-map
          (lambda (name)
            (case pub
              ((bitwise-and) (list (bitwise-binary name "&" '$bitAnd)))
              ((bitwise-ior) (list (bitwise-binary name "|" '$bitIor)))
              ((bitwise-xor) (list (bitwise-binary name "^" '$bitXor)))
              ((bitwise-not)
               (list (list name 1
                           (lambda (ops)
                             (let ((x (car ops)))
                               (js "typeof " x " === 'number' && (" x " | 0) === " x)))
                           (lambda (ops) (js "~" (car ops))))))
              ((arithmetic-shift)
               (list (list name 2
                           (lambda (ops)
                             (let ((i (car ops)) (k (cadr ops)))
                               (js "typeof " i " === 'number' && (" i " | 0) === " i
                                   " && typeof " k " === 'number' && (" k " | 0) === " k
                                   " && (" k " <= 0 ? " k " >= -31 : (" k " < 32 && ((" i " << " k ") >> " k ") === " i "))")))
                           (lambda (ops)
                             (let ((i (car ops)) (k (cadr ops)))
                               (js "(" k " <= 0 ? " i " >> " (negate-js k) " : " i " << " k ")"))))))
              ((bit-set?)
               (list (list name 2 (lambda (ops) #f)
                           (cons '$bitSet
                                 (lambda (ops helper nodes)
                                   (let* ((k (car ops)) (i (cadr ops))
                                          (k-node (car nodes))
                                          (k-const-32? (and (eq? (car k-node) 'const)
                                                            (exact-integer? (cadr k-node))
                                                            (<= 0 (cadr k-node) 31))))
                                     (cond ((and (eq? (car k-node) 'const) (not k-const-32?))
                                            (js helper "(" k ", " i ")"))
                                           (k-const-32?
                                            (js "((typeof " i " === 'number' && (" i " | 0) === " i ") ? (((" i " >> " k ") & 1) !== 0) : " helper "(" k ", " i "))"))
                                           (else
                                            (js "((typeof " k " === 'number' && (" k " >>> 0) === " k " && " k " < 32 && typeof " i " === 'number' && (" i " | 0) === " i ") ? (((" i " >> " k ") & 1) !== 0) : " helper "(" k ", " i "))")))))))))))
          (list pub priv))))
    '((bitwise-and . %bitwise-and)
      (bitwise-ior . %bitwise-ior)
      (bitwise-xor . %bitwise-xor)
      (bitwise-not . %bitwise-not)
      (arithmetic-shift . %arithmetic-shift)
      (bit-set? . %bit-set?))))

;; /**
;;  * Every primitive with an inline expansion.
;;  */
(define inline-expansions
  (append
    (list
      ;; Arithmetic and comparison: inline on two numbers, the runtime's
      ;; otherwise, tower fallback.
      (numeric-arithmetic '+ "+" '$add)
      (numeric-arithmetic '- "-" '$sub)
      (numeric-arithmetic '* "*" '$mul)
      ;; Unary negation: preserves exact +0 while flipping Flonum -0.0 / +0.0.
      (list '- 1 held-double-test
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' ? (" x " === 0 ? 0 : " (negate-js x) ") : new R.Flonum(-" (property-object x) ".value))"))))
      ;; Binary and unary division: inline on inexact doubles and exact
      ;; integer-divisible pairs; delegates exact fractions and errors to `$div`.
      (list '/ 2 (lambda (ops) #f)
            (cons '$div
                  (lambda (ops helper nodes)
                    (if (inexact-constant-operand? nodes)
                        (against-inexact-constant ops nodes "/" helper
                                                  (lambda (e) (js "R.inexactReal(" e ")")))
                        (let ((a (car ops)) (b (cadr ops)))
                          (js "(typeof " a " === 'number' && typeof " b " === 'number'"
                              " ? (!Number.isInteger(" a ") || !Number.isInteger(" b ")"
                              " ? R.inexactReal(" a " / " b ")"
                              " : (" b " !== 0 && " a " % " b " === 0 ? (" a " / " b ") + 0 : "
                              helper "(" a ", " b "))) : " helper "(" a ", " b "))"))))))
      (list '/ 1
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' && !Number.isInteger(" x ")) || " x " instanceof R.Flonum")))
            (lambda (ops) (js "R.inexactReal(1 / " (held-double (car ops)) ")")))
      (numeric-extrema 'min "<" "Math.min" '$min2)
      (numeric-extrema 'max ">" "Math.max" '$max2)
      (numeric-comparison '< "<" '$lt)
      (numeric-comparison '> ">" '$gt)
      (numeric-comparison '<= "<=" '$le)
      (numeric-comparison '>= ">=" '$ge)
      (numeric-comparison '= "===" '$numEq)
      ;; Inexact math, rounding, conversions, and numeric predicates.
      (list 'abs 1 held-double-test
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' ? (" x " < 0 ? " (negate-js x) " : " x ") : R.inexactReal(Math.abs(" (property-object x) ".value)))"))))
      (unary-rounding 'floor "Math.floor")
      (unary-rounding 'ceiling "Math.ceil")
      (unary-rounding 'truncate "Math.trunc")
      (list 'round 1 held-double-test
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' ? (Number.isInteger(" x ") ? " x " : R.roundDouble(" x ")) : " x ")"))))
      ;; Only inexact arguments take `Math.sqrt`/`Math.log` inline so exact
      ;; squares like `(sqrt 4)` and `(log 1)` stay exact via the primitive.
      (list 'sqrt 1
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' && !Number.isInteger(" x ") && " x " >= 0) || (" x " instanceof R.Flonum && " (property-object x) ".value >= 0)")))
            (lambda (ops) (js "R.inexactReal(Math.sqrt(" (held-double (car ops)) "))")))
      (list 'log 1
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' && !Number.isInteger(" x ") && " x " > 0) || (" x " instanceof R.Flonum && " (property-object x) ".value > 0)")))
            (lambda (ops) (js "R.inexactReal(Math.log(" (held-double (car ops)) "))")))
      (unary-real-math 'sin "Math.sin")
      (unary-real-math 'cos "Math.cos")
      (unary-real-math 'tan "Math.tan")
      (unary-real-math 'exp "Math.exp")
      (unary-real-math 'atan "Math.atan")
      (list 'atan 2
            (lambda (ops) (js "(" (held-double-test (list (car ops))) ") && (" (held-double-test (list (cadr ops))) ")"))
            (lambda (ops) (js "R.inexactReal(Math.atan2(" (held-double (car ops)) ", " (held-double (cadr ops)) "))")))
      (list 'inexact 1 held-double-test
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' ? (Number.isInteger(" x ") ? R.inexactReal(" x ") : " x ") : " x ")"))))
      (list 'exact 1
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' && Number.isInteger(" x ")) || (" x " instanceof R.Flonum && Number.isSafeInteger(" (property-object x) ".value))")))
            ;; An inexact integer's exact value is its box's number, with
            ;; `+ 0` making -0 0. Where it fits in 32 bits it is `| 0`
            ;; instead: the same number, but one V8 holds as a small
            ;; integer, where the box's is a double, and every vector or
            ;; record field it is stored in would hold doubles from then on
            ;; -- quicksort's vector of `(exact (floor ...))` ran 1.07x
            ;; faster so.
            (lambda (ops)
              (let* ((x (car ops))
                     (v (js (property-object x) ".value")))
                (js "(typeof " x " === 'number' ? " x " : (" v " | 0) === " v " ? " v " | 0 : " v " + 0)"))))
      (total 'number? 1
             (lambda (ops)
               (let ((x (car ops)))
                 (js "typeof " x " === 'number' || typeof " x " === 'bigint' || " x " instanceof R.Flonum || " x " instanceof R.Rational || " x " instanceof R.Complex"))))
      (list 'real? 1
            (lambda (ops) (js "!(" (car ops) " instanceof R.Complex)"))
            (lambda (ops)
              (let ((x (car ops)))
                (js "typeof " x " === 'number' || typeof " x " === 'bigint' || " x " instanceof R.Flonum || " x " instanceof R.Rational"))))
      (list 'exact? 1
            (lambda (ops)
              (let ((x (car ops)))
                (js "typeof " x " === 'number' || typeof " x " === 'bigint' || " x " instanceof R.Flonum")))
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' ? Number.isInteger(" x ") : typeof " x " === 'bigint')"))))
      (list 'inexact? 1
            (lambda (ops)
              (let ((x (car ops)))
                (js "typeof " x " === 'number' || typeof " x " === 'bigint' || " x " instanceof R.Flonum")))
            (lambda (ops)
              (let ((x (car ops)))
                (js "(typeof " x " === 'number' ? !Number.isInteger(" x ") : " x " instanceof R.Flonum)"))))
      (total 'eof-object? 1 (lambda (ops) (js (car ops) " === R.EOF_OBJECT")))
      ;; The parts of an inexact complex number, which are doubles, read
      ;; directly and made Scheme's inexact reals; any other number, the
      ;; primitive. Called as global procedures, they were an eighth of
      ;; benchmarks/r7rs/src/mbrotZ.scm's time.
      (list 'real-part 1 inexact-complex-test
            (lambda (ops) (js "R.inexactReal(" (property-object (car ops)) ".real)")))
      (list 'imag-part 1 inexact-complex-test
            (lambda (ops) (js "R.inexactReal(" (property-object (car ops)) ".imag)")))
      ;; Pairs: the representation is a plain class, so these are direct.
      (list 'car 1
            (lambda (ops) (js (car ops) " instanceof R.Cons"))
            (lambda (ops) (js (property-object (car ops)) ".car")))
      (list 'cdr 1
            (lambda (ops) (js (car ops) " instanceof R.Cons"))
            (lambda (ops) (js (property-object (car ops)) ".cdr")))
      (list 'set-car! 2
            (lambda (ops) (js (car ops) " instanceof R.Cons"))
            (lambda (ops) (js "(" (property-object (car ops)) ".car = " (cadr ops) ", null)")))
      (list 'set-cdr! 2
            (lambda (ops) (js (car ops) " instanceof R.Cons"))
            (lambda (ops) (js "(" (property-object (car ops)) ".cdr = " (cadr ops) ", null)")))
      (total 'cons 2 (lambda (ops) (js "new R.Cons(" (car ops) ", " (cadr ops) ")")))
      (total 'pair? 1 (lambda (ops) (js (car ops) " instanceof R.Cons")))
      (total 'null? 1 (lambda (ops) (js (car ops) " === null")))
      (total 'not 1 (lambda (ops) (js (car ops) " === false")))
      (total 'eq? 2 (lambda (ops) (js (car ops) " === " (cadr ops))))
      ;; Bytevectors are Uint8Arrays: inline type, length, ref, and u8-checked set!.
      (total 'bytevector? 1 (lambda (ops) (js (car ops) " instanceof Uint8Array")))
      (list 'bytevector-length 1
            (lambda (ops) (js (car ops) " instanceof Uint8Array"))
            (lambda (ops) (js (property-object (car ops)) ".length")))
      (list 'bytevector-u8-ref 2 bytevector-index-test
            (lambda (ops) (js (property-object (car ops)) "[" (cadr ops) "]")))
      (list 'bytevector-u8-set! 3
            (lambda (ops)
              (let ((b (caddr ops)))
                (js (bytevector-index-test ops) " && typeof " b " === 'number' && (" b " & 255) === " b)))
            (lambda (ops)
              (js "(" (property-object (car ops)) "[" (cadr ops) "] = " (caddr ops) ", undefined)")))
      ;; Vectors are JavaScript arrays. A read and a write are the array's,
      ;; inline where the vector is an array and the index an exact integer
      ;; inside it, and the primitive's otherwise, so every error is its own
      ;; (`vector-index-test`); calling the primitive through the generic call
      ;; path cost vector-heavy programs up to half their time.
      ;;
      ;; Each was a helper of the runtime first, and V8 keeps one record of the
      ;; arrays a function has read or written, for every caller in the process,
      ;; which inlining the helper copies into each: the compiler's own reads of
      ;; its vectors, run in the process before the program, cost `puzzle`
      ;; compiled there 1.07 times its time. A read inline, where each site has
      ;; a record of its own, made `puzzle` 1.07 times faster under the tier
      ;; and compiled in the process, `array1` 1.08, `quicksort` 1.04-1.09,
      ;; but `triangl`, which reads a board through vectors of indices,
      ;; 1.06-1.12 times slower, for no reason found
      ;; (`benchmarks/results/up-front-gap-2026-11-28/`). A write inline as
      ;; well, built ahead of time: `triangl` 1.16 times faster on V8 in Node,
      ;; `fft` 1.11 there and 1.09 on SpiderMonkey's shell, `array1` 1.38 on
      ;; SpiderMonkey's; but `array1` 1.08 slower on V8, in the loop of its
      ;; `create-x`, whose vector is held in a box: with V8's middle tier,
      ;; Maglev, turned off, or the vector out of its box, the store inline was
      ;; as fast as the helper's (`benchmarks/results/vector-writes-2026-11-29/`).
      (list 'vector-ref 2 vector-index-test
            (lambda (ops) (js (property-object (car ops)) "[" (cadr ops) "]")))
      (list 'vector-set! 3 vector-index-test
            (lambda (ops)
              (js "(" (property-object (car ops)) "[" (cadr ops) "] = " (caddr ops) ", null)")))
      (list 'vector-length 1
            (lambda (ops) (js "Array.isArray(" (car ops) ")"))
            (lambda (ops) (js (property-object (car ops)) ".length")))
      ;; Signs and parities, inline on the double of a real held as a number --
      ;; an exact integer, or an inexact real that is not an integer -- or of an
      ;; inexact integer's box, and for parity of an integer held either way,
      ;; its lowest bit, which `& 1` keeps for any integer a double holds, since
      ;; one past 2^53 is even; the primitive otherwise (`signPredicate` and
      ;; `parityPredicate` in src/core/primitives/math.js). As procedures of
      ;; `(scheme base)`, they were called through the generic call path: `odd?`
      ;; 6% of `benchmarks/r7rs/src/maze.scm`'s time in Chrome. A box sent to
      ;; the primitive, through `R.callBinding`, cost `simplex` and `ray`, whose
      ;; reals are often integral, 1.04 times their time, where the Scheme
      ;; procedures had compared it with zero through the runtime's `R.gt` and
      ;; the rest (`benchmarks/results/followups-2026-11-29/`).
      (list 'zero? 1 held-double-test (lambda (ops) (js (held-double (car ops)) " === 0")))
      (list 'positive? 1 held-double-test (lambda (ops) (js (held-double (car ops)) " > 0")))
      (list 'negative? 1 held-double-test (lambda (ops) (js (held-double (car ops)) " < 0")))
      (list 'odd? 1 held-integer-test (lambda (ops) (js "(" (held-double (car ops)) " & 1) !== 0")))
      (list 'even? 1 held-integer-test (lambda (ops) (js "(" (held-double (car ops)) " & 1) === 0")))
      ;; Exact division, inline on two integers and a divisor that is not zero,
      ;; as the primitives' own fast paths are (`dividingIntegers` in
      ;; src/core/primitives/math.js), the primitive otherwise: V8 in Node inlines
      ;; the primitive into compiled code, and V8 in Chrome does not, where
      ;; `benchmarks/r7rs/src/bv2string.scm` spent nearly half its time calling
      ;; it. `+ 0` makes JavaScript's -0 exact zero; `modulo` takes the sign of
      ;; the divisor, adding it to a remainder of the other sign.
      ;;
      ;; A quotient is the division truncated. An integer a number holds exactly
      ;; is below 2^53, so the division's rounding is less than the distance from
      ;; the true quotient to the next integer, and truncating it is exact. Of
      ;; two 32-bit integers it is truncated by `| 0`, JavaScript's idiom for
      ;; integer division, but for -2^31 over -1, whose quotient 32 bits cannot
      ;; hold; of others by `Math.trunc`, whose -0 `+ 0` makes zero.
      ;;
      ;; As `(a - a % b) / b`, JavaScriptCore in Safari computed the `%` on
      ;; doubles by calling `fmod`, a fifth of `benchmarks/r7rs/src/maze.scm`'s
      ;; time there, which divides by 2 to emulate bitwise operations. With
      ;; `Math.trunc` alone, V8 in Node ran `benchmarks/r7rs/src/bv2string.scm`,
      ;; whose random numbers divide by 8 and 16384, 1.09 times slower,
      ;; presumably dividing doubles where it had divided integers. As they are,
      ;; against `%`: `maze` 1.8-1.9 times faster in Safari, 1.6 on
      ;; JavaScriptCore's shell, 1.1 on V8 in Node; `bv2string` 1.04 in Safari,
      ;; 1.2 in Chrome and as fast in Node.
      (list 'quotient 2 exact-division-test
            (lambda (ops)
              (let ((a (car ops)) (b (cadr ops)))
                (js "((" a " | 0) === " a " && (" b " | 0) === " b " && " a " !== -2147483648 ? ("
                    a " / " b ") | 0 : Math.trunc(" a " / " b ") + 0)"))))
      (list 'remainder 2 exact-division-test
            (lambda (ops) (js "(" (car ops) " % " (cadr ops) " + 0)")))
      (list 'modulo 2 exact-division-test
            (lambda (ops) (let ((a (car ops)) (b (cadr ops)))
                            (js "((" a " % " b ") * " b " < 0 ? " a " % " b " + " b " : " a " % " b " + 0)"))))
      ;; An exact integer is a JavaScript number that is an integer, or a
      ;; `BigInt` past the safe range, and an inexact integer is boxed, so the
      ;; question is two of JavaScript's own, of any value. Called, it went
      ;; through the generic call path to a wrapper that reads `arguments`,
      ;; which SpiderMonkey makes an object for on every call:
      ;; `benchmarks/r7rs/src/maze.scm`'s `div` and `mod` ask it of each operand.
      (total 'exact-integer? 1
             (lambda (ops)
               (let ((x (car ops)))
                 (js "(typeof " x " === 'number' ? Number.isInteger(" x ") : typeof " x " === 'bigint')"))))
      ;; Only against a constant `===` is exact for. That is what `case` tests
      ;; its key with, one datum at a time; anything else calls the primitive.
      (list 'eqv? 2
            (lambda (ops) #f)
            (lambda (ops) (js (car ops) " === " (cadr ops)))
            (lambda (args) (any eqv-by-identity? args))))
    list-expansions
    vector-expansions
    values-expansions
    apply-expansions
    literal-comparison-expansions
    string-append-expansions
    (list
      (list 'string-length 1
            (lambda (ops)
              (let ((s (car ops)))
                (and (not (string-literal? s))
                     (js "typeof " s " === 'string' || " s " instanceof R.SchemeString"))))
            (lambda (ops) (js (property-object (car ops)) ".length")))
      (list 'string-ref 2
            (lambda (ops)
              (let ((s (car ops)) (i (cadr ops)))
                (js (if (string-literal? s)
                        '()
                        (js "(typeof " s " === 'string' || " s " instanceof R.SchemeString) && "))
                    (if (natural-literal? i)
                        '()
                        (js "typeof " i " === 'number' && (" i " >>> 0) === " i " && "))
                    i " < " (property-object s) ".length")))
            (lambda (ops)
              (js "R.makeChar(" (property-object (car ops)) ".codePointAt(" (cadr ops) "))")))
      (list 'string-set! 3
            (lambda (ops)
              (let ((s (car ops)) (i (cadr ops)) (c (caddr ops)))
                (js s " instanceof R.SchemeString && "
                    (if (natural-literal? i)
                        '()
                        (js "typeof " i " === 'number' && (" i " >>> 0) === " i " && "))
                    i " < " (property-object s) ".length && " c " instanceof R.Char")))
            (lambda (ops)
              (js "(" (property-object (car ops)) ".setChar(" (cadr ops) ", " (caddr ops) ".codePoint), undefined)"))))
    bitwise-expansions
    interop-expansions
    ;; Characters, and what a value is.
    character-expansions))

;; /**
;;  * The expansion for a call, if this primitive has one for these operands.
;;  * @param {symbol} name - The global called.
;;  * @param {list} args - The operands' IR nodes.
;;  * @returns {list|boolean} The table entry, or #f.
;;  */
(define (inline-expansion name args)
  (find (lambda (entry)
          (and (eq? (car entry) name)
               (= (cadr entry) (length args))
               (let ((applies? (cddddr entry)))
                 (or (null? applies?) ((car applies?) args)))))
        inline-expansions))

;; /**
;;  * Whether an expansion is a call site of the procedure making it: a place
;;  * it may suspend, which stores the room it leaves for what it calls first,
;;  * as a call does (`emit-guarded-inline!` in emit.scm). A method's call is
;;  * one: a method that is a compiled procedure -- a `define-class` method the
;;  * tier compiled -- is called as compiled code calls one (`invoke0` and the
;;  * rest in src/compiler/runtime.js), and may capture a continuation or move
;;  * its frames to the heap. So is `apply`'s, which calls any procedure.
;;  * @param {list} entry - An entry of `inline-expansions`.
;;  * @returns {boolean}
;;  */
(define (call-site-expansion? entry)
  (and (memq (car entry) '(js-invoke apply)) #t))

;; /**
;;  * The names that have an expansion at any arity, for the JavaScript side
;;  * to find out which of them are bound to their primitive.
;;  */
(define (inline-expansion-names) (delete-duplicates (map car inline-expansions) eq?))
