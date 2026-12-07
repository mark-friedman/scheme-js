;; raw.scm -- procedures on raw doubles
;;
;; An inexact real whose value is an integer is boxed
;; (src/core/interpreter/number_representation.js), and every operation on a
;; value the fast form cannot see the type of tests for a box first, and calls
;; the runtime's generic operation on one. A procedure on inexact reals meets
;; boxes wherever its values are integral -- `fibfp` in benchmarks/r7rs/src at
;; every call, `ray` in the coordinates of its spheres and eye, read from
;; vectors -- and each operation then allocates one, or takes the runtime's
;; generic path: `ray`'s `sphere-intersect` spent half its time in `R.sub`,
;; `R.mul` and `R.add`.
;;
;; So a procedure that only computes, and works on inexact reals, has a second
;; entry, `$proc$d`, in which its values are typed and its inexact ones are
;; JavaScript numbers. What it may do there: read its parameters and locals,
;; globals, vectors and pairs; do arithmetic, compare, and call the primitives
;; whose expansions only compute (`raw-pure-operators`); build vectors and
;; lists; and call itself, and other procedures of its unit, through their own
;; entries on raw doubles. What it may not: assign, write a vector, make a
;; closure, run a loop, call anything else. So nothing an entry does can be
;; seen but by what it answers, and an entry that meets a value it does not
;; take -- an exact integer where it took an inexact real, a complex number, a
;; symbol, a vector index out of range -- gives up (`R.rawMiss`, which throws
;; `R.rawFail`), and the procedure's fast form, which entered it, makes the
;; call the ordinary way from the start.
;;
;; A value in an entry is held one of four ways, its type:
;;
;;   d  a raw double: an inexact real's value, a JavaScript number;
;;   q  a raw double for an inexact real, or any Scheme value that is no
;;      JavaScript number -- what a procedure answers that may answer #f;
;;   s  a Scheme value, as the fast form holds it;
;;   b  a JavaScript boolean, which is a Scheme boolean.
;;
;; Arithmetic with an operand that is a raw double or an inexact constant is
;; done on doubles, R7RS making the result inexact, the other operands taken
;; for the reals they hold (`R.realDouble`). Arithmetic on two or more Scheme
;; values is done on doubles only if each is an inexact real (`R.rawDouble`):
;; on exact integers it is exact. Arithmetic on one Scheme value and exact
;; constants, as on a counter or an index, is the fast form's, by its
;; expansion. A parameter or local that some operation takes as a double, and
;; nothing as a Scheme value, is taken for an inexact real where it is bound
;; (`wants-double?`).
;;
;; A frame on raw doubles cannot be saved: its values are no Scheme values,
;; and it has no resumable form. So each call takes room from the stack, as a
;; compiled frame does (`depth-entry` in emit.scm), and one entered with none
;; throws `R.rawRoom`, which the attempt that entered it catches, the fast
;; form then making the call the ordinary way.
;;
;; The entry is entered from the procedure's head (`raw-head`) where it does
;; more than one operation on doubles, or calls a procedure, and kept on the
;; procedure for other procedures' entries to call, under a key naming its
;; arity, `$raw<n>` (`raw-keyed-entry`). A caller passes the mask of which of
;; its arguments are raw (its bit i that argument i is held as a q), so the
;; caller needs nothing of the callee at compile time but that it is one of
;; the unit's procedures (`raw-callable-globals`), and reads the key through
;; the callee's global at every call: a callee redefined, or with no entry,
;; fails the call, and the caller's fast form goes on. The keyed entry answers
;; a q, failing where the value it would answer is an exact integer
;; (`R.toQ`).
;;
;; The fast form enters the entry by an attempt beside it, `$proc$h`, which
;; it calls where each argument the entry holds raw is an inexact real
;; (`raw-head`, `raw-attempt`): written in the fast form, the attempt made a
;; small procedure too large for V8 to inline into its callers. A procedure
;; whose entry keeps failing -- whose arguments are exact, say, though its
;; constants are inexact -- costs a throw on each call, so the attempt counts
;; its failures, and where more than one in `raw-failure-rate` fail skips the
;; entry for `raw-failure-skip` calls before trying it again. One that calls
;; a procedure with no entry (`R.rawCalleeMiss`, which throws `R.rawAbsent`)
;; skips it as long at once: the callee will have none on the next call
;; either, and a thousand failures, each building what the call was given,
;; cost `ray`'s callers of procedures with no entry 3% of its time. One that
;; runs out of room skips it for calls in proportion to the room it had
;; (`raw-overflow-skip`), so that a recursion deeper than the stack holds does
;; not try it again at every level.
;;
;; Since nothing in an entry has an effect, and no local it binds is ever
;; assigned, an expression it computes twice in the same scope has the same
;; value: it is computed once (`raw-shared!`), and a `let` that only names
;; another local's value, as a copy of a small procedure names its argument,
;; binds nothing (`raw-bind!`). The procedures `cp0` copies into their
;; callers read the same vector's elements again, and each read is a test of
;; the vector and of its element, which V8 did not merge. Only a value the
;; entry uses twice is bound to a temporary; one used once is written where
;; it is used, so that nothing is held across a call that need not be
;; (`shared-temps`).
;;
;; A closure the tier compiles stays the object its holders have and runs as
;; the compiled procedure (`runCompiled` in src/core/interpreter/values.js),
;; which copies the keyed entry onto it, so that a caller's read through the
;; global finds it.

;; ---------------------------------------------------------------------------
;; What an entry computes
;; ---------------------------------------------------------------------------

;; /**
;;  * The globals naming procedures of the unit that a procedure being
;;  * compiled may call through their entries on raw doubles: those the unit
;;  * defines for good, which the driver sets around each procedure's
;;  * generation (`raw-callee-globals` in driver.scm). None by default.
;;  * @type {parameter}
;;  */
(define raw-callable-globals (make-parameter '()))

;; /**
;;  * The share of its attempts a procedure's entry on raw doubles may fail,
;;  * one in this many, before calls skip it for a while (`raw-failure-skip`).
;;  * A failure is a throw back to the attempt, about 4.4 microseconds in
;;  * compiled code (R217), and a call run again from its start, where an
;;  * entry saves tens or hundreds of nanoseconds a call: one in 256 costs
;;  * about 17 nanoseconds an attempt at most. Counted as a share of the
;;  * attempts, not in all, so that a procedure that fails now and then keeps
;;  * its entry.
;;  * @type {integer}
;;  */
(define raw-failure-rate 256)

;; /**
;;  * The fewest failures that skip an entry, however few the attempts: a
;;  * procedure's first calls with exact values do not decide it alone.
;;  * @type {integer}
;;  */
(define raw-failure-least 16)

;; /**
;;  * How many attempts the failures are counted over (`raw-failure-rate`),
;;  * both counts starting again from none after each so many: what a
;;  * procedure did long ago does not decide whether it is skipped now.
;;  * @type {integer}
;;  */
(define raw-failure-window 65536)

;; /**
;;  * How many calls skip a procedure's entry on raw doubles once too many of
;;  * its attempts have failed; after them it is tried again, its failures
;;  * counted from none. Not for good: a procedure given exact values while a
;;  * program starts and inexact ones after, or by one caller and another,
;;  * gets its entry back. One that always fails spends sixteen failures in
;;  * each million calls or so, which the thousand allowed it at first made 2%
;;  * of `exact-norm`'s time in the `run_codegen.js` group of programs' entries.
;;  * @type {integer}
;;  */
(define raw-failure-skip 1048576)

;; /**
;;  * How many calls of a procedure skip its entry on raw doubles after one
;;  * that ran out of room, for each slot of room that one was given. A
;;  * recursion deeper than the room holds runs out of it on raw doubles, and
;;  * starts again in the procedure's compiled form, whose frames can move to
;;  * the heap; each call it makes there would try the entry again, and run out
;;  * of room again, unless told not to. Each call on raw doubles takes nine
;;  * slots or more, so the attempt made at most a ninth as many calls as the
;;  * room had slots, and skipping four times as many keeps what the attempts
;;  * cost to a thirty-sixth of the calls a deep recursion makes. An attempt
;;  * made with little room left, deep in other procedures' frames, wasted
;;  * little and skips little.
;;  * @type {integer}
;;  */
(define raw-overflow-skip 4)

;; /**
;;  * The arithmetic an entry does on doubles, with its JavaScript operators.
;;  */
(define raw-arithmetic '((+ . "+") (- . "-") (* . "*") (/ . "/")))

;; /**
;;  * The comparisons an entry makes on doubles, with its JavaScript operators.
;;  */
(define raw-comparisons '((< . "<") (> . ">") (<= . "<=") (>= . ">=") (= . "===")))

;; /**
;;  * The functions whose values are always inexact: an operand of one is a
;;  * double, and a procedure calling one works on inexact reals.
;;  */
(define raw-inexact-functions '(sqrt sin cos tan exp atan inexact))

;; /**
;;  * The primitives an entry may apply: those above, on doubles, and the rest
;;  * by their expansions (inline.scm), which only read, compute, compare and
;;  * build. Not `vector-set!` nor anything else that writes, nor anything that
;;  * calls a procedure.
;;  */
(define raw-pure-operators
  '(+ - * / < > <= >= = min max zero? positive? negative? abs
    sqrt sin cos tan exp atan inexact
    vector list cons car cdr vector-ref vector-length
    null? pair? not eq? eqv? char? symbol? string? vector? boolean? procedure?
    number? real? exact? inexact? exact-integer? odd? even?
    quotient remainder modulo floor ceiling truncate round exact
    char->integer string-length string-ref char=? char<? char>? char<=? char>=?))

;; /**
;;  * The primitives among `raw-pure-operators` that make a new object, whose
;;  * calls are never shared (`raw-shared!`).
;;  */
(define raw-builders '(vector list cons))

;; /**
;;  * The primitives among `raw-pure-operators` whose expansions answer a
;;  * JavaScript boolean, which an `if` tests as it is.
;;  */
(define raw-predicates
  '(< > <= >= = zero? positive? negative? null? pair? not eq? eqv? char? symbol? string? vector?
    boolean? procedure? number? real? exact? inexact? exact-integer? odd? even?
    char=? char<? char>? char<=? char>=?))

;; /**
;;  * The global a procedure's calls to itself are made through: the one its
;;  * definition names, or #f.
;;  * @param {list} ir - The lambda IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (procedure-self ir)
  (and (string? (lambda-name ir)) (string->symbol (lambda-name ir))))

;; /**
;;  * Whether a node calls the procedure through its own global, with as many
;;  * arguments as it has parameters.
;;  * @param {list} node - An IR node.
;;  * @param {symbol|boolean} self - The procedure's global, or #f.
;;  * @param {integer} arity - How many parameters it has.
;;  * @returns {boolean}
;;  */
(define (self-call? node self arity)
  (and self
       (eq? (car node) 'call)
       (eq? (car (cadr node)) 'global)
       (eq? (cadr (cadr node)) self)
       (= (length (caddr node)) arity)))

;; /**
;;  * An entry being made: what it is made from, and, as it is written, its
;;  * current block of items, reversed, and how many temporaries it has.
;;  */
(define-record-type raw
  (make-raw form self arity params ret size items temps aliases shared bound)
  raw?
  ;; The fast form's emission.
  (form raw-form)
  ;; The procedure's global, or #f.
  (self raw-self)
  ;; How many parameters it has.
  (arity raw-arity)
  ;; Each parameter with its type, as (name . type).
  (params raw-params set-raw-params!)
  ;; What its calls to itself answer: a type, or `none` while that is not
  ;; yet known (`procedure-types`).
  (ret raw-ret set-raw-ret!)
  ;; The room a call takes, as text.
  (size raw-size set-raw-size!)
  ;; The current block's items, last first.
  (items raw-items set-raw-items!)
  ;; How many temporaries it has named.
  (temps raw-temps set-raw-temps!)
  ;; The locals a `let` binds to another's value, with that value's text, as
  ;; (name . text) (`raw-bind!`). A local's name is the lowering's, unique
  ;; in the procedure, so one list serves every scope.
  (aliases raw-aliases set-raw-aliases!)
  ;; The expressions the current block and those around it have computed,
  ;; with what to write for each again, as (text . text) (`raw-shared!`).
  (shared raw-shared set-raw-shared!)
  ;; The temporaries `raw-shared!` binds: #t, all of them, in a draft; else
  ;; those the draft named more than once (`raw-functions`).
  (bound raw-bound set-raw-bound!))

;; /**
;;  * The unit an entry is made in.
;;  * @param {raw} r - The entry.
;;  * @returns {unit}
;;  */
(define (raw-unit r) (form-unit (raw-form r)))

;; /**
;;  * The primitive a call applies, by its name, where the call is to a global
;;  * the unit guarded, which an entry may apply (`raw-pure-operators`); or #f.
;;  * @param {raw} r - The entry.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (raw-primitive r node)
  (let ((fn (cadr node))
        (u (raw-unit r)))
    (and (not (call-loop node))
         (eq? (car fn) 'global)
         (memq (cadr fn) (unit-guarded u))
         (let ((name (global-written-name (unit-library-globals u) (cadr fn))))
           (and (memq name raw-pure-operators) name)))))

;; /**
;;  * Whether a call is to another procedure of the unit, through its entry on
;;  * raw doubles: a global the driver named (`raw-callable-globals`), not one
;;  * the unit guards as a primitive's.
;;  * @param {raw} r - The entry.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {boolean}
;;  */
(define (raw-cross-call? r node)
  (let ((fn (cadr node)))
    (and (not (call-loop node))
         (eq? (car fn) 'global)
         (memq (cadr fn) (raw-callable-globals))
         (not (memq (cadr fn) (unit-guarded (raw-unit r))))
         #t)))

;; /**
;;  * Whether a node is a constant that is an inexact real.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (inexact-real-constant? node)
  (and (eq? (car node) 'const) (real? (cadr node)) (inexact? (cadr node))))

;; /**
;;  * Whether a node is a constant that is an exact real.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (exact-real-constant? node)
  (and (eq? (car node) 'const) (real? (cadr node)) (exact? (cadr node))))

;; /**
;;  * The type of a constant: a raw double for an inexact real, a JavaScript
;;  * boolean for a boolean, else a Scheme value.
;;  * @param {*} value - The constant.
;;  * @returns {symbol}
;;  */
(define (constant-type value)
  (cond ((and (real? value) (inexact? value)) 'd)
        ((boolean? value) 'b)
        (else 's)))

;; ---------------------------------------------------------------------------
;; Which parameters and locals are doubles
;; ---------------------------------------------------------------------------

;; /**
;;  * What an operation wants of an operand that is a local: `d` if it takes
;;  * it as a double -- an operand of a function whose values are inexact, or
;;  * of arithmetic, a comparison, `min` or `max` beside an operand that is not
;;  * an exact constant -- `s` if it takes it as a Scheme value, or #f if
;;  * either does: a sign's test, `abs`, a builder, arithmetic on a counter.
;;  * @param {symbol|boolean} op - The primitive applied, or #f for a call.
;;  * @param {list} args - The call's operands' IR nodes.
;;  * @param {integer} index - Which of them the local is.
;;  * @returns {symbol|boolean}
;;  */
(define (operand-demand op args index)
  (cond ((not op) #f)
        ((memq op raw-inexact-functions) 'd)
        ((or (assq op raw-arithmetic) (assq op raw-comparisons) (memq op '(min max)))
         (and (any (lambda (arg i) (and (not (= i index)) (not (exact-real-constant? arg))))
                   args (iota (length args)))
              'd))
        ((memq op '(zero? positive? negative? abs vector list cons)) #f)
        (else 's)))

;; /**
;;  * What the uses of a local in a node want of it (`operand-demand`), one
;;  * `d` or `s` for each that wants either.
;;  * @param {raw} r - The entry.
;;  * @param {symbol} name - The local.
;;  * @param {list} node - An IR node.
;;  * @returns {list} Symbols.
;;  */
(define (local-demands r name node)
  (define (named? n) (and (eq? (car n) 'local) (eq? (cadr n) name)))
  (case (car node)
    ((if) (append-map (lambda (n) (local-demands r name n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (local-demands r name n)) (cadr node)))
    ((let) (append (local-demands r name (caddr node)) (local-demands r name (cadddr node))))
    ((call)
     (let* ((args (caddr node))
            (op (raw-primitive r node)))
       (append (if (named? (cadr node)) '(s) '())
               (filter-map (lambda (arg i) (and (named? arg) (operand-demand op args i)))
                           args (iota (length args)))
               (append-map (lambda (n) (local-demands r name n)) args))))
    (else '())))

;; /**
;;  * Whether a parameter or a local bound to a Scheme value is taken for an
;;  * inexact real where it is bound: some use takes it as a double, and none
;;  * as a Scheme value.
;;  * @param {raw} r - The entry.
;;  * @param {symbol} name - The local.
;;  * @param {list} body - Where it is in scope.
;;  * @returns {boolean}
;;  */
(define (wants-double? r name body)
  (let ((demands (local-demands r name body)))
    (and (memq 'd demands) (not (memq 's demands)) #t)))

;; /**
;;  * The type a `let` holds its local as: a Scheme value it binds as a double
;;  * where its uses want one (`wants-double?`), else what its value is.
;;  * @param {raw} r - The entry.
;;  * @param {symbol} name - The local.
;;  * @param {list} body - Its body.
;;  * @param {symbol} type - Its value's type.
;;  * @returns {symbol}
;;  */
(define (local-type r name body type)
  (if (and (eq? type 's) (wants-double? r name body)) 'd type))

;; ---------------------------------------------------------------------------
;; Types
;; ---------------------------------------------------------------------------

;; /**
;;  * The type of an `if`'s value from its arms': raw doubles where both are,
;;  * a q where one is a double and the other a constant that is no number,
;;  * and otherwise a Scheme value; or #f where one arm is a double and the
;;  * other an exact number, which no type holds, as `(if (< n 2.) 1 ...)`
;;  * answering an exact 1. `none`, a call to the procedure itself whose type
;;  * is not yet known, takes the other arm's.
;;  * @param {list} a - One arm's IR node.
;;  * @param {symbol|boolean} ta - Its type.
;;  * @param {list} b - The other's.
;;  * @param {symbol|boolean} tb - Its type.
;;  * @returns {symbol|boolean}
;;  */
(define (arms-type a ta b tb)
  (define (raw? t) (memq t '(d q)))
  (define (other-type t node)
    (cond ((and (eq? (car node) 'const) (number? (cadr node))) #f)
          ((and (eq? (car node) 'const) (not (number? (cadr node)))) 'q)
          (else 's)))
  (cond ((not (and ta tb)) #f)
        ((eq? ta 'none) tb)
        ((eq? tb 'none) ta)
        ((eq? ta tb) ta)
        ((and (raw? ta) (raw? tb)) 'q)
        ((raw? ta) (other-type tb b))
        ((raw? tb) (other-type ta a))
        (else 's)))

;; /**
;;  * The type of a node's value in an entry, or #f if an entry cannot compute
;;  * it.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - Each local in scope with its type, as (name . type).
;;  * @param {list} node - An IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (raw-type r env node)
  (case (car node)
    ((const) (constant-type (cadr node)))
    ((local) (let ((binding (assq (cadr node) env))) (and binding (cdr binding))))
    ((global) (and (not (assq (cadr node) runtime-globals)) 's))
    ((if) (and (raw-type r env (cadr node))
               (arms-type (caddr node) (raw-type r env (caddr node))
                          (cadddr node) (raw-type r env (cadddr node)))))
    ((seq) (and (pair? (cadr node))
                (every (lambda (n) (raw-type r env n)) (cadr node))
                (raw-type r env (last (cadr node)))))
    ((let) (and (not (boxed-local? (raw-form r) (cadr node)))
                (let ((type (raw-type r env (caddr node))))
                  (and type
                       (raw-type r (cons (cons (cadr node) (local-type r (cadr node) (cadddr node) type)) env)
                                 (cadddr node))))))
    ((call) (call-type r env node))
    (else #f)))

;; /**
;;  * The type of a call's value in an entry, or #f.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope, as for `raw-type`.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (call-type r env node)
  (let* ((args (caddr node))
         (types (map (lambda (n) (raw-type r env n)) args)))
    (and (every values types)
         (cond ((self-call? node (raw-self r) (raw-arity r)) (raw-ret r))
               ((raw-primitive r node) => (lambda (op) (primitive-type op args types)))
               ((raw-cross-call? r node) 'q)
               (else #f)))))

;; /**
;;  * How an operand of a primitive is held: `k` for an exact real constant,
;;  * `i` for an inexact one, else its type.
;;  * @param {list} node - The operand's IR node.
;;  * @param {symbol} type - Its type.
;;  * @returns {symbol}
;;  */
(define (operand-class node type)
  (cond ((exact-real-constant? node) 'k)
        ((inexact-real-constant? node) 'i)
        (else type)))

;; /**
;;  * Whether an operand of that class makes its operation's result inexact: a
;;  * raw double, an inexact constant, or a call to the procedure itself whose
;;  * type is not yet known.
;;  * @param {symbol} class - The operand's class (`operand-class`).
;;  * @returns {boolean}
;;  */
(define (inexact-class? class) (and (memq class '(d q i none)) #t))

;; /**
;;  * The type of a primitive's value in an entry, or #f where an entry does
;;  * not compute it: on doubles where an operand makes it inexact, or where
;;  * arithmetic has two Scheme values it may take for inexact reals; by the
;;  * primitive's expansion otherwise, where it has one for these operands.
;;  * @param {symbol} op - The primitive.
;;  * @param {list} args - The operands' IR nodes.
;;  * @param {list} types - Their types.
;;  * @returns {symbol|boolean}
;;  */
(define (primitive-type op args types)
  (let* ((classes (map operand-class args types))
         (n (length args))
         (inexact? (any inexact-class? classes))
         (schemes (count (lambda (c) (memq c '(s b))) classes))
         (expanded (lambda (type) (and (inline-expansion op args) type))))
    (case op
      ((+ - *)
       (cond ((= n 0) #f)
             ((= n 1) (cond (inexact? 'd) ((eq? op '-) (expanded 's)) (else #f)))
             ((or inexact? (>= schemes 2)) 'd)
             ((= n 2) (expanded 's))
             (else (and (inline-expansion op (list (car args) (cadr args))) 's))))
      ((/)
       (cond ((= n 1) (if inexact? 'd (expanded 's)))
             ((any (lambda (arg) (and (exact-real-constant? arg) (zero? (cadr arg)))) (cdr args)) #f)
             ((or inexact? (>= schemes 2)) 'd)
             ((= n 2) (expanded 's))
             (else #f)))
      ((< > <= >= =) (and (= n 2) (if inexact? 'b (expanded 'b))))
      ((min max) (and (= n 2) (if inexact? 'd (expanded 's))))
      ((zero? positive? negative?) (if inexact? 'b (expanded 'b)))
      ((abs) (if inexact? 'd (expanded 's)))
      ((sqrt) (and (= n 1) (not (eq? (car classes) 'k)) 'd))
      ((sin cos tan exp inexact) (and (= n 1) 'd))
      ((atan) (and (memv n '(1 2)) 'd))
      (else (expanded (if (memq op raw-predicates) 'b 's))))))

;; ---------------------------------------------------------------------------
;; Which procedures have an entry
;; ---------------------------------------------------------------------------

;; /**
;;  * Whether a node shows it works on inexact reals: it holds an inexact
;;  * constant, or applies a function whose values are always inexact. A
;;  * procedure that does neither could have inexact values only if its
;;  * arguments were, and its entry would fail on every call where they were
;;  * not: `fib` in benchmarks/r7rs/src, on exact integers, took 1.14 times as
;;  * long built ahead of time with an entry tested on every call.
;;  * @param {raw} r - The entry.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (works-on-inexact? r node)
  (case (car node)
    ((const) (inexact-real-constant? node))
    ((if) (any (lambda (n) (works-on-inexact? r n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any (lambda (n) (works-on-inexact? r n)) (cadr node)))
    ((let) (or (works-on-inexact? r (caddr node)) (works-on-inexact? r (cadddr node))))
    ((call) (or (and (memq (raw-primitive r node) raw-inexact-functions) #t)
                (any (lambda (n) (works-on-inexact? r n)) (caddr node))))
    (else #f)))

;; /**
;;  * How many operations on numbers a node does, and calls to procedures it
;;  * makes: an entry entered from the procedure's head pays for its test,
;;  * the call and the box of its value, which a single operation, done by its
;;  * expansion in the fast form, does not repay.
;;  * @param {raw} r - The entry.
;;  * @param {list} node - An IR node.
;;  * @returns {integer}
;;  */
(define (raw-work r node)
  (case (car node)
    ((if) (+ (raw-work r (cadr node)) (raw-work r (caddr node)) (raw-work r (cadddr node))))
    ((seq) (fold + 0 (map (lambda (n) (raw-work r n)) (cadr node))))
    ((let) (+ (raw-work r (caddr node)) (raw-work r (cadddr node))))
    ((call) (+ (fold + 0 (map (lambda (n) (raw-work r n)) (caddr node)))
               (let ((op (raw-primitive r node)))
                 (cond ((self-call? node (raw-self r) (raw-arity r)) 2)
                       ((raw-cross-call? r node) 2)
                       ((and op (or (assq op raw-arithmetic) (assq op raw-comparisons)
                                    (memq op raw-inexact-functions) (memq op '(min max abs))))
                        1)
                       (else 0)))))
    (else 0)))

;; /**
;;  * Whether a node calls the procedure itself, in tail position or not.
;;  * @param {raw} r - The entry.
;;  * @param {list} node - An IR node.
;;  * @param {boolean} tail? - Whether to find only calls in tail position.
;;  * @returns {boolean}
;;  */
(define (calls-itself? r node tail?)
  (case (car node)
    ((if) (or (and (not tail?) (calls-itself? r (cadr node) #f))
              (calls-itself? r (caddr node) tail?)
              (calls-itself? r (cadddr node) tail?)))
    ((seq) (or (and (not tail?) (any (lambda (n) (calls-itself? r n #f)) (cadr node)))
               (and (pair? (cadr node)) (calls-itself? r (last (cadr node)) tail?))))
    ((let) (or (and (not tail?) (calls-itself? r (caddr node) #f))
               (calls-itself? r (cadddr node) tail?)))
    ((call) (or (self-call? node (raw-self r) (raw-arity r))
                (and (not tail?) (any (lambda (n) (calls-itself? r n #f)) (caddr node)))))
    (else #f)))

;; /**
;;  * The type of each parameter and of the procedure's value in its entry,
;;  * or #f for both where it can have none. A parameter is a double where its
;;  * uses want one (`wants-double?`). Its calls to itself answer what it
;;  * answers, found by computing its body's type from `none` until the type
;;  * stays.
;;  * @param {raw} r - The entry, whose `ret` this sets.
;;  * @param {list} ir - The lambda IR node.
;;  * @returns {values} The parameters with their types, and the type.
;;  */
(define (procedure-types r ir)
  (let* ((body (lambda-body ir))
         (params (map (lambda (p) (cons p (if (wants-double? r p body) 'd 's))) (lambda-params ir))))
    (let loop ((ret 'none) (tries 0))
      (set-raw-ret! r ret)
      (let ((type (raw-type r params body)))
        (cond ((not type) (values #f #f))
              ((eq? type ret) (if (eq? type 'none) (values #f #f) (values params type)))
              ((< tries 4) (loop type (+ tries 1)))
              (else (values #f #f)))))))

;; ---------------------------------------------------------------------------
;; Writing an entry
;; ---------------------------------------------------------------------------

;; /**
;;  * Adds an item to the entry's current block.
;;  * @param {raw} r - The entry.
;;  * @param {string|vector} item - A line, or an indented group.
;;  */
(define (raw-item! r item) (set-raw-items! r (cons item (raw-items r))))

;; /**
;;  * The items a thunk adds, in a block of their own, whose shared
;;  * expressions (`raw-shared!`) are not seen after it.
;;  * @param {raw} r - The entry.
;;  * @param {procedure} thunk - Adds them.
;;  * @returns {list} The items, in order.
;;  */
(define (raw-block r thunk)
  (let ((outer (raw-items r))
        (shared (raw-shared r)))
    (set-raw-items! r '())
    (thunk)
    (let ((items (reverse (raw-items r))))
      (set-raw-items! r outer)
      (set-raw-shared! r shared)
      items)))

;; /**
;;  * A fresh temporary's name.
;;  * @param {raw} r - The entry.
;;  * @returns {string}
;;  */
(define (raw-temp! r)
  (let ((n (raw-temps r)))
    (set-raw-temps! r (+ n 1))
    (string-append "$r" (number->string n))))

;; /**
;;  * Whether an expression is a name or a literal, which may be written twice.
;;  * @param {string} text - The expression.
;;  * @returns {boolean}
;;  */
(define (raw-simple? text)
  (and (> (string-length text) 0)
       (string-every (lambda (c) (or (char-alphabetic? c) (char-numeric? c) (memv c '(#\$ #\_ #\.))))
                     text)))

;; /**
;;  * An expression computed once in its block: itself if it is simple; what
;;  * was written for it before, where this block or one around it computed
;;  * it; else a new temporary bound to it, where the draft of the entry named
;;  * that temporary more than once, or the expression itself, written where it
;;  * is used, where it did not. Nothing an entry computes has an effect, and a
;;  * local it binds is never assigned, so the same text in the same scope is
;;  * the same value. The values `cp0`'s copies of small procedures read again
;;  * -- `ray`'s `(point-x pt)`, read by two copies of `point-x` -- are so
;;  * read once: each read is a test of the vector's shape and of its
;;  * element's, which V8 did not merge, and reading each once ran
;;  * `benchmarks/r7rs/src/ray.scm` 1.44 times as fast. One used once is left
;;  * where it is used: bound before a call, `fibfp`'s `(- n 2.)` held its
;;  * value across the call that computes `(fibfp (- n 1.))`, 1.6% slower.
;;  * @param {raw} r - The entry.
;;  * @param {string} text - The expression.
;;  * @returns {string}
;;  */
(define (raw-shared! r text)
  (cond ((raw-simple? text) text)
        ((assoc text (raw-shared r)) => cdr)
        (else
         (let* ((temp (raw-temp! r))
                (bound (raw-bound r))
                (written (if (or (eq? bound #t) (member temp bound))
                             (begin
                               (raw-item! r (string-append "const " temp " = " text ";"))
                               temp)
                             text)))
           (set-raw-shared! r (cons (cons text written) (raw-shared r)))
           written))))

;; /**
;;  * The temporaries a draft of an entry binds and names more than once.
;;  * @param {list} items - The draft.
;;  * @param {integer} count - How many temporaries it named.
;;  * @returns {list} Their names.
;;  */
(define (shared-temps items count)
  (let ((uses (make-vector count 0)))
    ;; Each `$r` followed by digits in a line, counted by its number. Read a
    ;; character at a time rather than with SRFI 152's `string-contains`:
    ;; the compiler is also a program every Scheme in benchmarks/r7rs runs
    ;; (`sjscompiler`), which takes from Scheme-JS's SRFIs only what is
    ;; portable, and our `string-contains` calls a primitive.
    (define (scan! text)
      (let ((end (string-length text)))
        (define (digits-end i)
          (if (and (< i end) (char-numeric? (string-ref text i))) (digits-end (+ i 1)) i))
        (let loop ((i 0))
          (when (< (+ i 2) end)
            (if (and (char=? (string-ref text i) #\$) (char=? (string-ref text (+ i 1)) #\r))
                (let ((stop (digits-end (+ i 2))))
                  (when (> stop (+ i 2))
                    (let ((n (string->number (substring text (+ i 2) stop))))
                      (when (< n count) (vector-set! uses n (+ 1 (vector-ref uses n))))))
                  (loop (+ i 2)))
                (loop (+ i 1)))))))
    (define (walk items)
      (for-each (lambda (item) (if (vector? item) (walk (vector-ref item 1)) (scan! item))) items))
    (walk items)
    ;; A temporary `raw-shared!` binds is named once where it is declared.
    (filter-map (lambda (n)
                  (let ((temp (string-append "$r" (number->string n))))
                    (and (> (vector-ref uses n) 2) temp)))
                (iota count))))

;; /**
;;  * An expression of one type as another. A Scheme value taken for a double
;;  * is taken for an inexact real (`R.rawDouble`), or, where `contagion?`,
;;  * for any real held as a number (`R.realDouble`).
;;  * @param {string} text - The expression.
;;  * @param {symbol} from - Its type.
;;  * @param {symbol} to - The type wanted.
;;  * @param {boolean} contagion? - Whether a Scheme value may be exact.
;;  * @returns {string}
;;  */
(define (raw-convert text from to contagion?)
  (cond ((eq? from to) text)
        ((eq? to 'd)
         (case from
           ((q) (string-append "R.realDouble(" text ")"))
           (else (string-append (if contagion? "R.realDouble(" "R.rawDouble(") text ")"))))
        ((eq? to 'q) (if (eq? from 's) (string-append "R.toQ(" text ")") text))
        ((eq? to 's)
         (case from
           ((d) (string-append "R.inexactReal(" text ")"))
           ((q) (string-append "R.fromQ(" text ")"))
           (else text)))
        (else (error "raw: no conversion" from to))))

;; /**
;;  * An expression of one type as another (`raw-convert`), computed once in
;;  * its block (`raw-shared!`).
;;  * @param {raw} r - The entry.
;;  * @param {string} text - The expression.
;;  * @param {symbol} from - Its type.
;;  * @param {symbol} to - The type wanted.
;;  * @param {boolean} contagion? - Whether a Scheme value may be exact.
;;  * @returns {string}
;;  */
(define (raw-converted! r text from to contagion?)
  (if (eq? from to)
      text
      (raw-shared! r (raw-convert text from to contagion?))))

;; /**
;;  * A constant as an entry writes it: an inexact real as a raw double, in
;;  * parentheses, so that `-` never meets a negative literal; anything else
;;  * as the fast form writes it (`constant`).
;;  * @param {raw} r - The entry.
;;  * @param {*} value - The constant.
;;  * @returns {string}
;;  */
(define (raw-constant r value)
  (if (and (real? value) (inexact? value))
      (string-append "(" (js-number value) ")")
      (constant (raw-unit r) value)))

;; /**
;;  * Writes a node's value, adding to the current block what computes it.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope, as for `raw-type`.
;;  * @param {list} node - An IR node `raw-type` gives a type.
;;  * @returns {pair} (expression . type).
;;  */
(define (raw-value! r env node)
  (case (car node)
    ((const) (cons (raw-constant r (cadr node)) (constant-type (cadr node))))
    ((local) (cons (cond ((assq (cadr node) (raw-aliases r)) => cdr)
                         (else (js-name (raw-form r) (cadr node))))
                   (cdr (assq (cadr node) env))))
    ((global) (cons (global-read (raw-unit r) (cadr node)) 's))
    ((if)
     (let ((type (raw-type r env node))
           (temp (raw-temp! r)))
       (raw-item! r (string-append "let " temp ";"))
       (raw-if! r env (cadr node)
                (lambda () (raw-item! r (string-append temp " = " (raw-as! r env (caddr node) type) ";")))
                (lambda () (raw-item! r (string-append temp " = " (raw-as! r env (cadddr node) type) ";"))))
       (cons temp type)))
    ((seq) (raw-value! r env (last (cadr node))))
    ((let) (raw-value! r (raw-bind! r env node) (cadddr node)))
    (else (raw-call! r env node))))

;; /**
;;  * Writes a node's value as a given type.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} type - The type wanted.
;;  * @returns {string}
;;  */
(define (raw-as! r env node type)
  (if (and (eq? type 's) (eq? (car node) 'const))
      (constant (raw-unit r) (cadr node))
      (let ((value (raw-value! r env node)))
        (raw-converted! r (car value) (cdr value) type #f))))

;; /**
;;  * Writes a `let`'s binding, its local held as its type (`local-type`): a
;;  * name for a value already held by a name or a literal -- a parameter of
;;  * a copy of a small procedure, given its caller's local -- or a constant
;;  * holding it, which the block's later computations of the same value use
;;  * (`raw-shared!`).
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {list} node - A `let` IR node.
;;  * @returns {list} The locals in scope in its body.
;;  */
(define (raw-bind! r env node)
  (let* ((name (cadr node))
         (value (raw-value! r env (caddr node)))
         (type (local-type r name (cadddr node) (cdr value)))
         (text (raw-converted! r (car value) (cdr value) type #f)))
    (if (raw-simple? text)
        (set-raw-aliases! r (cons (cons name text) (raw-aliases r)))
        (let ((js (js-name (raw-form r) name)))
          (raw-item! r (string-append "const " js " = " text ";"))
          (set-raw-shared! r (cons (cons text js) (raw-shared r)))))
    (cons (cons name type) env)))

;; /**
;;  * Writes a test, as a JavaScript boolean: a raw double is a number, which
;;  * Scheme counts true.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {list} node - The test's IR node.
;;  * @returns {string}
;;  */
(define (raw-test! r env node)
  (let ((value (raw-value! r env node)))
    (case (cdr value)
      ((b) (car value))
      ((d) "true")
      (else (string-append "(" (car value) ") !== false")))))

;; /**
;;  * Writes an `if` as a statement, each arm a block.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {list} test - The test's IR node.
;;  * @param {procedure} then - Writes the first arm.
;;  * @param {procedure} otherwise - Writes the second.
;;  */
(define (raw-if! r env test then otherwise)
  (let* ((test (raw-test! r env test))
         (first (raw-block r then))
         (second (raw-block r otherwise)))
    (for-each (lambda (n) (raw-item! r n))
              (list (string-append "if (" test ") {") (vector "  " first) "} else {" (vector "  " second) "}"))))

;; /**
;;  * Writes a call's value.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {pair} (expression . type).
;;  */
(define (raw-call! r env node)
  (let ((args (caddr node)))
    (cond ((self-call? node (raw-self r) (raw-arity r))
           (cons (string-append "$proc$d(" (string-join (raw-arguments! r env args) ", ")
                                ", $room - " (raw-size r) ")")
                 (raw-ret r)))
          ((raw-primitive r node)
           => (lambda (op)
                (let ((value (raw-primitive! r env op args)))
                  ;; What a builder makes is a new object each time.
                  (if (memq op raw-builders)
                      value
                      (cons (raw-shared! r (car value)) (cdr value))))))
          (else
           (let* ((written (map (lambda (n) (raw-value! r env n)) args))
                  (mask (fold (lambda (value i sum) (if (memq (cdr value) '(d q)) (+ sum (expt 2 i)) sum))
                              0 written (iota (length written)))))
             (cons (string-append "(" (global-read (raw-unit r) (cadr (cadr node)))
                                  "?.$raw" (number->string (length args)) " ?? R.rawCalleeMiss)("
                                  (string-join (cons (number->string mask) (map car written)) ", ")
                                  ", $room - " (raw-size r) ")")
                   'q))))))

;; /**
;;  * Writes the arguments of a call to the procedure itself, each as its
;;  * parameter's type.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {list} args - The arguments' IR nodes.
;;  * @returns {list} The expressions.
;;  */
(define (raw-arguments! r env args)
  (map (lambda (arg param) (raw-as! r env arg (cdr param))) args (raw-params r)))

;; /**
;;  * Writes a primitive's value (`primitive-type`).
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {symbol} op - The primitive.
;;  * @param {list} args - The operands' IR nodes.
;;  * @returns {pair} (expression . type).
;;  */
(define (raw-primitive! r env op args)
  (let* ((written (map (lambda (n) (raw-value! r env n)) args))
         (classes (map (lambda (arg value) (operand-class arg (cdr value))) args written))
         (type (primitive-type op args (map cdr written)))
         (n (length args))
         (inexact? (any inexact-class? classes)))
    ;; The operand at an index as a double: a constant written as one, a
    ;; Scheme value taken for a real where an operand before it, or beside it
    ;; in the first step, makes the result inexact, and else for an inexact
    ;; real -- so that two exact operands are never added as doubles before an
    ;; inexact one makes the result inexact, which could round where exact
    ;; arithmetic would not.
    (define (double i)
      (let ((arg (list-ref args i))
            (value (list-ref written i)))
        (if (exact-real-constant? arg)
            (string-append "(" (js-number (inexact (cadr arg))) ")")
            (raw-converted! r (car value) (cdr value) 'd
                            (and (not (and (eq? op '/) (> i 0)))
                                 (any inexact-class? (take classes (min n (max 2 (+ i 1))))))))))
    (define (doubles) (map double (iota n)))
    (define (fold-operator text)
      (let ((ds (doubles)))
        (fold (lambda (d acc) (string-append "(" acc " " text " " d ")")) (car ds) (cdr ds))))
    (cons
      (case type
        ((d b)
         (cond ((and (memq op '(+ - * /)) (eq? type 'd))
                (cond ((and (eq? op '-) (= n 1)) (string-append "(-" (double 0) ")"))
                      ((and (eq? op '/) (= n 1)) (string-append "(1 / " (double 0) ")"))
                      ((= n 1) (double 0))
                      (else (fold-operator (cdr (assq op raw-arithmetic))))))
               ((and (assq op raw-comparisons) inexact?)
                (string-append "(" (double 0) " " (cdr (assq op raw-comparisons)) " " (double 1) ")"))
               ((and (memq op '(min max)) (eq? type 'd))
                (string-append "Math." (symbol->string op) "(" (double 0) ", " (double 1) ")"))
               ((and (memq op '(zero? positive? negative?)) inexact?)
                (string-append "(" (double 0) (case op ((zero?) " === 0") ((positive?) " > 0") (else " < 0")) ")"))
               ((and (eq? op 'abs) (eq? type 'd)) (string-append "Math.abs(" (double 0) ")"))
               ((eq? op 'sqrt) (string-append "R.rawSqrt(" (double 0) ")"))
               ((memq op '(sin cos tan exp))
                (string-append "Math." (symbol->string op) "(" (raw-real r 0 args written) ")"))
               ((eq? op 'atan)
                (if (= n 1)
                    (string-append "Math.atan(" (raw-real r 0 args written) ")")
                    (string-append "Math.atan2(" (raw-real r 0 args written) ", " (raw-real r 1 args written) ")")))
               ((eq? op 'inexact) (raw-real r 0 args written))
               (else (raw-expansion! r op args written))))
        (else (raw-expansion! r op args written)))
      type)))

;; /**
;;  * An operand of a function whose value is inexact for any real, as a
;;  * double: an exact one is taken for the real it is, as the function's
;;  * expansion takes it.
;;  * @param {raw} r - The entry.
;;  * @param {integer} i - Which operand.
;;  * @param {list} args - The operands' IR nodes.
;;  * @param {list} written - What `raw-value!` wrote of each.
;;  * @returns {string}
;;  */
(define (raw-real r i args written)
  (let ((arg (list-ref args i))
        (value (list-ref written i)))
    (if (exact-real-constant? arg)
        (string-append "(" (js-number (inexact (cadr arg))) ")")
        (raw-converted! r (car value) (cdr value) 'd #t))))

;; /**
;;  * A primitive's value by its expansion (inline.scm), its operands Scheme
;;  * values: the expansion where its test of them holds, the entry failing
;;  * where it does not. `+`, `-` and `*` of more than two operands are their
;;  * two-operand expansions folded from the left, as the primitive folds.
;;  * @param {raw} r - The entry.
;;  * @param {symbol} op - The primitive.
;;  * @param {list} args - The operands' IR nodes.
;;  * @param {list} written - What `raw-value!` wrote of each.
;;  * @returns {string}
;;  */
(define (raw-expansion! r op args written)
  (define (operand arg value)
    (if (eq? (car arg) 'const)
        (raw-shared! r (constant (raw-unit r) (cadr arg)))
        (raw-shared! r (raw-converted! r (car value) (cdr value) 's #f))))
  (define (expand ops nodes)
    (let* ((entry (inline-expansion op nodes))
           (shape ((caddr entry) ops))
           (value (cadddr entry))
           (form (raw-form r))
           (fast (cond ((symbol? value) (js (runtime form value) "(" (join-exprs ops ", ") ")"))
                       ((pair? value) ((cdr value) ops (and (car value) (runtime form (car value))) nodes))
                       (else (value ops)))))
      (expr->string (if shape (js "(" shape " ? (" fast ") : R.rawMiss())") (js "(" fast ")")))))
  (let ((ops (map (lambda (arg value) (js (operand arg value))) args written)))
    (if (and (memq op '(+ - *)) (> (length args) 2))
        (let loop ((acc (car ops)) (acc-node (car args)) (ops (cdr ops)) (nodes (cdr args)))
          (let ((step (expand (list acc (car ops)) (list acc-node (car nodes)))))
            (if (null? (cdr ops))
                step
                (loop (js (raw-shared! r step)) '(partial) (cdr ops) (cdr nodes)))))
        (expand ops args))))

;; /**
;;  * Writes a body in tail position: an `if` its arms, a `let` its binding
;;  * and its body, a call to the procedure itself a jump to the head of
;;  * `$raw` with the parameters given their new values, and any other value
;;  * returned as the procedure's type.
;;  * @param {raw} r - The entry.
;;  * @param {list} env - The locals in scope.
;;  * @param {list} node - An IR node.
;;  */
(define (raw-tail! r env node)
  (case (car node)
    ((if) (raw-if! r env (cadr node)
                   (lambda () (raw-tail! r env (caddr node)))
                   (lambda () (raw-tail! r env (cadddr node)))))
    ((let) (raw-tail! r (raw-bind! r env node) (cadddr node)))
    ((seq) (raw-tail! r env (last (cadr node))))
    (else
     (if (self-call? node (raw-self r) (raw-arity r))
         ;; Every argument is computed before any parameter is assigned.
         (let* ((args (raw-arguments! r env (caddr node)))
                (temps (map (lambda (i) (string-append "$a" (number->string i))) (iota (length args)))))
           (for-each (lambda (temp arg) (raw-item! r (string-append "const " temp " = " arg ";"))) temps args)
           (for-each (lambda (param temp)
                       (raw-item! r (string-append (js-name (raw-form r) (car param)) " = " temp ";")))
                     (raw-params r) temps)
           (raw-item! r "continue $raw;"))
         (raw-item! r (string-append "return " (raw-as! r env node (raw-ret r)) ";"))))))

;; /**
;;  * The room a call on raw doubles takes, in the slots `frame-size` in
;;  * src/compiler/emit.scm counts: its parameters and `$room`, each local it
;;  * declares, as many as its widest call passes, and the fixed part of a
;;  * frame. Counted from what it declares, since the engine holds what it
;;  * computes in registers, which take the stack as locals do: counting only
;;  * its `let`s, a recursion on raw doubles ran out of the stack before it ran
;;  * out of room.
;;  * @param {raw} r - The entry.
;;  * @param {list} items - Its body, written.
;;  * @param {list} body - Its body's IR node.
;;  * @returns {integer} Slots.
;;  */
(define (frame-slots r items body)
  ;; Whether a line declares a local. SRFI 152's `string-prefix?` written
  ;; out: the compiler is also a program every Scheme in benchmarks/r7rs runs
  ;; (`sjscompiler`), which takes from Scheme-JS's SRFIs only what is
  ;; portable, and our `string-prefix?` calls a primitive.
  (define (declares? line)
    (any (lambda (word)
           (let ((n (string-length word)))
             (and (>= (string-length line) n) (string=? word (substring line 0 n)))))
         '("const " "let ")))
  (define (declarations items)
    (fold (lambda (item sum)
            (cond ((vector? item) (+ sum (declarations (vector-ref item 1))))
                  ((declares? item) (+ sum 1))
                  (else sum)))
          0 items))
  (define (widest node)
    (case (car node)
      ((if) (max (widest (cadr node)) (widest (caddr node)) (widest (cadddr node))))
      ((seq) (fold max 0 (map widest (cadr node))))
      ((let) (max (widest (caddr node)) (widest (cadddr node))))
      ;; A call of another entry passes a mask and the room as well.
      ((call) (fold max (+ (length (caddr node)) 2) (map widest (caddr node))))
      (else 0)))
  (+ (raw-arity r) 1 (declarations items) (widest body) 8))

;; /**
;;  * The indices of the guarded globals an entry applies as primitives,
;;  * whose cells it tests are intact before it runs: all but those nothing
;;  * can change (`unit-fixed`), which have no cell to test.
;;  * @param {raw} r - The entry.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The indices, perhaps repeated.
;;  */
(define (raw-operator-indices r node)
  (case (car node)
    ((if) (append-map (lambda (n) (raw-operator-indices r n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (raw-operator-indices r n)) (cadr node)))
    ((let) (append (raw-operator-indices r (caddr node)) (raw-operator-indices r (cadddr node))))
    ((call)
     (append (append-map (lambda (n) (raw-operator-indices r n)) (caddr node))
             (if (and (raw-primitive r node) (not (memq (cadr (cadr node)) (unit-fixed (raw-unit r)))))
                 (list (global-index (raw-unit r) (cadr (cadr node))))
                 '())))
    (else '())))

;; ---------------------------------------------------------------------------
;; The entry, its key and its head
;; ---------------------------------------------------------------------------

;; /**
;;  * A procedure's entry on raw doubles, as `fast-form` and `generate-unit`
;;  * place it.
;;  */
(define-record-type <raw-entry>
  (make-raw-entry functions head arity)
  raw-entry?
  ;; The declarations of `$proc$d`, `$proc$x` and, for an entry the fast
  ;; form enters, the attempt `$proc$h` and the counts it keeps.
  (functions raw-entry-functions)
  ;; The lines at the head of the fast form that enter it, or '().
  (head raw-entry-head)
  ;; How many parameters it has, which names its key.
  (arity raw-entry-arity))

;; /**
;;  * Each unit's own procedure's entry on raw doubles, by its lambda IR node,
;;  * for `generate-unit` to place beside the fast form that found it has one.
;;  */
(define raw-entries (make-weak-table))

;; /**
;;  * A procedure's entry on raw doubles, or #f where it has none: the unit's
;;  * own procedure, with parameters, none of them boxed, and no rest
;;  * parameter, which works on inexact reals (`works-on-inexact?`) and whose
;;  * body an entry can compute (`procedure-types`). Not in a unit with source
;;  * scopes, which DevTools steps, and which has no map of the entry. In a
;;  * unit with ways back to the closures -- the tier's -- the head follows the
;;  * way back, and a closure run interpreted again fails the test that the
;;  * global holds the procedure.
;;  * @param {form} form - The fast form's emission, after its body.
;;  * @returns {raw-entry|boolean}
;;  */
(define (raw-entry form)
  (let* ((ir (form-ir form))
         (u (form-unit form))
         (params (lambda-params ir))
         (body (lambda-body ir))
         (r (make-raw form (procedure-self ir) (length params) '() 'none "0" '() 0 '() '() #t)))
    (and (not (twin? form))
         (string=? (form-path form) "")
         (not (lambda-rest ir))
         (pair? params)
         (not (unit-source-scopes u))
         (not (any (lambda (n) (boxed-local? form n)) params))
         (works-on-inexact? r body)
         (let-values (((typed ret) (procedure-types r ir)))
           (and typed
                (begin
                  (set-raw-params! r typed)
                  (set-raw-ret! r ret)
                  (let ((entered? (or (calls-itself? r body #f) (>= (raw-work r body) 2))))
                    (make-raw-entry (append (raw-functions r body)
                                            (if entered? (raw-attempt r body) '()))
                                    (if entered? (raw-head r) '())
                                    (length params)))))))))

;; /**
;;  * The tests that the entry computes what the procedure would: the
;;  * primitives it applies are intact, and, where it calls itself, the global
;;  * it calls itself through still holds it.
;;  * @param {raw} r - The entry.
;;  * @param {list} body - The procedure's body.
;;  * @returns {list} Expressions.
;;  */
(define (raw-conditions r body)
  (let ((form (raw-form r))
        (intact (map (lambda (i) (string-append "W" i ".intact"))
                     (delete-duplicates (raw-operator-indices r body)))))
    (if (calls-itself? r body #f)
        (let ((callee (global-read (raw-unit r) (raw-self r))))
          (append intact
                  (list (string-append "(" callee " === " (procedure-value-name form) " || "
                                       callee "?.[" (runtime form '$RAW) "] === " (procedure-name form) ")"))))
        intact)))

;; /**
;;  * The declarations of an entry: `$proc$d`, its parameters typed and the
;;  * room left on the stack after them, which each call takes its frame from;
;;  * and `$proc$x`, the entry other entries call (`raw-keyed-entry`).
;;  * @param {raw} r - The entry.
;;  * @param {list} body - The procedure's body.
;;  * @returns {list} Items.
;;  */
(define (raw-functions r body)
  (define (write-body bound)
    (set-raw-temps! r 0)
    (set-raw-aliases! r '())
    (set-raw-shared! r '())
    (set-raw-bound! r bound)
    (raw-block r (lambda () (raw-tail! r (raw-params r) body))))
  ;; Written once as a draft, every expression it computes bound, to count
  ;; what it declares, for the room each call takes, and which of them it
  ;; uses more than once; and again with that room, binding only those.
  (let* ((draft (write-body #t))
         (count (raw-temps r)))
    (set-raw-size! r (number->string (frame-slots r draft body)))
    (write-body (shared-temps draft count))
    (unless (= (raw-temps r) count)
      (error "raw: the draft and the entry named different temporaries" (raw-temps r) count)))
  (let* ((form (raw-form r))
         (env (raw-params r))
         (items (write-body (raw-bound r))))
    (append
      (list (string-append "const $proc$d = function ("
                           (string-join (map (lambda (p) (js-name form (car p))) env) ", ")
                           ", $room) {")
            (vector "  " (cons (string-append "if ($room < " (raw-size r) ") throw R.rawRoom;")
                               (if (calls-itself? r body #t)
                                   (list "$raw: for (;;) {" (vector "  " items) "}")
                                   items)))
            "};")
      (raw-keyed-entry r body))))

;; /**
;;  * `$proc$x`, the entry another procedure's entry calls, with the mask of
;;  * which of its arguments are raw (a q each), the arguments and the room
;;  * left: it takes each as its parameter's type, and answers a q.
;;  * @param {raw} r - The entry.
;;  * @param {list} body - The procedure's body.
;;  * @returns {list} Items.
;;  */
(define (raw-keyed-entry r body)
  (let* ((form (raw-form r))
         (conditions (raw-conditions r body))
         (args (map (lambda (param i)
                      (let ((name (js-name form (car param)))
                            (bit (number->string (expt 2 i))))
                        (if (eq? (cdr param) 'd)
                            (string-append "($m & " bit " ? R.realDouble(" name ") : R.rawDouble(" name "))")
                            (string-append "($m & " bit " ? R.fromQ(" name ") : " name ")"))))
                    (raw-params r) (iota (raw-arity r))))
         (call (string-append "$proc$d(" (string-join args ", ") ", $room)")))
    (list (string-append "const $proc$x = function ($m, "
                         (string-join (map (lambda (p) (js-name form (car p))) (raw-params r)) ", ")
                         ", $room) {")
          (vector "  " (append (if (null? conditions)
                                   '()
                                   (list (string-append "if (!(" (string-join conditions " && ")
                                                        ")) R.rawMiss();")))
                               (list (string-append "return "
                                                    (if (memq (raw-ret r) '(d q)) call (string-append "R.toQ(" call ")"))
                                                    ";"))))
          "};")))

;; /**
;;  * The lines at the head of the fast form that enter the entry: where each
;;  * argument it holds raw is an inexact real, and unless calls are skipping
;;  * the entry, a call of the attempt (`raw-attempt`), whose value, unless
;;  * the attempt was not made or did not succeed, is the procedure's. A
;;  * number is tested for an integer, and only another value for a box. The
;;  * skip is counted here, not in the attempt: where V8 inlines a procedure
;;  * into its caller but not the attempt into it, a skipped entry costs a
;;  * decrement rather than a call (`dot2`, given exact elements, 9% slower
;;  * with the count in the attempt).
;;  * @param {raw} r - The entry.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (raw-head r)
  (let* ((form (raw-form r))
         (names (map (lambda (p) (js-name form (car p))) (raw-params r)))
         (inexact (filter-map (lambda (p name)
                                (and (eq? (cdr p) 'd)
                                     (string-append "(typeof " name " === 'number' ? !Number.isInteger(" name ") : "
                                                    name " instanceof R.Flonum)")))
                              (raw-params r) names))
         (attempt (list "if ($proc$s > 0) {"
                        (vector "  " (list "$proc$s--;"))
                        "} else {"
                        (vector "  " (list (string-append "const $v = $proc$h(" (string-join names ", ") ");")
                                           "if ($v !== R.rawNo) return $v;"))
                        "}")))
    (list (if (null? inexact)
              "{"
              (string-append "if (" (string-join inexact " && ") ") {"))
          (vector "  " attempt)
          "}")))

;; /**
;;  * The attempt, `$proc$h`, and the counts it keeps: where the entry's
;;  * conditions hold (`raw-conditions`), the entry called, and its value
;;  * made a Scheme value; else `R.rawNo`. The
;;  * arguments it holds raw are unboxed under a unary `+`, as the copy of a
;;  * loop's values are (`emit-loop-copy!`), so the entry's parameters are
;;  * numbers to the engine. Where the entry fails, the failure is counted
;;  * among the attempts, and where more than one in `raw-failure-rate` of
;;  * them have failed, and `raw-failure-least` at least, calls skip it for
;;  * a while (`raw-failure-skip`); at once, where it called a procedure with
;;  * no entry. Where it has no room, calls skip it for a while too
;;  * (`raw-overflow-skip`). Any other exception is the fast form's. Its
;;  * counts: the attempts in the current window, `$proc$a`; the failures
;;  * among them, `$proc$n`; and how many calls are to skip the entry,
;;  * `$proc$s`.
;;  * @param {raw} r - The entry.
;;  * @param {list} body - The procedure's body.
;;  * @returns {list} Items.
;;  */
(define (raw-attempt r body)
  (let* ((form (raw-form r))
         (params (raw-params r))
         (names (map (lambda (p) (js-name form (car p))) params))
         (args (map (lambda (p v)
                      (if (eq? (cdr p) 'd)
                          (string-append "+(typeof " v " === 'number' ? " v " : " v ".value)")
                          v))
                    params names))
         (stack (runtime form '$stack))
         (call (string-append "$proc$d(" (string-join args ", ") ", " stack ".room)"))
         (value (case (raw-ret r)
                  ((d) (string-append "R.inexactReal(" call ")"))
                  ((q) (string-append "R.fromQ(" call ")"))
                  (else call)))
         (skip (number->string raw-failure-skip)))
    (define (block . items) (vector "  " items))
    (let ((attempt
           (list (string-append "if (++$proc$a === " (number->string raw-failure-window)
                                ") { $proc$a = 0; $proc$n = 0; }")
                 (string-append "try { return " value "; }")
                 "catch ($e) {"
                 (block "if ($e === R.rawFail || $e instanceof R.SchemeError) {"
                        (block (string-append "if (++$proc$n >= " (number->string raw-failure-least)
                                              " && $proc$n * " (number->string raw-failure-rate)
                                              " > $proc$a) { $proc$n = 0; $proc$a = 0; $proc$s = "
                                              skip "; }"))
                        "} else if ($e === R.rawAbsent) {"
                        (block (string-append "$proc$n = 0; $proc$a = 0; $proc$s = " skip ";"))
                        "} else if ($e === R.rawRoom) {"
                        (block (string-append "$proc$s = " (number->string raw-overflow-skip) " * "
                                              stack ".room;"))
                        "} else {"
                        (block "throw $e;")
                        "}")
                 "}"))
          (conditions (raw-conditions r body)))
      (list "let $proc$n = 0, $proc$a = 0, $proc$s = 0;"
            (string-append "const $proc$h = function (" (string-join names ", ") ") {")
            (apply block
                   (append (if (null? conditions)
                               attempt
                               (list (string-append "if (" (string-join conditions " && ") ") {")
                                     (apply block attempt)
                                     "}"))
                           (list "return R.rawNo;")))
            "};"))))
