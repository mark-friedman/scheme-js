;;; sjscompiler.scm -- the Scheme-JS compiler, as a program of the canonical suite.
;;;
;;; Made by benchmarks/r7rs/sjscompiler/make.scm, which says what it is and why:
;;; the compiler's passes from src/compiler/, as they are but for their record
;;; types, gathered first, between host.scm and driver.scm beside make.scm.
;;; Change those, and run `npm run build:sjscompiler`, rather than this file.
;;;
;;; It compiles to JavaScript the lambdas of inputs/sjscompiler.data, the
;;; procedures of the compiler's lowering pass, and checks what it generated. What
;;; it calls of SRFI 1, 151 and 152 each Scheme gives in glue, which the harness
;;; inserts after the import declaration (benchmarks/r7rs/glue/sjscompiler/).

(import (scheme base) (scheme char) (scheme cxr) (scheme file) (scheme read) (scheme write)
        (scheme time))

;;; ==========================================================================
;;; What the compiler takes from its host (benchmarks/r7rs/sjscompiler/host.scm)
;;; ==========================================================================

;; /**
;;  * A new, empty table.
;;  * @returns {pair}
;;  */
(define (make-weak-table) (list 'weak-table))

;; /**
;;  * What a table holds for a key, or #f, as `weak-table-ref` answers in
;;  * src/compiler/host.js.
;;  * @param {pair} table - The table.
;;  * @param {*} key - The key, compared with `eq?`.
;;  * @returns {*}
;;  */
(define (weak-table-ref table key)
  (let ((entry (assq key (cdr table))))
    (if entry (cdr entry) #f)))

;; /**
;;  * Makes a table hold a value for a key.
;;  * @param {pair} table - The table.
;;  * @param {*} key - The key, compared with `eq?`.
;;  * @param {*} value - The value.
;;  */
(define (weak-table-set! table key value)
  (let ((entry (assq key (cdr table))))
    (if entry
        (set-cdr! entry value)
        (set-cdr! table (cons (cons key value) (cdr table))))))

;; The value a property read gives here: one no other value is `eq?` to.
(define undefined-property (list 'undefined))

;; /**
;;  * A JavaScript object's property: undefined, since there are none.
;;  * @param {*} object - The object.
;;  * @param {string} key - The property.
;;  * @returns {*}
;;  */
(define (js-ref object key) undefined-property)

;; /**
;;  * Whether a value is JavaScript's `undefined`.
;;  * @param {*} x - The value.
;;  * @returns {boolean}
;;  */
(define (js-undefined? x) (eq? x undefined-property))

;; /**
;;  * Whether a value is JavaScript's `null`, which nothing here is.
;;  * @param {*} x - The value.
;;  * @returns {boolean}
;;  */
(define (js-null? x) #f)

;; /**
;;  * Sets a JavaScript object's property. Never called here: the compiler sets
;;  * only a span it has read, and every property read here is undefined.
;;  * @param {*} object - The object.
;;  * @param {string} key - The property.
;;  * @param {*} value - The value.
;;  */
(define (js-set! object key value) #f)
;;; ==========================================================================
;;; The compiler's record types, from the files below. They come first, since Guile's
;;; SRFI 9 makes a record's procedures macros, which code above their definition
;;; takes for variables
;;; ==========================================================================

;; /**
;;  * A lambda lowered: its IR, and what it references.
;;  * @property {list} ir - The IR.
;;  * @property {list} globals - The globals it names, as symbols, in the order
;;  *   first named.
;;  * @property {list} library-globals - Those that are a library's own
;;  *   bindings, as (key name . env) (`library-global-key`).
;;  * @property {boolean} calls-unknown? - Whether it calls a callee the lowering
;;  *   cannot name.
;;  * @property {boolean} captures? - Whether it captures a continuation.
;;  */
(define-record-type lowered-lambda
  (make-lowered-lambda ir globals library-globals calls-unknown? captures?)
  lowered-lambda?
  (ir lowered-ir)
  (globals lowered-globals)
  (library-globals lowered-library-globals)
  (calls-unknown? lowered-calls-unknown?)
  (captures? lowered-captures?))

;; /**
;;  * A lambda the lowering cannot express.
;;  * @property {string} reason - Why.
;;  */
(define-record-type lowering-failure
  (make-lowering-failure reason)
  lowering-failure?
  (reason lowering-failure-reason))

;; /**
;;  * What lifting decided about one unit.
;;  *
;;  * `free` maps each nested lambda node to its free variables, in the order
;;  * first seen -- its factory's parameter list, which both forms of its parent
;;  * must pass in the same order. `boxed` is every local held in a box. `self`
;;  * maps a `letrec` initializer to the name it binds inside its own factory.
;;  * Lambda nodes are keys by identity, in association lists: a unit has few.
;;  */
(define-record-type lift-plan
  (make-lift-plan free boxed self)
  lift-plan?
  (free plan-free)
  (boxed plan-boxed)
  (self plan-self))

;; /**
;;  * The bit each local of one analysis has, numbered as they are met.
;;  * @property {weak-table} bits - Each local's bit.
;;  * @property {integer} count - How many locals are numbered.
;;  * @property {list} locals - The locals, the last numbered first.
;;  */
(define-record-type numbering
  (make-numbering bits count locals)
  numbering?
  (bits numbering-bits)
  (count numbering-count set-numbering-count!)
  (locals numbering-locals set-numbering-locals!))

;; /**
;;  * What a statement does to the set of live locals, going backwards -- its
;;  * transfer function: the
;;  * locals still live above it are those live below it that it does not
;;  * write, with those it reads, and with those live where it spills a frame.
;;  * A guarded statement's are those live below it, those its test reads, and
;;  * those live above its own statements, which go on to the block they jump
;;  * to, or past it if they do not jump.
;;  * @property {integer} keeps - Every local but the one it writes.
;;  * @property {integer} reads - The locals it reads.
;;  * @property {integer|boolean} spill - The block it spills a frame for, or #f.
;;  * @property {list|boolean} inner - A guarded statement's statements'
;;  *   transfers, the last first; #f for any other statement.
;;  * @property {integer|symbol|boolean} jump - Where a guarded statement's
;;  *   statements go: the block they jump to, `ends` if they return, or #f
;;  *   if they go on past it.
;;  */
(define-record-type transfer
  (make-transfer keeps reads spill inner jump)
  transfer?
  (keeps transfer-keeps)
  (reads transfer-reads)
  (spill transfer-spill)
  (inner transfer-inner)
  (jump transfer-jump))

;; /**
;;  * What the analysis found: the locals live on entry to each block.
;;  * @property {numbering} numbering - Each local's bit.
;;  * @property {vector} live - For each block, the set live on entry.
;;  */
(define-record-type liveness
  (make-liveness numbering live)
  liveness?
  (numbering liveness-numbering)
  (live liveness-live))

;; /**
;;  * A scope of the Scheme source.
;;  * @property {string} kind - "function", "block" or "global", as a
;;  *   debugger titles it.
;;  * @property {string|boolean} name - A procedure's name, or #f.
;;  * @property {pair} start - Where it begins, (line . column) from zero.
;;  * @property {pair} end - Where it ends.
;;  * @property {original-scope|boolean} parent - The scope it is in, or #f.
;;  * @property {list} locals - What it binds, as the code knows them: renamed
;;  *   locals, or, the file's, globals.
;;  * @property {list} variables - Their names, as the source writes them.
;;  * @property {list} children - The scopes in it, in order.
;;  */
(define-record-type original-scope
  (%make-original-scope kind name start end parent locals variables children)
  original-scope?
  (kind original-scope-kind)
  (name original-scope-name)
  (start original-scope-start)
  (end original-scope-end)
  (parent original-scope-parent)
  (locals original-scope-locals set-original-scope-locals!)
  (variables original-scope-variables set-original-scope-variables!)
  (children original-scope-children set-original-scope-children!))

;; /**
;;  * The scopes of the Scheme a unit is compiled from. The type is named
;;  * apart from `original-scopes`, the procedure that makes them, since R7RS
;;  * binds a record type's name and a body may define a name only once.
;;  * @property {string|boolean} file - The file they are of, or #f.
;;  * @property {original-scope} root - The file's scope.
;;  * @property {weak-table} table - Each IR node that makes a scope, by node.
;;  */
(define-record-type <original-scopes>
  (make-original-scopes file root table)
  original-scopes?
  (file original-scopes-file)
  (root original-scopes-root)
  (table original-scopes-table))

;; /**
;;  * A range of the generated code.
;;  * @property {pair} start - Where it begins, (line . column) from zero.
;;  * @property {pair} end - The line after its last, as (line . 0).
;;  * @property {original-scope} scope - The scope it is.
;;  * @property {list} bindings - For each of the scope's variables, the
;;  *   JavaScript that reads it here, or #f.
;;  * @property {boolean} stack-frame? - Whether it is a function's, which an
;;  *   engine makes a frame of.
;;  * @property {list} children - The ranges in it, in order.
;;  */
(define-record-type generated-range
  (make-generated-range start end scope bindings stack-frame? children)
  generated-range?
  (start generated-range-start)
  (end generated-range-end)
  (scope generated-range-scope)
  (bindings generated-range-bindings)
  (stack-frame? generated-range-stack-frame?)
  (children generated-range-children))

;; /**
;;  * The scopes a unit's source map gives (`source-map` in sourcemap.scm).
;;  * @property {string|boolean} file - The file of the source's scopes, or #f.
;;  * @property {original-scope} root - The file's scope.
;;  * @property {list} ranges - The unit's outermost ranges.
;;  */
(define-record-type unit-scopes
  (make-unit-scopes file root ranges)
  unit-scopes?
  (file unit-scopes-file)
  (root unit-scopes-root)
  (ranges unit-scopes-ranges))

;; /**
;;  * Items the emitter renders whose lines are in a block of the function
;;  * they are in (`render-items` in emit.scm).
;;  * @property {original-scope} scope - The innermost scope they are in.
;;  * @property {list} items - The items.
;;  */
(define-record-type scoped-items
  (make-scoped-items scope items)
  scoped-items?
  (scope scoped-items-scope)
  (items scoped-items-items))

;; /**
;;  * Items the emitter renders that are a function, a factory or a unit: a
;;  * range for each of some scopes, the last a frame if the items are a
;;  * function's.
;;  * @property {list} scopes - The scopes, outermost first.
;;  * @property {boolean} frame? - Whether the last is a frame.
;;  * @property {procedure} binder - The JavaScript that reads a local there,
;;  *   or #f; a block inside takes it too.
;;  * @property {integer} column - Where in their first line's text the
;;  *   ranges begin.
;;  * @property {list} items - The items.
;;  */
(define-record-type ranged-items
  (make-ranged-items scopes frame? binder column items)
  ranged-items?
  (scopes ranged-items-scopes)
  (frame? ranged-items-frame?)
  (binder ranged-items-binder)
  (column ranged-items-column)
  (items ranged-items-items))

;; /**
;;  * A range still being rendered.
;;  * @property {original-scope} scope - The scope it is.
;;  * @property {procedure} binder - As for `ranged-items`.
;;  * @property {boolean} frame? - Whether it is a frame.
;;  * @property {boolean} block? - Whether it is a block of the function it is in.
;;  * @property {pair} start - Where it begins, (line . column).
;;  * @property {list} children - The ranges finished in it, latest first.
;;  */
(define-record-type open-range
  (make-open-range scope binder frame? block? start children)
  open-range?
  (scope open-range-scope)
  (binder open-range-binder)
  (frame? open-range-frame?)
  (block? open-range-block?)
  (start open-range-start)
  (children open-range-children))

;; /**
;;  * The JavaScript names of one unit's locals. A local is named wherever the
;;  * code reads it, so its name is worked out once and kept.
;;  * @property {weak-table} by-local - Each local's name, by the local.
;;  * @property {weak-table} taken - The names given, each as a symbol.
;;  */
(define-record-type local-names
  (make-local-names* by-local taken)
  local-names?
  (by-local local-names-by-local)
  (taken local-names-taken))

;; /**
;;  * What rendering items has written so far.
;;  * @property {string|boolean} text - The text, #f until the first line.
;;  * @property {list} spans - Each line's span, most recent first.
;;  * @property {integer} line - How many lines have been written.
;;  * @property {list} open - The ranges open, innermost first (`open-range`
;;  *   in scopes.scm).
;;  * @property {list} ranges - The outermost ranges finished, most recent
;;  *   first.
;;  * @property {original-scope|boolean|symbol} scope - The scope of the last
;;  *   line written, as `enter-scope` takes it, or `unknown` once a range has
;;  *   opened or closed since: most lines are in the scope of the line before,
;;  *   and need nothing opened or closed.
;;  */
(define-record-type rendering
  (make-rendering text spans line open ranges scope)
  rendering?
  (text rendering-text)
  (spans rendering-spans)
  (line rendering-line)
  (open rendering-open)
  (ranges rendering-ranges)
  (scope rendering-scope))

;; /**
;;  * What every procedure in one compilation unit shares: the lifting plan,
;;  * how each global is reached -- each a library's own binding, by the key
;;  * the lowering gave it, from the library's environment (`library-global-key`
;;  * in ir.scm) -- the constant pool, the factories emitted so
;;  * far, where each call site resumes, the runtime values its code names
;;  * (see `runtime`), each of its functions' locals' names (see
;;  * `function-names`), whether each procedure its code makes can be made
;;  * an interpreted closure again (see `way-back`), the scopes of its
;;  * Scheme, or #f if its source map is to have none (see scopes.scm), and its
;;  * globals that hold a record's constructor, predicate, accessor or
;;  * modifier, as (global kind . what) (see "Records").
;;  *
;;  * A call site's resume block and saved locals are decided by the twin,
;;  * which is generated first, and read by the fast form, which has to spill
;;  * into exactly the frame the twin restores.
;;  */
(define-record-type unit
  (make-unit plan globals library-globals global-indices guarded fixed constants factories emitted sites
             runtime names ways-back? source-scopes records unbacked? frame-shapes late assigned)
  unit?
  (plan unit-plan)
  (globals unit-globals)
  (library-globals unit-library-globals)
  (global-indices unit-global-indices)
  (guarded unit-guarded)
  (fixed unit-fixed)
  (constants unit-constants set-unit-constants!)
  (factories unit-factories set-unit-factories!)
  (emitted unit-emitted set-unit-emitted!)
  ;; The number each fast form gave each of its suspension points, by the
  ;; call or capture node, which the twin resumes it at (`note-fast-sites!`).
  (sites unit-sites)
  (runtime unit-runtime set-unit-runtime!)
  (names unit-names)
  (ways-back? unit-ways-back?)
  (source-scopes unit-source-scopes)
  (records unit-records)
  ;; Whether a procedure of code generated with ways back to fall back by
  ;; was left without one, having no lambda to make a closure of.
  (unbacked? unit-unbacked? set-unit-unbacked!)
  ;; Each set of locals a frame of the unit saves, the latest first, which
  ;; numbers its constructor (see `frame-constructor`).
  (frame-shapes unit-frame-shapes set-unit-frame-shapes!)
  ;; The unit's procedures whose resumable forms are made when first needed,
  ;; or #f if it makes them with their fast forms (see "Resumable forms made
  ;; when first needed").
  (late unit-late)
  ;; The globals the unit assigns, each through a function made on its first
  ;; assignment (`global-accessors`).
  (assigned unit-assigned))

;; /**
;;  * The state of one emission -- one form of one procedure.
;;  *
;;  * Each emission counts its temporaries from zero, the two forms of the same
;;  * procedure included. That is the point: they must arrive at the same name
;;  * for the same value, and they only do if neither inherits a count.
;;  *
;;  * `out` is the statements so far, most recent first -- in the twin, those of
;;  * the current block. `declared` is every local the emission introduced, most
;;  * recent first. `loop-targets` is the stack of loops a looping call can jump
;;  * to. `blocks` holds the twin's finished blocks by number, and `sites` its
;;  * suspension points with the block each resumes at. `span` is the source
;;  * span of the call being emitted, which each statement emitted meanwhile is
;;  * noted as coming from (`emit!`), or #f; `placing` is the span the next
;;  * statement is to be placed at instead, the first of a node's code, or #f
;;  * (`with-node-placed`). `scope` is the innermost scope of the Scheme the
;;  * code being emitted is in, below the procedure's own, or #f
;;  * (`with-scope-of`). `lazy-rest` is the procedure's rest parameter, where
;;  * the fast form makes it a list only where it must, or #f (see "A rest
;;  * parameter"). `unshared` is how many temporaries the fast form took for
;;  * code the resumable form has none of, named apart (`unshared-temp!`). `doubles` is
;;  * the locals that hold raw doubles where the emission is, and `smalls` those
;;  * that hold small integers, inside the copy of a loop run on them (see
;;  * "Loops on raw doubles and small integers"). `reals` is the doubles the copy holds of locals bound
;;  * outside it, each with the variable it holds it in, and `own` the variables of its own it holds
;;  * the rest in, each with its local (`copy-variable!`); `booleans` the temporaries in it that hold
;;  * an inlined comparison's value, a JavaScript boolean (`boolean-test?`). `exit` is how a path that ends here leaves, inside the
;;  * body of a loop placed where its value is wanted: (temporary . statement),
;;  * the temporary that takes the loop's value and the statement that leaves
;;  * the loop; #f where such a path returns (`emit-return!`).
;;  */
(define-record-type form
  (make-form name ir unit mode path counter labels loops loop-targets declared
             out blocks block-count current sites frames depth span placing scope lazy-rest unshared doubles
             smalls reals own booleans exit leave)
  form?
  (name form-name)
  (ir form-ir)
  (unit form-unit)
  (mode form-mode)
  (path form-path)
  (counter form-counter set-form-counter!)
  (labels form-labels set-form-labels!)
  (loops form-loops set-form-loops!)
  (loop-targets form-loop-targets set-form-loop-targets!)
  (declared form-declared set-form-declared!)
  (out form-out set-form-out!)
  (blocks form-blocks set-form-blocks!)
  (block-count form-block-count set-form-block-count!)
  (current form-current set-form-current!)
  (sites form-sites set-form-sites!)
  (frames form-frames set-form-frames!)
  (depth form-depth set-form-depth!)
  (span form-span set-form-span!)
  (placing form-placing set-form-placing!)
  (scope form-scope set-form-scope!)
  (lazy-rest form-lazy-rest)
  (unshared form-unshared set-form-unshared!)
  (doubles form-doubles set-form-doubles!)
  (smalls form-smalls set-form-smalls!)
  (reals form-reals set-form-reals!)
  (own form-own set-form-own!)
  (booleans form-booleans set-form-booleans!)
  (exit form-exit set-form-exit!)
  (leave form-leave set-form-leave!))

(define-record-type <loop-target>
  (make-loop-target name params fixed-arity procedure assign jump)
  loop-target?
  (name loop-name)
  (params loop-params)
  (fixed-arity loop-fixed-arity?)
  (procedure loop-procedure?)
  (assign loop-assign)
  (jump loop-jump))

;; /**
;;  * The procedures of a unit whose resumable forms are made when first
;;  * needed, and what making one needs.
;;  * @property {unit} unit - The unit, its code generated.
;;  * @property {list} procedures - Each procedure, the latest first, as
;;  *   (lam name shown path given): its lambda IR node, its fast form's
;;  *   name, the name it shows as, its place in the tree of procedures, and the
;;  *   names of what its stub gives it (`late-stub`).
;;  * @property {string} url - Where the unit's code says it comes from
;;  *   (`source-url` in driver.scm), which its resumable forms' extends.
;;  */
(define-record-type late-unit
  (make-late-unit unit procedures url)
  late-unit?
  (unit late-unit-unit set-late-unit-unit!)
  (procedures late-unit-procedures set-late-unit-procedures!)
  (url late-unit-url set-late-unit-url!))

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
;;; ==========================================================================
;;; src/compiler/ir.scm, but for its record types
;;; ==========================================================================

;;; ir.scm -- lowering core forms to compiler IR.
;;;
;;; This is the compiler's lowering pass, and it is Scheme because the compiler
;;; is meant to end up in Scheme. It lowers the core forms the expander,
;;; `(scheme-js expander)`, makes of a program, and the IR it returns goes,
;;; still as Scheme data, to code generation in `emit.scm`.
;;;
;;; ## Running this at a useful speed
;;;
;;; A self-hosted pass has to be compiled by the tier it is part of, and the
;;; tier has to reach the standard library too. Lowering calls `memq` and `assq`
;;; on every scope lookup and every global it records, and those are themselves
;;; Scheme; with them interpreted, this module crosses into the interpreter on
;;; its hottest path and the tier is worth 1.5x. With them compiled it is worth
;;; 20x. Both this file and the library are therefore compiled at build time
;;; into `src/packaging/`, and `lowering.js` installs that code rather than
;;; generating any.
;;;
;;; The bootstrap underneath is the interpreter, which can always run this file
;;; from source. That is what makes the chain terminate without a compiler
;;; written in another language: a checkout with no prebuilt code at all still
;;; compiles, slowly, and the first thing it produces is the code that makes it
;;; fast.
;;;
;;; ## Two constraints the language imposes
;;;
;;;   - Sets and maps here are lists, although SRFI 125 hash tables exist,
;;;     because the lists are short. Measured over the 993 lambdas in
;;;     `npm run benchmark:self-host`, a scope lookup's `assq` scans 1.85
;;;     entries on average and a `memq` on the lowering state 6.8; even
;;;     `earley:make-parser`, the deepest nesting in the corpus, averages 2.5.
;;;     A compiled hash-table lookup costs about 100 ns, which a scan that
;;;     short should never need. What the lists do cost is the compiled `assq`
;;;     and `memq` themselves: about 300 ns a call, almost none of it spent
;;;     scanning, because each call and each step of its loop goes through the
;;;     tier's trampoline. That is 39% of lowering time, and a matter for the
;;;     code the tier generates for loops, not for this file.
;;;   - Nothing here names a form the tier declines -- an exception handler,
;;;     `dynamic-wind`, `parameterize` -- since the tier would leave the
;;;     procedure that names it interpreted. `apply`, `values` and `call/cc`
;;;     it compiles, and a lowering that fails escapes through a continuation
;;;     (`fail!`) rather than returning a sentinel every caller checks.
;;;
;;; ## Representation
;;;
;;; A core form is a list whose head is a tag (`src/core/scheme/expander.sld`
;;; lists them); this pass reads
;;;
;;;     (lit value) (var name) (if test then else) (seq exprs)
;;;     (lambda params rest name body ...) (let var init body)
;;;     (letrec names inits body ...) (set name value) (define name value)
;;;     (app fn args)
;;;
;;; and declines the rest, and `(other description)`, a form the host could
;;; not give as a core form. A core form's span is where it was read from,
;;; the reader's, kept as its `source` (`core-span`); data written by hand has
;;; none, and nor has what a macro's template made, but the expansion's
;;; outermost form, which the expander gives its use's span.
;;;
;;; An IR node is the same idea, with the fields the JavaScript version stores
;;; in an object, in the same order:
;;;
;;;     (const value tail) (local name tail callable) (global name tail callable)
;;;     (if test then else tail callable) (seq exprs tail callable)
;;;     (lambda params rest name body tail callable)
;;;     (let name init body tail callable)
;;;     (letrec names inits body tail callable inline)
;;;     (set name local value tail) (define name value tail)
;;;     (call fn args tail loop span)
;;;
;;; A call's `span` is its application's, which the source map of the code
;;; generated for it reads (`sourcemap.scm`); the calls this pass synthesizes
;;; carry none, and may stop before `loop`. Any other node made from a form
;;; with a span has it beside it (`node-span`).
;;;
;;; A call's `loop` is `local` or `global` when the call is a tail call to the
;;; procedure that contains it, which the emitter compiles as a jump back to
;;; the procedure's top rather than a trip through the trampoline; see
;;; "Loops" below. Otherwise it is `#f`. A `letrec`'s `inline` is `#t` when
;;; the group is a loop the emitter can place inside the enclosing procedure in
;;; tail position, `value` when it can place it there and the code after it
;;; wants its value, and `#f` otherwise; see `inline-loop?`.
;;;
;;; Names are symbols, so membership tests are pointer comparisons. The
;;; JavaScript version compares strings, which V8 also makes a pointer
;;; comparison for interned strings, so neither side is favoured.
;;;
;;; A lowering that fails escapes, out of the whole lambda, with why
;;; (`fail!`): nothing a failed lowering made is kept, so there is nothing to
;;; undo, and no step need check what the step before it answered.

;; /**
;;  * Globals whose primitives transfer control, or whose semantics involve the
;;  * continuation. A procedure that references one is left to the interpreter.
;;  */
(define control-globals
  '(call/cc call-with-current-continuation
    call-with-values eval
    call-with-escape-continuation exit emergency-exit))

;; `values` is not here. It builds a multiple-values object and returns it,
;; which is an ordinary value; it never transfers control. `dynamic-wind`,
;; `with-exception-handler`, `raise`, and `raise-continuable` (and therefore
;; `guard` and `parameterize`) are ordinary Scheme procedures of `(scheme core)`
;; over `windList` and `handlerList` (winds.scm, handlers.scm), so compiled
;; procedures that name them no longer need to be declined.
;;
;; `apply` is not here either, although it returns a tail call rather than a value: it transfers to
;; an ordinary procedure with ordinary arguments, and a compiled trampoline can
;; continue that itself. What used to keep `apply` on the list was the shape of
;; the tail call it built -- one carrying an expression for the interpreter to
;; evaluate, which compiled code has no evaluator for. It names the procedure
;; and the arguments now.
;;
;; `call-with-values` stays, because its primitive hands the interpreter an
;; expression to evaluate. A direct two-argument call to it is rewritten during
;; lowering into calls the compiler can already make, and that rewrite records
;; no name, so reaching it by any other route still declines.
;;
;; `make-parameter` is not here: it is a procedure of (scheme core)'s that makes
;; a closure over a cell (parameter.scm), and calling it transfers no control.
;; What binds a parameter for a dynamic extent, `parameterize`, does, through
;; `dynamic-wind`.

;; ---------------------------------------------------------------------------
;; Lexical scope
;; ---------------------------------------------------------------------------
;;
;; A scope is a list of frames, innermost first. A frame is a one-element
;; vector holding an association list from name to "is this bound to a lambda
;; we lowered?". The vector exists because a frame is extended in place: an
;; internal `define` adds to the scope it is already being lowered in.
;;
;; Holding both facts in one alist entry is what makes shadowing fall out for
;; free. A name bound plainly in an inner scope hides a callable binding
;; outside it, because the inner entry is found first.

;; /**
;;  * Creates a scope nested inside another.
;;  * @param {list} parent - The enclosing scope, or '() at the outermost level.
;;  * @returns {list} The new scope.
;;  */
(define (make-scope parent)
  (cons (vector '()) parent))

;; /**
;;  * Records a name as bound in the innermost frame of a scope.
;;  * @param {list} scope - The scope to extend.
;;  * @param {symbol} name - The renamed variable.
;;  * @param {boolean|list} callable - Whether it is bound to a lambda we
;;  *   lowered; or, for a name bound to a constant and never assigned, the
;;  *   constant's IR node, which a reference to the name becomes
;;  *   (`constant-binding`).
;;  * @returns {unspecified}
;;  */
(define (scope-declare! scope name callable)
  (let ((frame (car scope)))
    (vector-set! frame 0 (cons (cons name callable) (vector-ref frame 0)))))

;; /**
;;  * Finds a name's binding entry, innermost frame first.
;;  * @param {list} scope - The scope to search.
;;  * @param {symbol} name - The renamed variable.
;;  * @returns {pair|boolean} The (name . callable) entry, or #f if unbound.
;;  */
(define (scope-lookup scope name)
  (if (null? scope)
      #f
      (let ((hit (assq name (vector-ref (car scope) 0))))
        (if hit hit (scope-lookup (cdr scope) name)))))

;; /**
;;  * @param {list} scope - The scope to search.
;;  * @param {symbol} name - The renamed variable.
;;  * @returns {boolean} Whether the name is lexically bound.
;;  */
(define (scope-has? scope name)
  (if (scope-lookup scope name) #t #f))

;; /**
;;  * @param {list} scope - The scope to search.
;;  * @param {symbol} name - The renamed variable.
;;  * @returns {boolean} Whether the name is bound to a lambda we lowered.
;;  */
(define (scope-callable? scope name)
  (let ((hit (scope-lookup scope name)))
    (and hit (eq? (cdr hit) #t))))

;; /**
;;  * The names a core form assigns anywhere in it, with `set`, added to those
;;  * found already. A local's name is unique to its binding, so a name found
;;  * is a binding assigned somewhere.
;;  *
;;  * Each form is searched by its shape (src/core/scheme/expander.sld), and
;;  * only in the parts that are forms. The others are data, whatever they look
;;  * like: a quoted datum, and the names a lambda or a letrec binds, which it
;;  * keeps as written beside their renamed forms -- `(lambda (set) set)` has
;;  * the list `(set)` in it, which is not an assignment. A form the lowering
;;  * does not lower is not searched, since its procedure is declined.
;;  * @param {list} form - A core form.
;;  * @param {list} found - The names found so far.
;;  * @returns {list}
;;  */
(define (assigned-names form found)
  (case (car form)
    ((set) (assigned-names (caddr form) (cons (cadr form) found)))
    ((library-set) (assigned-names (cadddr form) found))
    ((define) (assigned-names (caddr form) found))
    ((if) (assigned-names-in (cdr form) found))
    ((seq) (assigned-names-in (cadr form) found))
    ((app) (assigned-names-in (caddr form) (assigned-names (cadr form) found)))
    ((lambda) (assigned-names (list-ref form 4) found))
    ((letrec) (assigned-names (cadddr form) (assigned-names-in (caddr form) found)))
    (else found)))

;; /**
;;  * The names a list of core forms assigns (`assigned-names`).
;;  * @param {list} forms - The forms.
;;  * @param {list} found - The names found so far.
;;  * @returns {list}
;;  */
(define (assigned-names-in forms found)
  (fold assigned-names found forms))

;; /**
;;  * What a binding's name is declared as: the constant its initializer is, if
;;  * it is one and the name is never assigned -- so that a reference to the
;;  * name is the constant, as a literal would be: an inexact integer is then a
;;  * double in arithmetic rather than a box read from a variable
;;  * (`fast-operands` in inline.scm) -- or else whether it is a lambda.
;;  * @param {symbol} name - The renamed variable.
;;  * @param {list} init - The initializer's IR node.
;;  * @param {vector} st - The lowering state, which holds the names the
;;  *   procedure assigns.
;;  * @returns {boolean|list}
;;  */
(define (constant-binding name init st)
  (cond ((eq? (car init) 'lambda) #t)
        ((and (eq? (car init) 'const) (not (memq name (vector-ref st 13))))
         (list 'const (cadr init)))
        (else #f)))

;; ---------------------------------------------------------------------------
;; Lowering state
;; ---------------------------------------------------------------------------
;;
;; One mutable record threaded through the whole traversal, as a vector:
;;
;;   0  globals           symbols referenced free anywhere in the form
;;   1  calls-unknown?    whether any call has a callee this pass cannot name
;;   2  called-locals     locals that were called, having been bound to a lambda
;;   3  assigned-locals   locals that are the target of a set!
;;   4  abort             the escape a failure takes out of the lowering
;;                        (`fail!`), set as the lowering starts
;;   5  synthesized       counter for names this pass invents rather than reads
;;   6  captures?         whether the form captures a continuation itself
;;   7  suspends?         whether it has a point it can be suspended at
;;   8  self              the procedure being lowered, if a call can loop to it
;;   9  pending-self      the binding the next lambda lowered is bound to
;;  10  local-loops       calls tagged as local loops, checked once all is seen
;;  11  defined           names bound by internal definitions, in order
;;  12  library-globals   each library's binding referred to, as
;;                        (key name . env): see `library-global-key`
;;  13  assigned          the names the procedure assigns anywhere, found
;;                        before it is lowered, so that a binding is known
;;                        constant where it is declared (`constant-binding`)
;;  14  receiver          the local holding `this` for the innermost lambda
;;                        being lowered that reads it, or #f (`receiver-local`)
;;  15  enclosing         the loops around the innermost lambda that a tail
;;                        call in it could jump to, were it and every loop
;;                        between placed inline (`enclosing-loop`)
;;  16  tentative         the calls tagged as such jumps in the group of
;;                        lambdas being lowered, each (call . loop), settled
;;                        once the group's placement is decided
;;                        (`settle-enclosing-jumps!`)
;;  17  deferred          a named `let`'s group, lowered as an operator, with
;;                        its tentative calls, until its call is lowered
;;                        (`lower-named-let-call`)
;;  18  claimed           the names internal definitions define that are a
;;                        binding's own: one another body defines again is
;;                        renamed there (`definition-renames!`)
;;  19  reads-this?       whether the procedure reads `this` anywhere, found
;;                        before it is lowered, so that a lambda inside one
;;                        that does not is not searched for it (`mentions-this?`)

;; /**
;;  * Creates an empty lowering state.
;;  * @returns {vector} The state.
;;  */
(define (make-state) (vector '() #f '() '() #f 0 #f #f #f #f '() '() '() '() #f '() '() '() '() #t))

(define (state-globals st) (vector-ref st 0))
(define (state-calls-unknown? st) (vector-ref st 1))
(define (state-captures? st) (vector-ref st 6))

;; /**
;;  * Records a free reference to a global, without duplicating it.
;;  * @param {vector} st - The lowering state.
;;  * @param {symbol} name - The global's renamed name.
;;  * @returns {unspecified}
;;  */
(define (state-add-global! st name)
  (if (memq name (vector-ref st 0))
      #f
      (vector-set! st 0 (cons name (vector-ref st 0)))))

;; /**
;;  * The global a library's own binding is known by: a name of its own, the
;;  * binding's and the library's, `eqv?@scheme.control`, which no other global
;;  * has, so that everything after this pass treats it as a global of the
;;  * procedure's; what reads its value, or writes it, finds the library's
;;  * environment by it (`lowered-library-globals`). A library's macro refers
;;  * so to the library's binding, where the macro is used outside it
;;  * (`library-binding-env` in src/core/scheme/expander.scm).
;;  * @param {vector} st - The lowering state.
;;  * @param {symbol} name - The binding's name.
;;  * @param {object} env - The library's environment.
;;  * @returns {symbol}
;;  */
(define (library-global-key st name env)
  (let ((known (find (lambda (entry) (and (eq? (cadr entry) name) (eq? (cddr entry) env)))
                     (vector-ref st 12))))
    (if known
        (car known)
        (let ((key (string->symbol
                    (string-append (symbol->string name) "@" (library-key-of env)))))
          (vector-set! st 12 (cons (cons key (cons name env)) (vector-ref st 12)))
          key))))

;; /**
;;  * A library's environment's name, its parts joined with dots, as the
;;  * library system keys it: `scheme.control`.
;;  * @param {object} env - The environment.
;;  * @returns {string}
;;  */
(define (library-key-of env)
  (let ((name (js-ref env "libraryName")))
    (if (and (vector? name) (> (vector-length name) 0))
        (let join ((parts (cdr (vector->list name))) (key (vector-ref name 0)))
          (if (null? parts) key (join (cdr parts) (string-append key "." (car parts)))))
        "library")))

;; /**
;;  * Records that some call in this form has a callee the pass cannot name.
;;  * @param {vector} st - The lowering state.
;;  * @returns {unspecified}
;;  */
(define (state-calls-unknown! st) (vector-set! st 1 #t))

;; /**
;;  * Records that the form captures a continuation itself.
;;  * @param {vector} st - The lowering state.
;;  * @returns {unspecified}
;;  */
(define (state-captures! st) (vector-set! st 6 #t))

;; /**
;;  * Records that the form has a point it can be suspended at -- a non-tail
;;  * call or a capture. A form with neither is never reified into a frame.
;;  * @param {vector} st - The lowering state.
;;  * @returns {unspecified}
;;  */
(define (state-suspends! st) (vector-set! st 7 #t))

;; /**
;;  * Records that a local bound to a lambda was called.
;;  * @param {vector} st - The lowering state.
;;  * @param {symbol} name - The local's name.
;;  * @returns {unspecified}
;;  */
(define (state-called-local! st name)
  (if (memq name (vector-ref st 2))
      #f
      (vector-set! st 2 (cons name (vector-ref st 2)))))

;; /**
;;  * Records that a local is assigned by set!.
;;  * @param {vector} st - The lowering state.
;;  * @param {symbol} name - The local's name.
;;  * @returns {unspecified}
;;  */
(define (state-assigned-local! st name)
  (if (memq name (vector-ref st 3))
      #f
      (vector-set! st 3 (cons name (vector-ref st 3)))))

;; /**
;;  * Fails the lowering: escapes out of it, with why, which is what
;;  * `lower-lambda` answers. Nothing is undone on the way out, since a failed
;;  * lowering's state is dropped whole.
;;  * @param {vector} st - The lowering state.
;;  * @param {string} reason - Human-readable cause.
;;  * @returns {never}
;;  */
(define (fail! st reason)
  ((vector-ref st 4) (make-lowering-failure reason)))

;; ---------------------------------------------------------------------------
;; Loops
;; ---------------------------------------------------------------------------
;;
;; A tail call returns a pending call to the trampoline, which allocates and
;; round-trips on every iteration: measured, about 95 ns an iteration of an
;; empty compiled loop, and most of what a compiled `assq` costs on a
;; two-entry list. When the callee is certainly the procedure making the call,
;; the emitter can instead reassign the parameters and jump back to the top.
;; This pass decides when that is, because it is the one that knows which
;; lambda each name is bound to.
;;
;; Two bindings qualify. A procedure bound by `letrec` -- a named `let`, a
;; `do` -- or by an internal definition is certainly itself when its body
;; calls that name, provided the name is never assigned and defined only once;
;; both are known only at the end, so such calls are tagged as they are seen
;; and untagged afterwards if either fails. A top-level procedure calling its
;; own global name is itself only while the global is not redefined, which can
;; happen after this code was compiled, so that call is tagged `global` and the
;; emitter guards it on the binding.
;;
;; "The procedure making the call" is the innermost lambda. A lambda nested
;; inside a loop is a different procedure, and a call from it to the loop's
;; name is an ordinary call; `self` is reset on entering every lambda for that
;; reason. The argument count must match and there must be no rest parameter,
;; so that reassigning the parameters is the whole of the call.
;;
;; But a loop placed inline (`inline-loop?`) is the enclosing procedure's code,
;; so a tail call from its body to a loop around it -- the one it was entered
;; from, or the procedure itself -- is a jump to that loop's head, as long as
;; every loop between is placed inline too: the evaluator's loop, whose inner
;; loop over an application's operands ends by going round the outer one
;; again, made a trip through the trampoline at every step without it. Whether
;; a group is placed inline is known only once it is lowered, so such a call
;; is tagged `outer` as it is seen (`enclosing-loop`), and settled as each
;; group around it is decided (`settle-enclosing-jumps!`): dropped if the group
;; is not placed inline, tagged as a jump once the group directly inside its
;; loop is, and otherwise left to the group outside.

;; /**
;;  * Names the binding the next lambda lowered is bound to.
;;  * @param {vector} st - The lowering state.
;;  * @param {symbol} kind - 'local or 'global.
;;  * @param {symbol} name - The binding's name.
;;  * @returns {unspecified}
;;  */
(define (state-pending-self! st kind name)
  (vector-set! st 9 (cons kind name)))

;; /**
;;  * The binding a lambda about to be lowered is bound to, as a `self` record,
;;  * consuming it so that no lambda nested inside can claim it.
;;  * @param {vector} st - The lowering state.
;;  * @param {list} node - The lambda's AST node.
;;  * @returns {list|boolean} (kind name arity), or #f if calls cannot loop.
;;  */
(define (take-self! st node)
  (let ((pending (vector-ref st 9)))
    (vector-set! st 9 #f)
    (if (and pending (not (ast-2 node)))
        (list (car pending) (cdr pending) (length (ast-1 node)))
        #f)))

;; /**
;;  * The loop tag for a call, and a note of it if it has to be checked later.
;;  * @param {list} fn - The lowered callee.
;;  * @param {list} args - The lowered arguments.
;;  * @param {boolean} tail - Whether the call is in tail position.
;;  * @param {vector} st - The lowering state.
;;  * @returns {symbol|boolean} 'local, 'global or #f.
;;  */
(define (loop-kind fn args tail st)
  (let ((self (vector-ref st 8)))
    (if (and tail self (calls-loop? fn args self))
        (car self)
        #f)))

;; /**
;;  * Whether a lowered callee and arguments are a call of a loop: its binding,
;;  * with as many arguments as it has parameters.
;;  * @param {list} fn - The lowered callee.
;;  * @param {list} args - The lowered arguments.
;;  * @param {list} self - The loop, as `take-self!` answers.
;;  * @returns {boolean}
;;  */
(define (calls-loop? fn args self)
  (and (eq? (car fn) (car self))
       (eq? (ast-1 fn) (cadr self))
       (= (length args) (caddr self))))

;; /**
;;  * The loop around the innermost lambda that a tail call is to, if it is to
;;  * one: a jump to its head, should the lambda and every loop between be
;;  * placed inline.
;;  * @param {list} fn - The lowered callee.
;;  * @param {list} args - The lowered arguments.
;;  * @param {boolean} tail - Whether the call is in tail position.
;;  * @param {vector} st - The lowering state.
;;  * @returns {list|boolean} The loop, as `take-self!` answers, or #f.
;;  */
(define (enclosing-loop fn args tail st)
  (and tail (find (lambda (loop) (calls-loop? fn args loop)) (vector-ref st 15))))

;; /**
;;  * Settles the calls tagged as jumps to loops around a group of lambdas, now
;;  * that whether it is placed inline is decided: each is dropped if it is
;;  * not, or if it is placed where its value is wanted, since the loop around
;;  * then goes on after the group and a call ending the group's body does not
;;  * end the loop's; tagged as a jump if it is placed in tail position and the
;;  * call's loop is the lambda the group is in, all the groups between having
;;  * been placed inline already; and left to the group outside otherwise.
;;  * @param {vector} st - The lowering state, its `tentative` the calls made
;;  *   outside the group so far.
;;  * @param {list} calls - The group's calls, each (call . loop).
;;  * @param {boolean|symbol} inline - How the group is placed (`inline-loop?`).
;;  * @returns {unspecified}
;;  */
(define (settle-enclosing-jumps! st calls inline)
  (let ((self (vector-ref st 8)))
    (vector-set! st 16
      (fold (lambda (entry outside)
              (let ((call (car entry)) (loop (cdr entry)))
                (cond ((not (eq? inline #t)) (set-car! (cddddr call) #f) outside)
                      ((eq? loop self)
                       (set-car! (cddddr call) (car loop))
                       (if (eq? (car loop) 'local) (vector-set! st 10 (cons call (vector-ref st 10))))
                       outside)
                      (else (cons entry outside)))))
            (vector-ref st 16)
            calls))))

;; /**
;;  * Whether a `letrec` group can be emitted as a loop in the procedure that
;;  * enters it, rather than as a procedure of its own.
;;  *
;;  * Iterating already jumps; entering still makes a closure and returns a
;;  * pending call, once per call of the enclosing procedure -- for `assq` on a
;;  * two-entry list, nearly the whole cost. A group qualifies when it is one
;;  * lambda without a rest parameter; its body is a single tail call to that
;;  * name with the right number of arguments; and every other mention of the
;;  * name is one of the lambda's own looping calls. Then the name is never
;;  * needed as a value, and the lambda is only ever running as a loop entered
;;  * from here. It can be decided now rather than at the end, because every
;;  * mention of the name lies inside the group, which is fully lowered.
;;  *
;;  * A group not in tail position qualifies too: the code after it wants its
;;  * value, so the emitter has each way out of its body leave the loop with
;;  * that value rather than return it. Made as a closure, a loop inside
;;  * another loop's body was made again at each turn of the outer loop:
;;  * `simp3` in benchmarks/r7rs/src/simplex.scm made its inner loop once for
;;  * each row of a matrix of five, which was much of running it.
;;  *
;;  * When a value-position loop itself contains an inner loop already placed
;;  * inline, inlining the outer loop too concentrates multiple nested loops
;;  * into one JavaScript function, which can push the enclosing function past
;;  * JavaScriptCore's 10,000-byte DFG/FTL caller inlining budget (and 60,000-
;;  * byte FTL compilation budget, as in `benchmarks/r7rs/src/fft.scm` and
;;  * `benchmarks/r7rs/src/simplex.scm`). Such a loop is marked `lifted`:
;;  * emitted as a flat unit-level helper taking its free variables and loop
;;  * parameters directly, with no closure allocation and no closure context.
;;  *
;;  * @param {list} names - The group's names.
;;  * @param {list} inits - Their lowered initializers.
;;  * @param {list} body - The lowered body.
;;  * @param {boolean} tail - Whether the group is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {boolean|symbol} #t to place it in tail position, `value` to
;;  *   place it inline where its value is wanted, `lifted` to lift it as a
;;  *   direct-parameter unit helper, or #f not to specialize it.
;;  */
(define (inline-loop? names inits body tail st)
  (and (null? (cdr names))
       (let ((name (car names))
             (lam (car inits)))
         (and (not (caddr lam))
              (eq? (car body) 'call)
              (eq? (car (cadr body)) 'local)
              (eq? (cadr (cadr body)) name)
              (= (length (caddr body)) (length (cadr lam)))
              (not (memq name (vector-ref st 3)))
              (equal? (mentions-all name (caddr body) (cons 0 0)) (cons 0 0))
              (let ((uses (mentions name lam (cons 0 0))))
                ;; No mention except as a callee, and every call a looping one.
                (and (= (car uses) 0)
                     (= (cdr uses) (looping-calls name lam))))))
       (cond (tail #t)
             ((contains-placed-loop? (car (cddddr (car inits)))) 'lifted)
             (else 'value))))

;; /**
;;  * Whether an IR subtree contains a `letrec` loop placed inline in the same
;;  * JavaScript function (marked `#t` or `value`), without crossing into
;;  * nested `lambda` bodies which are emitted as separate functions.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (contains-placed-loop? node)
  (case (car node)
    ((lambda) #f)
    ((letrec)
     (or (and (memq (list-ref node 6) '(#t value)) #t)
         (any contains-placed-loop? (caddr node))
         (contains-placed-loop? (cadddr node))))
    ((if) (or (contains-placed-loop? (cadr node))
              (contains-placed-loop? (caddr node))
              (contains-placed-loop? (cadddr node))))
    ((seq) (any contains-placed-loop? (cadr node)))
    ((let) (or (contains-placed-loop? (caddr node))
               (contains-placed-loop? (cadddr node))))
    ((set) (contains-placed-loop? (cadddr node)))
    ((define) (contains-placed-loop? (caddr node)))
    ((call) (or (contains-placed-loop? (cadr node))
                (any contains-placed-loop? (caddr node))))
    ((capture escape) (contains-placed-loop? (cadr node)))
    (else #f)))

;; /**
;;  * Counts a name's mentions in an IR subtree: as the callee of a call, and
;;  * anywhere else. Nested lambdas are searched too, since a mention there is
;;  * still a mention.
;;  * @param {symbol} name - The name.
;;  * @param {list} node - An IR node.
;;  * @param {pair} counts - (other . calls) so far.
;;  * @returns {pair} (other . calls).
;;  */
(define (mentions name node counts)
  (let ((tag (car node)))
    (cond ((eq? tag 'const) counts)
          ((eq? tag 'global) counts)
          ((eq? tag 'local)
           (if (eq? (cadr node) name) (cons (+ (car counts) 1) (cdr counts)) counts))
          ((eq? tag 'call)
           (let ((fn (cadr node)))
             (mentions-all name (caddr node)
                           (if (and (eq? (car fn) 'local) (eq? (cadr fn) name))
                               (cons (car counts) (+ (cdr counts) 1))
                               (mentions name fn counts)))))
          ((eq? tag 'if)
           (mentions name (cadddr node)
                     (mentions name (caddr node) (mentions name (cadr node) counts))))
          ((eq? tag 'seq) (mentions-all name (cadr node) counts))
          ((eq? tag 'lambda) (mentions name (car (cddddr node)) counts))
          ((eq? tag 'let) (mentions name (cadddr node) (mentions name (caddr node) counts)))
          ((eq? tag 'letrec)
           (mentions name (cadddr node) (mentions-all name (caddr node) counts)))
          ((eq? tag 'set)
           (mentions name (cadddr node)
                     (if (eq? (cadr node) name) (cons (+ (car counts) 1) (cdr counts)) counts)))
          ((eq? tag 'define) (mentions name (caddr node) counts))
          ((memq tag '(capture escape)) (mentions name (cadr node) counts))
          (else (cons (+ (car counts) 1) (cdr counts))))))

;; /**
;;  * `mentions` over a list of IR nodes.
;;  * @param {symbol} name - The name.
;;  * @param {list} nodes - IR nodes.
;;  * @param {pair} counts - (other . calls) so far.
;;  * @returns {pair} (other . calls).
;;  */
(define (mentions-all name nodes counts)
  (if (null? nodes)
      counts
      (mentions-all name (cdr nodes) (mentions name (car nodes) counts))))

;; /**
;;  * How many calls to a name inside a lambda are tagged as that lambda's own
;;  * looping calls. Those are only ever in the lambda's own body, or the body
;;  * of a loop placed inline in it, since any other nested lambda is a
;;  * different procedure, so only those bodies are searched.
;;  * @param {symbol} name - The lambda's name.
;;  * @param {list} lam - The lambda's IR node.
;;  * @returns {integer}
;;  */
(define (looping-calls name lam)
  (let count ((node (car (cddddr lam))))
    (let ((tag (car node)))
      (cond ((eq? tag 'call)
             (let ((fn (cadr node)))
               (if (and (eq? (car fn) 'local) (eq? (cadr fn) name)
                        (car (cddddr node)))
                   1
                   0)))
            ((eq? tag 'if) (+ (count (caddr node)) (count (cadddr node))))
            ((eq? tag 'seq) (if (null? (cadr node)) 0 (count (last-of (cadr node)))))
            ((eq? tag 'let) (count (cadddr node)))
            ;; A loop placed inline in tail position is this lambda's code,
            ;; its body's jumps included. One placed where its value is
            ;; wanted makes none to a loop around it.
            ((eq? tag 'letrec)
             (+ (count (cadddr node))
                (if (eq? (list-ref node 6) #t) (count (car (cddddr (car (caddr node))))) 0)))
            (else 0)))))

;; /**
;;  * Records an internal definition's name, so that one defined twice is
;;  * known not to be a single binding.
;;  * @param {vector} st - The lowering state.
;;  * @param {symbol} name - The defined name.
;;  * @returns {unspecified}
;;  */
(define (state-defined! st name)
  (vector-set! st 11 (cons name (vector-ref st 11))))

;; /**
;;  * Untags every local loop whose name turned out to be assigned or defined
;;  * more than once, now that the whole procedure has been seen, and every
;;  * call to a loop around it that was never settled as a jump.
;;  * @param {vector} st - The lowering state.
;;  * @returns {unspecified}
;;  */
(define (confirm-local-loops! st)
  ;; A call still tagged as a jump to a loop around it was never settled: its
  ;; group was a named `let`'s operator never called.
  (for-each (lambda (entry) (set-car! (cddddr (car entry)) #f))
            (append (vector-ref st 16) (append-map cdr (vector-ref st 17))))
  (let ((assigned (vector-ref st 3))
        (defined (vector-ref st 11)))
    (for-each
      (lambda (call)
        (let ((name (ast-1 (cadr call))))
          (if (or (memq name assigned)
                  (let ((first (memq name defined)))
                    (and first (memq name (cdr first)))))
              (set-car! (cddddr call) #f)
              #f)))
      (vector-ref st 10))))

;; ---------------------------------------------------------------------------
;; Reading the analyzed AST
;; ---------------------------------------------------------------------------

(define (ast-tag node) (car node))
(define (ast-1 node) (cadr node))
(define (ast-2 node) (caddr node))
(define (ast-3 node) (cadddr node))
(define (ast-4 node) (car (cddddr node)))

;; /**
;;  * A core form's source span, or #f: its `source`, where the expander keeps
;;  * the span of the text it was made from, and the lowering, of a form it
;;  * rebuilt, that of the form it was made from (`rename-locals`).
;;  * @param {list} node - A core form.
;;  * @returns {object|boolean}
;;  */
(define (core-span node)
  (let ((span (js-ref node "source")))
    (if (or (js-undefined? span) (js-null? span)) #f span)))

;; /**
;;  * The source span of each IR node made from a core form that had one, but a
;;  * call, which keeps its own (`call`'s `span`). Kept beside the nodes rather
;;  * than in them, so that no node changes shape; the emitter places the code
;;  * it generates for a node at the node's span (`emit.scm`).
;;  */
(define node-spans (make-weak-table))

;; /**
;;  * The source span of the core form an IR node was made from, or #f.
;;  * @param {list} node - An IR node.
;;  * @returns {object|boolean}
;;  */
(define (node-span node) (weak-table-ref node-spans node))

;; /**
;;  * The core form each `lambda` node was made from, and the local each
;;  * constant a reference to a local bound to a constant became was read
;;  * as: what a procedure compiled code makes needs, to be made an interpreted
;;  * closure again over what it captured (`way-back` in `emit.scm`), the core
;;  * form naming that local where the code has the constant.
;;  */
(define lambda-cores (make-weak-table))
(define constant-origins (make-weak-table))

;; /**
;;  * The core form a `lambda` node was made from, or #f.
;;  * @param {list} lam - A `lambda` IR node.
;;  * @returns {list|boolean}
;;  */
(define (lambda-core lam) (weak-table-ref lambda-cores lam))

;; /**
;;  * The lambda each lambda's core form that cp0.scm rewrote was made from
;;  * (`made-from` there). A procedure compiled from a rewritten form that is
;;  * made an interpreted closure again is made one of the form the program
;;  * wrote (`lambda-cores`), which calls the library procedures the rewrite
;;  * took the program's globals for, since it is made so only once one of
;;  * them may have changed.
;;  */
(define rewritten-lambdas (make-weak-table))

;; /**
;;  * The lambda's core form a program wrote that a lambda's core form was
;;  * made from: the form itself, unless cp0.scm rewrote it.
;;  * @param {list} node - A lambda's core form.
;;  * @returns {list}
;;  */
(define (original-core node) (or (weak-table-ref rewritten-lambdas node) node))

;; /**
;;  * The local a `const` node stands for, read where it was bound to the
;;  * constant, or #f.
;;  * @param {list} node - A `const` IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (constant-origin node) (weak-table-ref constant-origins node))

;; /**
;;  * Whether an IR node denotes something this pass can name as a callee.
;;  *
;;  * A global can be looked up and followed; a lambda, and a local bound to
;;  * one, were lowered here so their references are already recorded. Anything
;;  * else -- a bare parameter, most often -- is whatever the caller handed
;;  * over, and may capture a continuation without this procedure's text saying
;;  * so.
;;  *
;;  * @param {list} node - An IR node.
;;  * @returns {boolean} Whether the callee is nameable.
;;  */
(define (ir-callable? node)
  (let ((tag (car node)))
    (cond ((eq? tag 'local) (ast-3 node))
          ((eq? tag 'global) (ast-3 node))
          ((eq? tag 'lambda) (car (cdr (cddddr (cdr node)))))
          ((eq? tag 'if) (car (cddddr (cdr node))))
          ((eq? tag 'seq) (ast-3 node))
          ((eq? tag 'let) (car (cddddr (cdr node))))
          ((eq? tag 'letrec) (car (cddddr (cdr node))))
          (else #f))))

;; ---------------------------------------------------------------------------
;; Lowering
;; ---------------------------------------------------------------------------

;; /**
;;  * Lowers an analyzed AST node to IR, noting its source span beside it
;;  * (`node-spans`).
;;  * @param {list} node - An analyzed AST node.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the node is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} An IR node; a form it cannot lower fails the lowering
;;  *   (`fail!`).
;;  */
(define (lower-node node scope tail st)
  (let ((ir (lower-core-form node scope tail st))
        (span (core-span node)))
    ;; A node made from an inner form, as a local bound to a constant becomes
    ;; that constant, keeps the span it has.
    (if (and span (not (eq? (car ir) 'call)) (not (node-span ir)))
        (weak-table-set! node-spans ir span))
    (if (and (eq? (car ir) 'lambda) (eq? (ast-tag node) 'lambda))
        (weak-table-set! lambda-cores ir (original-core node)))
    ir))

;; /**
;;  * Lowers an analyzed AST node to IR (`lower-node`).
;;  * @param {list} node - An analyzed AST node.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the node is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} An IR node.
;;  */
(define (lower-core-form node scope tail st)
  (let ((tag (ast-tag node)))
    (cond
      ((eq? tag 'lit)
       (list 'const (ast-1 node) tail))

      ((eq? tag 'var)
       (let ((name (ast-1 node)))
         ;; One lookup decides all three: a local bound to a constant, a
         ;; local, or a global.
         (let ((hit (scope-lookup scope name)))
           (cond
             ;; `this` is no global: it is a method's receiver, which the
             ;; innermost lambda reading it took as it was entered
             ;; (`receiver-local`).
             ((and (not hit) (eq? name 'this) (vector-ref st 14))
              (receiver-read (vector-ref st 14) tail st))
             ((not hit)
              (state-add-global! st name)
              ;; A global callee is nameable in the sense this flag means: the
              ;; safety analysis can look it up and follow it. Not that it is
              ;; safe.
              (list 'global name tail #t))
             ((pair? (cdr hit))
              (let ((const (list 'const (cadr (cdr hit)) tail)))
                (weak-table-set! constant-origins const name)
                const))
             (else (list 'local name tail (eq? (cdr hit) #t)))))))

      ((eq? tag 'if)
       (let* ((test (lower-node (ast-1 node) scope #f st))
              (then (lower-node (ast-2 node) scope tail st))
              (other (lower-node (ast-3 node) scope tail st)))
         (list 'if test then other tail
               (if (ir-callable? then) (if (ir-callable? other) #t #f) #f))))

      ((eq? tag 'seq)
       (let ((body (lower-sequence (ast-1 node) scope tail st)))
         (list 'seq body tail
               (if (null? body) #f (if (ir-callable? (last-of body)) #t #f)))))

      ((eq? tag 'lambda)
       (let ((inner (make-scope scope))
             (outer-self (vector-ref st 8))
             (outer-enclosing (vector-ref st 15))
             (outer-receiver (vector-ref st 14))
             (receiver (and (vector-ref st 19) (mentions-this? (ast-4 node)) (receiver-name! st))))
         (declare-all! inner (ast-1 node))
         (if (ast-2 node) (scope-declare! inner (ast-2 node) #f) #f)
         (if receiver (scope-declare! inner receiver #f) #f)
         ;; This lambda is now the procedure a tail call could loop to, and
         ;; stops being it once its body is lowered; and, if it reads `this`,
         ;; the one whose receiver the reads find.
         (vector-set! st 8 (take-self! st node))
         ;; A loop's body could jump to the loops around it, were it placed
         ;; inline; any other lambda's is a procedure of its own.
         (vector-set! st 15 (cond ((not (vector-ref st 8)) '())
                                  (outer-self (cons outer-self outer-enclosing))
                                  (else outer-enclosing)))
         (if receiver (vector-set! st 14 receiver) #f)
         (let ((body (lower-body (ast-4 node) inner st)))
           (vector-set! st 8 outer-self)
           (vector-set! st 15 outer-enclosing)
           (vector-set! st 14 outer-receiver)
           (list 'lambda (ast-1 node) (ast-2 node) (ast-3 node)
                 (if receiver (receiver-binding receiver outer-receiver body) body)
                 tail #t))))

      ((eq? tag 'let)
       (let* ((init (lower-node (ast-2 node) scope #f st))
              (inner (make-scope scope)))
         (scope-declare! inner (ast-1 node) (constant-binding (ast-1 node) init st))
         (let ((body (lower-node (ast-3 node) inner tail st)))
           (list 'let (ast-1 node) init body tail
                 (if (ir-callable? body) #t #f)))))

      ((eq? tag 'letrec)
       ;; Every name is in scope in every initializer, which is what makes the
       ;; group mutually recursive, and every initializer is a lambda -- the
       ;; expander only builds this shape. Declaring them all callable before
       ;; lowering any of them is what lets a recursive or mutually recursive
       ;; call be recognised as a callee this pass can name.
       (let ((inner (make-scope scope))
             (outside (vector-ref st 16)))
         (declare-all-callable! inner (ast-1 node))
         (vector-set! st 16 '())
         (let* ((inits (lower-letrec-inits (ast-1 node) (ast-2 node) inner st))
                (calls (vector-ref st 16)))
           (vector-set! st 16 outside)
           (let* ((body (if (weak-table-ref arranged-forms node)
                            (lower-node (ast-3 node) inner tail st)
                            (lower-body-in (ast-3 node) inner st tail)))
                  (inline (inline-loop? (ast-1 node) inits body tail st))
                  (group (list 'letrec (ast-1 node) inits body tail (if (ir-callable? body) #t #f) inline)))
             ;; A named `let`'s group is placed when its call is lowered.
             (if (named-let-operator? group)
                 (vector-set! st 17 (cons (cons group calls) (vector-ref st 17)))
                 (settle-enclosing-jumps! st calls inline))
             group))))

      ((eq? tag 'library-var)
       (let ((key (library-global-key st (ast-1 node) (ast-2 node))))
         (state-add-global! st key)
         (list 'global key tail #t)))

      ((eq? tag 'library-set)
       (let* ((value (lower-node (ast-3 node) scope #f st))
              (key (library-global-key st (ast-1 node) (ast-2 node))))
         (state-add-global! st key)
         (list 'set key #f value tail)))

      ((eq? tag 'set)
       (let* ((value (lower-node (ast-2 node) scope #f st))
              (name (ast-1 node))
              (local (scope-has? scope name)))
         (if local
             (state-assigned-local! st name)
             (state-add-global! st name))
         (list 'set name local value tail)))

      ((eq? tag 'define)
       ;; Only reachable for an internal definition; the top-level case is
       ;; handled by the caller. The expander has already hoisted the name.
       (begin
         (state-defined! st (ast-1 node))
         (if (eq? (ast-tag (ast-2 node)) 'lambda)
             (state-pending-self! st 'local (ast-1 node))
             #f)
         (let ((value (lower-node (ast-2 node) scope #f st)))
           (scope-declare! scope (ast-1 node) (eq? (car value) 'lambda))
           (list 'define (ast-1 node) value tail))))

      ((eq? tag 'app)
       (let ((direct (lower-direct-application node scope tail st)))
         (if (not (eq? direct 'not-this-shape))
             direct
             (let ((values-call (lower-call-with-values node scope tail st)))
               (if (not (eq? values-call 'not-this-shape))
                   values-call
                   (let ((captured (lower-call-cc node scope tail st)))
                     (if (not (eq? captured 'not-this-shape))
                         captured
                         (lower-ordinary-application node scope tail st))))))))

      (else (fail! st (unsupported-form-reason node))))))

;; /**
;;  * Why a core form this pass does not lower is declined.
;;  * @param {list} node - The form.
;;  * @returns {string}
;;  */
(define (unsupported-form-reason node)
  (case (ast-tag node)
    ((other) (ast-1 node))
    ((scoped-var) "refers to a binding found by scopes as it runs")
    (else (string-append "unsupported form: " (symbol->string (ast-tag node))))))

;; /**
;;  * Lowers `(call/cc receiver)` as a capture made by compiled code.
;;  *
;;  * A continuation is the interpreter's frame stack, which the compiled frames
;;  * between the call and the interpreter do not appear in, so the primitive
;;  * cannot be called. The capture is emitted as a call site that suspends
;;  * instead: the procedure records what the capture needs, spills its locals
;;  * and reports the unwind outward, and the captured value arrives at the
;;  * resume point rather than from the call.
;;  *
;;  * One whose continuation is used only to escape (`escape-region?`, in
;;  * escape.scm) is lowered as a region instead: a call of the receiver with an
;;  * escape procedure, which captures nothing, but which a capture beneath can
;;  * suspend, as any call (`callWithEscape` in src/compiler/runtime.js).
;;  *
;;  * @param {list} node - An `app` AST node.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the application is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list|symbol} IR, or 'not-this-shape.
;;  */
(define (lower-call-cc node scope tail st)
  (let ((fn (ast-1 node)))
    (if (not (memq (ast-tag fn) '(var library-var)))
        'not-this-shape
        (if (not (if (eq? (ast-1 fn) 'call/cc)
                     #t
                     (eq? (ast-1 fn) 'call-with-current-continuation)))
            'not-this-shape
            ;; A local of the same name is not the primitive at all. A
            ;; library's binding, which a library's macro refers to -- `guard`
            ;; in (scheme control) -- is never a local.
            (if (and (eq? (ast-tag fn) 'var) (scope-has? scope (ast-1 fn)))
                'not-this-shape
                (if (not (= (length (ast-2 node)) 1))
                    'not-this-shape
                    (let ((receiver (lower-node (car (ast-2 node)) scope #f st)))
                      ;; The receiver is handed the continuation and called,
                      ;; so it is a callee this pass cannot name.
                      (state-calls-unknown! st)
                      (state-suspends! st)
                      (if (escape-region? node)
                          (list 'escape receiver tail)
                          (begin (state-captures! st)
                                 (list 'capture receiver tail))))))))))

;; /**
;;  * Lowers `(call-with-values producer consumer)` without the primitive.
;;  *
;;  * The primitive returns something only the interpreter can continue, and it
;;  * cannot be a plain procedure either, because the pending consumer
;;  * application would then sit in a frame a captured continuation could not
;;  * restore. The lowering does what the primitive does, with what the
;;  * compiler already emits: where both operands are lambdas written in place,
;;  * as `let-values` and `receive` write them, it runs their bodies where the
;;  * call is (`lower-values-in-place`); otherwise it calls the producer and
;;  * applies the consumer to its values (`lower-values-by-call`).
;;  *
;;  * @param {list} node - An `app` AST node.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the application is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list|symbol} IR, or 'not-this-shape.
;;  */
(define (lower-call-with-values node scope tail st)
  (let ((fn (ast-1 node)))
    (if (not (and (memq (ast-tag fn) '(var library-var))
                  (eq? (ast-1 fn) 'call-with-values)
                  ;; A local of the same name is not the primitive at all. A
                  ;; library's binding, which a library's macro refers to --
                  ;; `define-values` in (scheme control) -- is never a local.
                  (not (and (eq? (ast-tag fn) 'var) (scope-has? scope (ast-1 fn))))
                  (= (length (ast-2 node)) 2)))
        'not-this-shape
        (let ((producer (car (ast-2 node)))
              (consumer (cadr (ast-2 node))))
          (if (received-in-place? producer consumer st)
              (lower-values-in-place producer consumer scope tail st)
              (lower-values-by-call producer consumer scope tail st))))))

;; /**
;;  * Whether `call-with-values` can run its producer's body and its
;;  * consumer's where the call is (`lower-values-in-place`): both are lambdas
;;  * written there; the producer takes nothing and defines nothing, so that
;;  * its body means there what it means inside it; and neither reads `this`,
;;  * which inside each is that lambda's own receiver.
;;  * @param {list} producer - The first operand's AST.
;;  * @param {list} consumer - The second operand's AST.
;;  * @param {vector} st - Lowering state.
;;  * @returns {boolean}
;;  */
(define (received-in-place? producer consumer st)
  (and (eq? (ast-tag producer) 'lambda)
       (null? (ast-1 producer))
       (not (ast-2 producer))
       (not (body-defines? (ast-4 producer)))
       (eq? (ast-tag consumer) 'lambda)
       ;; The runtime's checks of how many values there are name the
       ;; consumer as the expander names a lambda written as an operand.
       (equal? (ast-3 consumer) "anonymous")
       (not (and (vector-ref st 19)
                 (or (mentions-this? (ast-4 producer))
                     (mentions-this? (ast-4 consumer)))))))

;; /**
;;  * Lowers `call-with-values` with its producer's body and its consumer's
;;  * run where the call is (`received-in-place?`), neither lambda made.
;;  *
;;  * Values the producer's body writes, `(values e ...)`, as many as the
;;  * consumer takes, are the consumer's arguments, bound as a direct
;;  * application binds them, with nothing allocated: `let-values` of values
;;  * written in place is a `let`. Any other producer's result is spread into
;;  * the consumer's parameters, its number checked as applying the consumer
;;  * would check it: one parameter is bound to the value itself
;;  * (`%single-value`), parameters with or without a rest parameter are read
;;  * from the array of the values (`%spread-values`, `%value-at`,
;;  * `%values-from`), and a rest parameter alone is bound to them as a list
;;  * (`%values->list`). These are the runtime's (`runtime-globals` in
;;  * emit.scm), called as JavaScript calls a function, no call sites.
;;  *
;;  * The producer's body is not in tail position, and the consumer's is if
;;  * the call is, so a loop whose looping call is in a consumer -- a
;;  * `let-values` in a named `let` -- calls itself in tail position. A
;;  * continuation captured in the producer, run again, resumes in the
;;  * procedure and spreads the values it is given.
;;  *
;;  * @param {list} producer - The producer's AST.
;;  * @param {list} consumer - The consumer's AST.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the call is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} IR.
;;  */
(define (lower-values-in-place producer consumer scope tail st)
  (let ((params (ast-1 consumer))
        (rest (ast-2 consumer))
        (written (written-values (ast-4 producer) scope)))
    (if (and written (not rest) (= (length written) (length params)))
        (lower-direct-application (list 'app consumer written) scope tail st)
        (let ((produced (lower-node (ast-4 producer) scope #f st))
              (count (length params)))
          (cond
            ((and (= count 1) (not rest))
             (lower-applied consumer (list (runtime-call '%single-value (list produced)))
                            scope tail st))
            ((and (= count 0) rest)
             (lower-applied consumer (list (runtime-call '%values->list (list produced)))
                            scope tail st))
            (else
             (let* ((items (synthesized-name! st))
                    (item (lambda (i)
                            (runtime-call '%value-at (list (list 'local items #f #f) (list 'const i #f)))))
                    (inits (append (map item (iota count))
                                   (if rest
                                       (list (runtime-call '%values-from
                                                           (list (list 'local items #f #f)
                                                                 (list 'const count #f))))
                                       '())))
                    (body (lower-applied consumer inits scope tail st)))
               (list 'let items
                     (runtime-call '%spread-values
                                   (list produced (list 'const count #f) (list 'const (if rest #t #f) #f)))
                     body tail (if (ir-callable? body) #t #f)))))))))

;; /**
;;  * The operands of a producer's body that is `(values e ...)`, or #f. A
;;  * `values` that is not a local is taken to be the primitive, as
;;  * `call-with-values` itself is (`lower-call-with-values`).
;;  * @param {list} body - The producer's body's AST.
;;  * @param {list} scope - The scope the call is in.
;;  * @returns {list|boolean} The operands' ASTs.
;;  */
(define (written-values body scope)
  (and (eq? (ast-tag body) 'app)
       (let ((fn (ast-1 body)))
         (and (memq (ast-tag fn) '(var library-var))
              (eq? (ast-1 fn) 'values)
              (not (and (eq? (ast-tag fn) 'var) (scope-has? scope 'values)))
              (ast-2 body)))))

;; /**
;;  * A call of one of the runtime's procedures the lowering introduces
;;  * (`runtime-globals` in emit.scm).
;;  * @param {symbol} name - The procedure's global name.
;;  * @param {list} operands - Lowered operands.
;;  * @returns {list} IR.
;;  */
(define (runtime-call name operands)
  (list 'call (list 'global name #f #t) operands #f))

;; /**
;;  * Lowers `call-with-values` whose operands are not both lambdas the
;;  * lowering can run in place, as `(apply consumer (%values->list
;;  * (producer)))`: every part is something the compiler already emits, and
;;  * the producer call becomes an ordinary call site, which is what gives a
;;  * capture inside it somewhere to resume.
;;  *
;;  * The producer expression is bound first so the operands are still evaluated
;;  * left to right, matching the interpreter.
;;  *
;;  * The primitive checks that both operands are procedures before it calls
;;  * either, and names the one that is not: "call-with-values: expected
;;  * procedure at argument 2, got number". So does this, for each operand that
;;  * is not a `lambda` written in place, once both are evaluated; the call
;;  * itself would otherwise report an application of what is not a procedure,
;;  * and for a consumer only after the producer had run.
;;  *
;;  * `%apply` and `%values->list` are the primitives, read from the runtime
;;  * rather than the environment (`runtime-globals` in emit.scm): a library sees
;;  * only what it imports, and need not import `apply` to call
;;  * `call-with-values`, nor be stopped by defining an `apply` of its own.
;;  *
;;  * @param {list} producer-node - The producer's AST.
;;  * @param {list} consumer-node - The consumer's AST.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the call is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} IR.
;;  */
(define (lower-values-by-call producer-node consumer-node scope tail st)
  (let* ((producer (lower-node producer-node scope #f st))
         (consumer (lower-node consumer-node scope #f st))
         (nm (synthesized-name! st))
         ;; A consumer that is checked is bound first, so that both
         ;; operands are evaluated before either is checked.
         (nc (and (not (written-lambda? consumer)) (synthesized-name! st)))
         (checks (append (if (written-lambda? producer) '() (list (procedure-check nm 1)))
                         (if nc (list (procedure-check nc 2)) '())))
         (application
          (list 'call (list 'global '%apply #f #t)
                (list (if nc (list 'local nc #f #f) consumer)
                      (runtime-call '%values->list
                                    (list (list 'call (list 'local nm #f #f) '() #f))))
                tail))
         (checked (if (null? checks)
                      application
                      (list 'seq (append checks (list application)) tail #f))))
    ;; Neither `call-with-values`, which would decline the procedure for
    ;; mentioning what it no longer mentions, nor the primitives is
    ;; recorded as a global: the primitives are read from the runtime.
    ;; The producer is whatever the caller was handed, so calling it is
    ;; calling something this pass cannot name.
    (state-calls-unknown! st)
    (list 'let nm producer
          (if nc (list 'let nc consumer checked tail #f) checked)
          tail #f)))

;; /**
;;  * Whether an operand of `call-with-values` is a `lambda` written in place,
;;  * which is a procedure whatever it does: `let-values`, `receive` and
;;  * `define-values` write both, so their calls are checked for nothing.
;;  * @param {list} node - The operand's IR node.
;;  * @returns {boolean}
;;  */
(define (written-lambda? node)
  (eq? (car node) 'lambda))

;; /**
;;  * The check that an operand of `call-with-values` is a procedure, made
;;  * before the producer is called, as the primitive makes it: the operand,
;;  * or the primitive's error, which names it by its position
;;  * (`emit-argument-check!` in emit.scm).
;;  * @param {symbol} name - The local holding the operand.
;;  * @param {integer} position - 1 for the producer, 2 for the consumer.
;;  * @returns {list} IR.
;;  */
(define (procedure-check name position)
  (runtime-call '%call-with-values-argument
                (list (list 'local name #f #f) (list 'const position #f))))

;; /**
;;  * A name this pass invents, distinct from anything the expander produces.
;;  * @param {vector} st - The lowering state.
;;  * @returns {symbol} A fresh name.
;;  */
(define (synthesized-name! st)
  (let ((n (vector-ref st 5)))
    (vector-set! st 5 (+ n 1))
    (string->symbol (string-append "%cwv" (number->string n)))))

;; ---------------------------------------------------------------------------
;; `this`
;; ---------------------------------------------------------------------------
;;
;; `this` is the receiver JavaScript calls a procedure as a method of. The
;; interpreter binds it at each application while a method's call runs, and a
;; procedure made then sees, called after, the receiver it was made under
;; (frames.js). The runtime keeps the receiver of the call running (`thisAt`
;; in src/compiler/runtime.js), so compiled code does the same: a lambda that
;; reads `this`, itself or in a lambda inside it, takes the receiver as it is
;; entered into a local, or, where there is none, the one the lambda around it
;; took; a read of `this` is of that local, and of no receiver at all an
;; unbound variable, as in the interpreter.

;; /**
;;  * Whether a core form reads `this` free anywhere inside it, a lambda inside
;;  * it included, followed by its shape (`subforms` in `driver.scm`), never into
;;  * a lambda's parameters as written. A local is never `this`, which the
;;  * expander renames, so a variable of that name is the receiver.
;;  * @param {list} form - The core form.
;;  * @returns {boolean}
;;  */
(define (mentions-this? form)
  (case (ast-tag form)
    ((var) (eq? (ast-1 form) 'this))
    ((library-set) (mentions-this? (ast-3 form)))
    (else (any mentions-this? (subforms form)))))

;; /**
;;  * A name for the local a lambda holds its receiver in.
;;  * @param {vector} st - Lowering state.
;;  * @returns {symbol}
;;  */
(define (receiver-name! st)
  (let ((n (vector-ref st 5)))
    (vector-set! st 5 (+ n 1))
    (string->symbol (string-append "%this" (number->string n)))))

;; /**
;;  * A lambda's body, with its receiver bound first: the receiver of the
;;  * method call running as it is entered, or else the one the lambda around
;;  * it took (`%this-at`, `R.thisAt`).
;;  * @param {symbol} receiver - The local.
;;  * @param {symbol|boolean} outer - The local of the lambda around it that
;;  *   reads `this`, or #f.
;;  * @param {list} body - The lowered body.
;;  * @returns {list}
;;  */
(define (receiver-binding receiver outer body)
  (list 'let receiver
        (list 'call (list 'global '%this-at #f #t) (if outer (list (list 'local outer #f #f)) '()) #f)
        body #t (if (ir-callable? body) #t #f)))

;; /**
;;  * A read of `this`: the receiver the local holds, or, where there was none,
;;  * an unbound variable's error (`%this-of`, `R.thisOf`).
;;  * @param {symbol} receiver - The local.
;;  * @param {boolean} tail - Whether the read is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list}
;;  */
(define (receiver-read receiver tail st)
  (let ((nm (synthesized-name! st)))
    (list 'let nm (list 'call (list 'global '%this-of #f #t) (list (list 'local receiver #f #f)) #f)
          (list 'local nm tail #f) tail #f)))

;; /**
;;  * Lowers `((lambda (a b) body) x y)` as bindings rather than as a call.
;;  *
;;  * Every `let` reaches the compiler in this shape, because that is what the
;;  * expander expands it to, so a chain of bindings would otherwise be a chain
;;  * of nested procedures -- one per clause of a `let*`. Reducing it is sound
;;  * because the operator is a literal lambda applied exactly here: nothing
;;  * else can call it and nothing can capture it.
;;  *
;;  * The body takes on the *call's* tail position rather than being a procedure
;;  * body of its own, which is the part that has to be right: inlined into a
;;  * caller that wants a value, a call in the body must produce one.
;;  *
;;  * @param {list} node - An `app` AST node.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the application is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list|symbol} IR, or the symbol
;;  *   'not-this-shape if the caller should emit an ordinary call.
;;  */
(define (lower-direct-application node scope tail st)
  (let ((fn (ast-1 node)))
    (if (not (eq? (ast-tag fn) 'lambda))
        'not-this-shape
        ;; A rest parameter would have to be built from the arguments, and a
        ;; mismatched count is an arity error the ordinary path reports.
        (if (ast-2 fn)
            'not-this-shape
            (let ((params (ast-1 fn))
                  (args (ast-2 node)))
              (if (not (= (length params) (length args)))
                  'not-this-shape
                  (lower-applied fn (lower-each args scope st) scope tail st)))))))

;; /**
;;  * Lowers a lambda written in place applied to arguments already lowered:
;;  * each parameter, the rest parameter last, bound to its argument, and the
;;  * body lowered in their scope, where the application is.
;;  * @param {list} fn - The lambda's AST.
;;  * @param {list} inits - The lowered arguments, one for each parameter.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the application is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} IR.
;;  */
(define (lower-applied fn inits scope tail st)
  (let ((params (if (ast-2 fn) (append (ast-1 fn) (list (ast-2 fn))) (ast-1 fn)))
        (inner (make-scope scope)))
    (declare-bindings! inner params inits st)
    (wrap-bindings params inits
                   (if (weak-table-ref arranged-forms fn)
                       (lower-node (ast-4 fn) inner tail st)
                       (lower-body-in (ast-4 fn) inner st tail))
                   tail)))

;; /**
;;  * Declares each parameter, noting the ones bound to a lambda, and those
;;  * bound to a constant the body never assigns (`constant-binding`).
;;  * @param {list} scope - The scope to extend.
;;  * @param {list} params - Renamed parameter names.
;;  * @param {list} inits - Their lowered initializers, in the same order.
;;  * @param {vector} st - The lowering state.
;;  * @returns {unspecified}
;;  */
(define (declare-bindings! scope params inits st)
  (if (null? params)
      #f
      (begin
        (scope-declare! scope (car params) (constant-binding (car params) (car inits) st))
        (declare-bindings! scope (cdr params) (cdr inits) st))))

;; /**
;;  * Wraps a body in one binding per parameter, the first outermost.
;;  * @param {list} params - Renamed parameter names.
;;  * @param {list} inits - Their lowered initializers.
;;  * @param {list} body - The lowered body.
;;  * @param {boolean} tail - Whether the whole form is in tail position.
;;  * @returns {list} An IR node.
;;  */
(define (wrap-bindings params inits body tail)
  (if (null? params)
      body
      (let ((inner (wrap-bindings (cdr params) (cdr inits) body tail)))
        (list 'let (car params) (car inits) inner tail
              (if (ir-callable? inner) #t #f)))))

;; /**
;;  * Lowers an ordinary application, whose callee is evaluated like any other
;;  * expression.
;;  * @param {list} node - An `app` AST node.
;;  * @param {list} scope - The enclosing lexical scope.
;;  * @param {boolean} tail - Whether the application is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} An IR node.
;;  */
(define (lower-ordinary-application node scope tail st)
  (let* ((fn (lower-node (ast-1 node) scope #f st))
         (args (lower-each (ast-2 node) scope st)))
    (if (named-let-operator? fn)
        (lower-named-let-call fn args tail (core-span node) st)
        (begin
          (if (ir-callable? fn)
              (if (eq? (car fn) 'local) (state-called-local! st (ast-1 fn)) #f)
              (state-calls-unknown! st))
          (if tail #f (state-suspends! st))
          (let* ((loop (loop-kind fn args tail st))
                 (outer (and (not loop) (enclosing-loop fn args tail st)))
                 (call (list 'call fn args tail (if outer 'outer loop) (core-span node))))
            (if outer (vector-set! st 16 (cons (cons call outer) (vector-ref st 16))))
            (if (eq? loop 'local)
                (vector-set! st 10 (cons call (vector-ref st 10)))
                #f)
            call)))))

;; /**
;;  * Whether a lowered callee is a named `let`'s operator: a one-lambda
;;  * `letrec` whose body is just its own name.
;;  * @param {list} fn - A lowered callee.
;;  * @returns {boolean}
;;  */
(define (named-let-operator? fn)
  (and (eq? (car fn) 'letrec)
       (null? (cdr (cadr fn)))
       (eq? (car (cadddr fn)) 'local)
       (eq? (cadr (cadddr fn)) (car (cadr fn)))))

;; /**
;;  * Lowers a named `let`'s application with the call moved inside the group:
;;  * `((letrec ((loop L)) loop) a b)` becomes `(letrec ((loop L)) (loop a b))`.
;;  *
;;  * The expander expands a named `let` to the first shape, where the call is
;;  * outside the group and the group can only be a procedure. In the second the
;;  * group's body is the call that enters the loop, which is the shape
;;  * `inline-loop?` recognises. The two mean the same thing: the arguments were
;;  * lowered outside the group and renaming keeps its name out of them, and the
;;  * closure is still made before they are evaluated.
;;  *
;;  * @param {list} fn - The lowered `letrec` operator.
;;  * @param {list} args - The lowered arguments.
;;  * @param {boolean} tail - Whether the application is in tail position.
;;  * @param {object|boolean} span - The application's source span, or #f.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} A `letrec` IR node.
;;  */
(define (lower-named-let-call fn args tail span st)
  (let* ((names (cadr fn))
         (inits (caddr fn))
         (call (list 'call (cadddr fn) args tail #f span))
         (deferred (assq fn (vector-ref st 17))))
    (state-called-local! st (car names))
    (if tail #f (state-suspends! st))
    (let ((inline (inline-loop? names inits call tail st)))
      (if deferred
          (begin
            (vector-set! st 17 (remove (lambda (entry) (eq? entry deferred)) (vector-ref st 17)))
            (settle-enclosing-jumps! st (cdr deferred) inline)))
      (list 'letrec names inits call tail #f inline))))

;; /**
;;  * Declares each of a lambda's parameters as a plain binding.
;;  * @param {list} scope - The scope to extend.
;;  * @param {list} names - Renamed parameter names.
;;  * @returns {unspecified}
;;  */
(define (declare-all! scope names)
  (if (null? names)
      #f
      (begin (scope-declare! scope (car names) #f)
             (declare-all! scope (cdr names)))))

;; /**
;;  * Declares each name as bound to a lambda this pass lowered.
;;  * @param {list} scope - The scope to extend.
;;  * @param {list} names - Renamed names.
;;  * @returns {unspecified}
;;  */
(define (declare-all-callable! scope names)
  (if (null? names)
      #f
      (begin (scope-declare! scope (car names) #t)
             (declare-all-callable! scope (cdr names)))))

;; /**
;;  * @param {list} lst - A non-empty list.
;;  * @returns {*} Its last element.
;;  */
(define (last-of lst)
  (if (null? (cdr lst)) (car lst) (last-of (cdr lst))))

;; /**
;;  * Lowers every node in a list, none of them in tail position.
;;  * @param {list} nodes - Analyzed nodes.
;;  * @param {list} scope - Enclosing scope.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} IR nodes.
;;  */
(define (lower-each nodes scope st)
  ;; A loop, first to last -- the order the lowering numbers what it makes in,
  ;; which `map` does not promise on every Scheme the compiler runs on -- since
  ;; a call may have as many operands as a program gives it.
  (let loop ((nodes nodes) (lowered '()))
    (if (null? nodes)
        (reverse lowered)
        (loop (cdr nodes) (cons (lower-node (car nodes) scope #f st) lowered)))))

;; /**
;;  * Lowers a `letrec` group's initializers, each knowing the name it is bound
;;  * to so that a tail call to that name inside it can loop.
;;  * @param {list} names - The group's names.
;;  * @param {list} inits - Their initializers, all lambdas.
;;  * @param {list} scope - The group's scope.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} IR nodes.
;;  */
(define (lower-letrec-inits names inits scope st)
  (if (null? inits)
      '()
      (begin
        (state-pending-self! st 'local (car names))
        (let ((head (lower-node (car inits) scope #f st)))
          (cons head (lower-letrec-inits (cdr names) (cdr inits) scope st))))))

;; /**
;;  * Lowers a sequence, marking only its last expression as tail.
;;  * @param {list} nodes - Analyzed nodes.
;;  * @param {list} scope - Enclosing scope.
;;  * @param {boolean} tail - Whether the sequence is in tail position.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} IR nodes.
;;  */
(define (lower-sequence nodes scope tail st)
  ;; A loop, first to last, as `lower-each` is, since a body may be as long as
  ;; a program writes it.
  (let loop ((nodes nodes) (lowered '()))
    (if (null? nodes)
        (reverse lowered)
        (let ((last? (null? (cdr nodes))))
          (loop (cdr nodes) (cons (lower-node (car nodes) scope (if last? tail #f) st) lowered))))))

;; /**
;;  * Lowers a procedure body, which is in tail position by definition.
;;  * @param {list} node - The body node.
;;  * @param {list} scope - The procedure's scope.
;;  * @param {vector} st - Lowering state.
;;  * @returns {list} An IR node.
;;  */
(define (lower-body node scope st)
  (lower-body-in node scope st #t))

;; /**
;;  * Lowers a body in a caller-supplied tail position.
;;  *
;;  * A real procedure body is in tail position by definition; a body being
;;  * inlined into its caller is in whatever position the caller was.
;;  *
;;  * Its definitions are first given names of their own where another body of
;;  * the procedure's defined the same name (`definition-renames!`), and those
;;  * that can be are bound as `letrec` groups or by `let` (`arranged-body`).
;;  * The others are declared before the body is lowered, or a forward
;;  * reference to one would be mistaken for a global; one naming a procedure is
;;  * a callee this pass can name, so calling it is not calling an unknown.
;;  *
;;  * @param {list} node - The body node.
;;  * @param {list} scope - The scope to lower in.
;;  * @param {vector} st - Lowering state.
;;  * @param {boolean} tail - Whether the body is in tail position.
;;  * @returns {list} An IR node.
;;  */
(define (lower-body-in node scope st tail)
  ;; Most bodies define nothing, and are lowered as they are.
  (if (body-defines? node)
      (lower-definitions-body node scope st tail)
      (lower-node node scope tail st)))

;; /**
;;  * Whether a body defines anything: a `define` among its forms, those of a
;;  * `seq` it is made of included.
;;  * @param {list} node - The body's core form.
;;  * @returns {boolean}
;;  */
(define (body-defines? node)
  (case (ast-tag node)
    ((define) #t)
    ((seq) (any body-defines? (ast-1 node)))
    (else #f)))

;; /**
;;  * Lowers a body that defines something (`lower-body-in`): its definitions
;;  * renamed where another body of the procedure defined the same name,
;;  * arranged as `letrec` groups and `let`s where they can be (`arranged-body`),
;;  * and the rest declared in the scope.
;;  * @param {list} node - The body's core form.
;;  * @param {list} scope - The scope the body is in.
;;  * @param {vector} st - Lowering state.
;;  * @param {boolean} tail - Whether the body is in tail position.
;;  * @returns {list} An IR node.
;;  */
(define (lower-definitions-body node scope st tail)
  (let* ((written (body-forms node))
         (renames (definition-renames! st written))
         (forms (if (null? renames)
                    written
                    (map (lambda (form) (rename-locals form renames)) written)))
         (fixed (fixable-definitions forms (vector-ref st 13)))
         (constant (constant-definitions forms (vector-ref st 13))))
    (let-values (((body definitions)
                  (if (and (null? fixed) (null? constant))
                      (values (if (null? renames) node (body-of-forms forms))
                              (filter (lambda (form) (eq? (ast-tag form) 'define)) forms))
                      (arranged-body forms fixed constant))))
      (for-each (lambda (form)
                  (scope-declare! scope (ast-1 form) (eq? (ast-tag (ast-2 form)) 'lambda)))
                definitions)
      (lower-node body scope tail st))))

;; ---------------------------------------------------------------------------
;; A body's definitions
;; ---------------------------------------------------------------------------
;;
;; A body's internal definitions are R7RS's `letrec*` (5.3.2): each name is
;; bound across the whole body, and each value is computed and assigned in
;; turn. Lowered as written, each is a variable assigned where its definition
;; is, boxed if a nested procedure refers to it (`defined-and-captured` in
;; lift.scm): a loop written `(define (loop i) ...)` is then a closure in a box,
;; called through the box, where the same loop written as a named `let` is
;; placed inline in its procedure (`inline-loop?`).
;;
;; "Fixing Letrec" is the cure. Waddell, Sarkar and Dybvig's (Higher-Order and
;; Symbolic Computation 18(3-4), 2005) binds a `letrec`'s lambdas together;
;; Ghuloum and Dybvig's "Fixing Letrec (reloaded)" (Scheme Workshop 2009)
;; partitions the bindings into strongly connected components, which is what is
;; done here, for lambdas only.
;; A definition whose value is a lambda and whose name is never assigned can be
;; bound before it is reached, since making a closure has no effect anything
;; could observe. Such definitions are bound as `letrec` groups, one for each
;; strongly connected component of the graph of which of them refers to which,
;; each group bound no later than the first of the body's other forms that
;; refers to it, directly or through another group, and after the groups it
;; refers to. A `letrec` group is what the rest of the compiler already makes
;; fast: its names are boxed only where a sibling refers to them, a reference
;; to itself costs nothing, and a single loop that the body enters by a tail
;; call is placed inline.
;;
;; A definition whose value is a literal and whose name is never assigned is
;; bound by `let`, around the rest of the body, where nothing before it refers
;; to its name: a reference to it is then the literal (`constant-binding`), and
;; a procedure that refers to it captures nothing. Its value cannot capture a
;; continuation, and a continuation captured before it, run again, binds the
;; name to the same literal again, which nothing can tell from the assignment
;; a definition would make. Waddell, Sarkar and Dybvig bind such "simple"
;; bindings by `let` too; their simple values are more than literals, but which
;; calls cannot capture a continuation is not known here.
;;
;; The other definitions -- a value of any other kind, a name assigned
;; somewhere or defined twice in the body -- stay definitions, in their order,
;; between the groups.
;;
;; An internal definition keeps the name it was written with: the expander
;; binds it unrenamed. Two bodies of a procedure that define the same name
;; would then name two bindings alike in its code, which names a local by its
;; symbol, so a body defining a name another has defined renames its own
;; (`definition-renames!`). A name found anywhere in a body may still be
;; another binding of the same name, nested; every question about it is
;; answered as if it were the body's: a name assigned anywhere is not moved,
;; and a mention anywhere counts. That errs only toward binding a group sooner,
;; or not as a group at all.

;; /**
;;  * A body's forms, in order, those of a `seq` inside it -- a macro that
;;  * expands to definitions leaves them in a `begin` of their own -- spliced
;;  * in where it was.
;;  * @param {list} node - The body's core form.
;;  * @returns {list} Core forms.
;;  */
(define (body-forms node)
  (if (eq? (ast-tag node) 'seq)
      (append-map body-forms (ast-1 node))
      (list node)))

;; /**
;;  * The core form of a body of these forms.
;;  * @param {list} forms - Core forms, in order.
;;  * @returns {list} A core form.
;;  */
(define (body-of-forms forms)
  (if (and (pair? forms) (null? (cdr forms)))
      (car forms)
      (list 'seq forms)))

;; /**
;;  * The names a body's definitions define, in order, once for each.
;;  * @param {list} forms - The body's forms (`body-forms`).
;;  * @returns {list} Symbols.
;;  */
(define (defined-names forms)
  (filter-map (lambda (form) (and (eq? (ast-tag form) 'define) (ast-1 form))) forms))

;; /**
;;  * The new names of a body's definitions that define a name another body of
;;  * the procedure defined first, as (name . new); a name defined first here is
;;  * claimed for this body, and kept. A new name is the old with `_$0` and a
;;  * number after it: the expander's renaming appends `_$` and a number, which
;;  * never begins with 0 (`rename` in src/core/scheme/expander.scm), so no
;;  * local can have it already, and it reads as the old one does wherever a
;;  * name is shown (`written-name` in emit.scm). A new name is assigned where
;;  * the old one is, for all the procedure says.
;;  * @param {vector} st - Lowering state.
;;  * @param {list} forms - The body's forms.
;;  * @returns {list} The renames.
;;  */
(define (definition-renames! st forms)
  ;; In order, so that the numbers given are the same on any Scheme.
  (let loop ((names (delete-duplicates (defined-names forms) eq?)) (renames '()))
    (cond ((null? names) (reverse renames))
          ((memq (car names) (vector-ref st 18))
           (let* ((n (vector-ref st 5))
                  (new (string->symbol (string-append (symbol->string (car names))
                                                      "_$0" (number->string n)))))
             (vector-set! st 5 (+ n 1))
             (if (memq (car names) (vector-ref st 13))
                 (vector-set! st 13 (cons new (vector-ref st 13))))
             (loop (cdr names) (cons (cons (car names) new) renames))))
          (else
           (vector-set! st 18 (cons (car names) (vector-ref st 18)))
           (loop (cdr names) renames)))))

;; /**
;;  * A core form with the locals named in `renames` renamed, wherever a
;;  * reference, an assignment or a definition names one, except in a body
;;  * that defines that name again, which binds it anew. A form rebuilt has
;;  * the span of the one it was made from (`core-span`).
;;  * @param {list} form - A core form.
;;  * @param {list} renames - (name . new) for each local renamed.
;;  * @returns {list} The core form.
;;  */
(define (rename-locals form renames)
  (define (renamed name) (cond ((assq name renames) => cdr) (else name)))
  (define (each forms) (map (lambda (form) (rename-locals form renames)) forms))
  (define (in-body body)
    (let* ((defined (defined-names (body-forms body)))
           (kept (remove (lambda (entry) (memq (car entry) defined)) renames)))
      (if (null? kept) body (rename-locals body kept))))
  (define (rebuilt new)
    (let ((span (core-span form)))
      (if span (js-set! new "source" span))
      new))
  (case (ast-tag form)
    ((var) (if (assq (ast-1 form) renames) (rebuilt (list 'var (renamed (ast-1 form)))) form))
    ((set define) (rebuilt (list (ast-tag form) (renamed (ast-1 form)) (rename-locals (ast-2 form) renames))))
    ((library-set) (rebuilt (list 'library-set (ast-1 form) (ast-2 form) (rename-locals (ast-3 form) renames))))
    ((if) (rebuilt (cons 'if (each (cdr form)))))
    ((seq) (rebuilt (list 'seq (each (ast-1 form)))))
    ;; A region's `call/cc` (escape.scm) is one still, renamed.
    ((app) (rebuilt-region form (rebuilt (list 'app (rename-locals (ast-1 form) renames) (each (ast-2 form))))))
    ;; (lambda params rest name body original-params original-rest)
    ((lambda) (rebuilt (cons* 'lambda (ast-1 form) (ast-2 form) (ast-3 form) (in-body (ast-4 form))
                              (list-tail form 5))))
    ;; (letrec names inits body original-names)
    ((letrec) (rebuilt (cons* 'letrec (ast-1 form) (each (ast-2 form)) (in-body (ast-3 form))
                              (list-tail form 4))))
    (else form)))

;; /**
;;  * Whether a body's form is a definition the body defines once, of a name
;;  * never assigned, with a value of the given kind; none, if the body ends in
;;  * a definition, which would leave a binding nothing to hold.
;;  * @param {list} forms - The body's forms.
;;  * @param {list} assigned - The names the procedure assigns anywhere.
;;  * @param {symbol} kind - The tag of the value's core form.
;;  * @returns {list} The `define` forms.
;;  */
(define (single-definitions forms assigned kind)
  (if (or (null? forms) (eq? (ast-tag (last forms)) 'define))
      '()
      (let ((names (defined-names forms)))
        (filter (lambda (form)
                  (and (eq? (ast-tag form) 'define)
                       (eq? (ast-tag (ast-2 form)) kind)
                       (not (memq (ast-1 form) assigned))
                       (= (count (lambda (name) (eq? name (ast-1 form))) names) 1)))
                forms))))

;; /**
;;  * The definitions of a body that can be bound as `letrec` groups: each whose
;;  * value is a lambda (`single-definitions`).
;;  * @param {list} forms - The body's forms.
;;  * @param {list} assigned - The names the procedure assigns anywhere.
;;  * @returns {list} The `define` forms.
;;  */
(define (fixable-definitions forms assigned)
  (single-definitions forms assigned 'lambda))

;; /**
;;  * The definitions of a body that can be bound by `let`, if nothing before
;;  * them refers to them: each whose value is a literal (`single-definitions`).
;;  * @param {list} forms - The body's forms.
;;  * @param {list} assigned - The names the procedure assigns anywhere.
;;  * @returns {list} The `define` forms.
;;  */
(define (constant-definitions forms assigned)
  (single-definitions forms assigned 'lit))

;; /**
;;  * The `letrec` groups and `let` lambdas `arranged-body` made, which the
;;  * lowering of a `letrec` or of a lambda applied in place knows not to treat
;;  * as a body of its own again (`lower-body-in`): its definitions were renamed
;;  * and declared already.
;;  */
(define arranged-forms (make-weak-table))

;; /**
;;  * A body with its fixable definitions (`fixable-definitions`) bound as
;;  * `letrec` groups -- one for each strongly connected component of the graph
;;  * of which refers to which, each placed just before the first of the body's
;;  * other forms that needs it, after the groups it needs, and those no form
;;  * before the last needs around the last, or, if more than one of them is
;;  * needed by none of the others, those the last does not need around all --
;;  * and each of its constant definitions
;;  * (`constant-definitions`) that nothing before it refers to bound by `let`
;;  * around the forms after it.
;;  * @param {list} forms - The body's forms.
;;  * @param {list} fixed - Its fixable definitions.
;;  * @param {list} constant - Its constant definitions.
;;  * @returns {list} Two values: the body's core form, and the definitions
;;  *   left in it.
;;  */
(define (arranged-body forms fixed constant)
  (let* ((names (map ast-1 fixed))
         (constant-names (map ast-1 constant))
         ;; Each form but the last with the names of both kinds it mentions,
         ;; found in one walk of it. The last follows every definition, so
         ;; what it mentions decides nothing about a literal's `let`, and it
         ;; is walked only to order the groups bound around it (below).
         ;; A lone procedure's definition, with no literals among them, is not
         ;; walked either: nothing it could mention decides anything.
         (last-form (last forms))
         (walked (if (or (pair? constant) (and (pair? fixed) (pair? (cdr fixed))))
                     (drop-right forms 1)
                     (remove (lambda (form) (memq form fixed)) (drop-right forms 1))))
         (mentions (let ((all (append names constant-names)))
                     (map (lambda (form) (cons form (mentioned-among all form))) walked)))
         (mentioned (lambda (among form)
                      (cond ((assq form mentions)
                             => (lambda (entry) (filter (lambda (name) (memq name among)) (cdr entry))))
                            (else '()))))
         (definition-of (lambda (name) (find (lambda (def) (eq? (ast-1 def) name)) fixed)))
         (needs (map (lambda (def) (cons def (map definition-of (mentioned names def)))) fixed))
         ;; Each group's definitions in the body's order, every group after
         ;; those it needs.
         (groups (map (lambda (component) (filter (lambda (def) (memq def component)) fixed))
                      (strongly-connected-components fixed (lambda (def) (cdr (assq def needs))))))
         (group-of (lambda (def) (find (lambda (group) (memq def group)) groups)))
         ;; Each group with the groups it needs, directly or through another,
         ;; itself among them.
         (reach (fold (lambda (group reach)
                        (let ((needed (append-map (lambda (def)
                                                    (append-map (lambda (other)
                                                                  (if (memq other group)
                                                                      '()
                                                                      (cdr (assq (group-of other) reach))))
                                                                (cdr (assq def needs))))
                                                  group)))
                          (cons (cons group (cons group (delete-duplicates needed eq?))) reach)))
                      '() groups))
         ;; The groups needed by a form that mentions these of `names`.
         (needed-by (lambda (mentioned-names)
                      (let ((needed (append-map (lambda (name) (cdr (assq (group-of (definition-of name)) reach)))
                                                mentioned-names)))
                        (filter (lambda (group) (memq group needed)) groups))))
         ;; The constant definitions' names each group refers to.
         (group-mentions (map (lambda (group)
                                (cons group (append-map (lambda (def) (mentioned constant-names def)) group)))
                              groups))
         ;; The body's other forms before the last, each with the groups it
         ;; needs and the constant definitions' names it refers to.
         (before (filter-map (lambda (form)
                               (and (not (memq form fixed))
                                    (not (eq? form last-form))
                                    (list form
                                          (needed-by (mentioned names form))
                                          (mentioned constant-names form))))
                             forms))
         ;; The groups no form before the last needs, and those of them no
         ;; other of them needs. With one such, the last form is not walked:
         ;; all of them are bound around it in the order they need each
         ;; other, that one innermost, so that a loop the form enters is the
         ;; group directly around it (`inline-loop?`). With more, the groups
         ;; it needs are bound around it and the others around everything.
         (later (let ((needed-before (append-map cadr before)))
                  (remove (lambda (group) (memq group needed-before)) groups)))
         (later-roots (filter (lambda (group)
                                (not (any (lambda (other)
                                            (and (not (eq? other group))
                                                 (memq group (cdr (assq other reach)))))
                                          later)))
                              later))
         (last-needs (if (<= (length later-roots) 1)
                         later
                         (filter (lambda (group) (memq group later))
                                 (needed-by (mentioned-among names last-form)))))
         (unneeded (remove (lambda (group) (memq group last-needs)) later))
         (rest (append before (list (list last-form last-needs '()))))
         (mentions-of (lambda (groups) (append-map (lambda (group) (cdr (assq group group-mentions))) groups)))
         (left '()))
    (define (grouped group body)
      (let ((form (list 'letrec (map ast-1 group) (map ast-2 group) body (map ast-1 group))))
        (weak-table-set! arranged-forms form #t)
        form))
    (define (let-bound def body)
      (let ((operator (list 'lambda (list (ast-1 def)) #f "let" body (list (ast-1 def)) #f)))
        (weak-table-set! arranged-forms operator #t)
        (list 'app operator (list (ast-2 def)))))
    ;; The forms from here on, given the groups bound already and the constant
    ;; definitions' names referred to already.
    (define (placed rest bound seen)
      (if (null? rest)
          '()
          (let* ((form (car (car rest)))
                 (wanted (remove (lambda (group) (memq group bound)) (cadr (car rest))))
                 (seen (append (caddr (car rest)) (mentions-of wanted) seen))
                 (after (lambda () (placed (cdr rest) (append wanted bound) seen)))
                 (here (cond ((and (memq form constant) (not (memq (ast-1 form) seen)))
                              (list (let-bound form (body-of-forms (after)))))
                             (else
                              (if (eq? (ast-tag form) 'define) (set! left (cons form left)))
                              (cons form (after))))))
            (if (null? wanted)
                here
                (list (fold-right grouped (body-of-forms here) wanted))))))
    (let ((body (fold-right grouped (body-of-forms (placed rest unneeded (mentions-of unneeded))) unneeded)))
      (values body (reverse left)))))

;; /**
;;  * Those of some names that a core form mentions -- refers to or assigns --
;;  * anywhere in it, nested procedures included.
;;  * @param {list} names - The names.
;;  * @param {list} form - A core form.
;;  * @returns {list} The names mentioned.
;;  */
(define (mentioned-among names form)
  (define (noted name found)
    (if (and (memq name names) (not (memq name found))) (cons name found) found))
  (define (walk form found)
    (case (ast-tag form)
      ((var) (noted (ast-1 form) found))
      ((set) (walk (ast-2 form) (noted (ast-1 form) found)))
      ((define) (walk (ast-2 form) found))
      ((library-set) (walk (ast-3 form) found))
      ((if) (walk-all (cdr form) found))
      ((seq) (walk-all (ast-1 form) found))
      ((app) (walk-all (ast-2 form) (walk (ast-1 form) found)))
      ((lambda) (walk (ast-4 form) found))
      ((letrec) (walk (ast-3 form) (walk-all (ast-2 form) found)))
      (else found)))
  (define (walk-all forms found)
    (if (null? forms) found (walk-all (cdr forms) (walk (car forms) found))))
  (walk form '()))

;; /**
;;  * The strongly connected components of a graph, each a list of its nodes,
;;  * every component after those it reaches: Tarjan's algorithm ("Depth-first
;;  * search and linear graph algorithms", SIAM J. Comput. 1(2), 1972), which
;;  * finishes a component only once every component it reaches is finished.
;;  * The nodes are visited in the order given, so components that do not
;;  * reach each other keep that order.
;;  * @param {list} nodes - The nodes, compared with `eq?`.
;;  * @param {procedure} successors - A node's successors, a list of nodes.
;;  * @returns {list} The components.
;;  */
(define (strongly-connected-components nodes successors)
  ;; Each visited node's (number . lowest number reachable on the stack).
  (define marks '())
  (define stack '())
  (define finished '())
  (define (visit! node)
    (let ((mark (cons (length marks) (length marks))))
      (set! marks (cons (cons node mark) marks))
      (set! stack (cons node stack))
      (for-each (lambda (next)
                  (let ((seen (assq next marks)))
                    (cond ((not seen)
                           (visit! next)
                           (set-cdr! mark (min (cdr mark) (cddr (assq next marks)))))
                          ((memq next stack)
                           (set-cdr! mark (min (cdr mark) (cadr seen)))))))
                (successors node))
      (when (= (car mark) (cdr mark))
        (let pop ((component '()))
          (let ((top (car stack)))
            (set! stack (cdr stack))
            (if (eq? top node)
                (set! finished (cons (cons top component) finished))
                (pop (cons top component))))))))
  (for-each (lambda (node) (unless (assq node marks) (visit! node))) nodes)
  (reverse finished))


;; /**
;;  * A global's name as the code it names it in has it: a library's binding
;;  * known by a key of its own, by the binding's name.
;;  * @param {list} library-globals - (key name . env) for each library's
;;  *   binding.
;;  * @param {symbol} global - The global.
;;  * @returns {symbol}
;;  */
(define (global-written-name library-globals global)
  (let ((entry (assq global library-globals)))
    (if entry (cadr entry) global)))


;; /**
;;  * Lowers a lambda to IR, reporting what it references.
;;  *
;;  * Lowering failure and safety are kept apart, because they are different
;;  * questions. A form the compiler cannot express is a failure, reported as a
;;  * reason. A form it can express but should not compile is a judgement the
;;  * caller makes, and needs more than this one lambda to make.
;;  *
;;  * @param {list} node - An analyzed lambda node.
;;  * @returns {lowered-lambda|lowering-failure}
;;  */
(define (lower-lambda node)
  (let ((st (make-state)))
    (vector-set! st 13 (assigned-names node '()))
    (vector-set! st 19 (mentions-this? node))
    ;; A top-level procedure is bound to the global its definition names, for
    ;; as long as nobody redefines it -- which the emitter checks at run time.
    (if (string? (ast-3 node))
        (state-pending-self! st 'global (string->symbol (ast-3 node)))
        #f)
    (lower-top-lambda node st)))

;; /**
;;  * The body of `lower-lambda`, once the state is set up.
;;  * @param {list} node - An analyzed lambda node.
;;  * @param {vector} st - A fresh lowering state.
;;  * @returns {lowered-lambda|lowering-failure} As for `lower-lambda`.
;;  */
(define (lower-top-lambda node st)
  (call/cc
    (lambda (abort)
      (vector-set! st 4 abort)
      (let ((ir (lower-node node (make-scope '()) #f st)))
        (confirm-local-loops! st)
        ;; A local that was both called and assigned is not the lambda we
        ;; lowered, so the call does not reach a callee this pass can name.
        (make-lowered-lambda ir (reverse (state-globals st)) (vector-ref st 12)
                             (if (state-calls-unknown? st)
                                 #t
                                 (any-assigned? (vector-ref st 2) (vector-ref st 3)))
                             (state-captures? st))))))

;; /**
;;  * Whether any called local is also assigned.
;;  * @param {list} called - Locals that were called.
;;  * @param {list} assigned - Locals that are assigned.
;;  * @returns {boolean} True if the two lists intersect.
;;  */
(define (any-assigned? called assigned)
  (if (null? called)
      #f
      (if (memq (car called) assigned)
          #t
          (any-assigned? (cdr called) assigned))))


;;; ==========================================================================
;;; src/compiler/lift.scm, but for its record types
;;; ==========================================================================

;;; lift.scm -- deciding which nested procedures to emit once, at top level.
;;;
;;; ## The problem
;;;
;;; A procedure is emitted twice -- a fast form and a resumable one -- and each
;;; of those used to emit both forms of every procedure nested inside it. So a
;;; lambda at nesting depth d appeared about 4^d times. Measured, that was 4.2x
;;; per level: `earley.scm:make-parser` reached 3.6 MB of generated source, and
;;; `map`, `for-each`, `vector-map` and `string-map` together were a third of the
;;; compiled standard library's bundle.
;;;
;;; ## The fix
;;;
;;; Each nested procedure is emitted once, at the top level of the generated
;;; unit, as a factory taking its free variables:
;;;
;;;     function $mk$fn0(a, b) {
;;;       function $fn0(x) { ... uses a, b, and $fn0 for recursion ... }
;;;       function $fn0$r($pc, $f, $r) { ... }
;;;       $fn0.$resume = $fn0$r;
;;;       return $fn0;
;;;     }
;;;
;;; and created with `$t5 = $mk$fn0(a, b)`. Every form of every parent
;;; shares that one emission, so code size is linear in the program rather than
;;; exponential in its nesting. Variable *references* do not change, which is
;;; what makes this cheap: the inner function closes over the factory's
;;; parameters, and those have the names the body already used.
;;;
;;; ## Why free variables can be passed by value
;;;
;;; A free variable that is never assigned cannot be observed to differ from a
;;; copy, so passing it is safe. One that *is* assigned is held in a
;;; one-element array, so what gets passed is the array, and every reader still
;;; shares one binding.
;;;
;;; ## `letrec`, which is the whole difficulty
;;;
;;; A `letrec`-bound lambda refers to names its group is still defining, so
;;; they cannot be passed by value when it is created -- they have no value yet.
;;;
;;; Self-reference needs nothing: the factory declares the name and assigns the
;;; procedure to it before returning, so the recursive call resolves lexically
;;; inside the factory. That is the common case and the hot one.
;;;
;;; Mutual reference does need indirection, so a name referenced by one of its
;;; *siblings* is boxed. The boxes exist before any initializer runs and are
;;; passed to each factory, so the group can refer to itself in any order. Only
;;; such names pay for it: in `map`, `loop` reads `any-null?`, `all-cars` and
;;; `all-cdrs`, so those three are boxed while `loop` itself is not.


;; /**
;;  * A nested lambda's free variables, which become its factory's parameters.
;;  * @param {lift-plan} plan - The plan.
;;  * @param {list} lam - A nested lambda IR node.
;;  * @returns {list} The names.
;;  */
(define (plan-free-of plan lam)
  (cond ((assq lam (plan-free plan)) => cdr) (else '())))

;; /**
;;  * The group names a `letrec` initializer binds inside its own factory.
;;  * @param {lift-plan} plan - The plan.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} Its own name, or '().
;;  */
(define (plan-self-of plan lam)
  (cond ((assq lam (plan-self plan)) => cdr) (else '())))

;; /**
;;  * Whether a local is held in a box.
;;  * @param {lift-plan} plan - The plan.
;;  * @param {symbol} name - A renamed local.
;;  * @returns {boolean}
;;  */
(define (boxed? plan name) (memq name (plan-boxed plan)))

;; ---------------------------------------------------------------------------
;; Walking the IR
;; ---------------------------------------------------------------------------
;;
;; Every walk here goes through `ir-children`, so none can disagree with
;; another about order. Order matters: a factory lists its parameters in the
;; order its free variables are first seen, and both forms of its parent pass
;; them in that order.

;; /**
;;  * The IR nodes directly inside a node, in the order they are evaluated.
;;  * @param {list} node - An IR node.
;;  * @returns {list} Its children.
;;  */
(define (ir-children node)
  (case (car node)
    ((if) (list (cadr node) (caddr node) (cadddr node)))
    ((seq) (cadr node))
    ((lambda) (list (lambda-body node)))
    ((let) (list (caddr node) (cadddr node)))
    ((letrec) (append (caddr node) (list (cadddr node))))
    ((set) (list (cadddr node)))
    ((define) (list (caddr node)))
    ((call) (cons (cadr node) (caddr node)))
    ((capture escape) (list (cadr node)))
    (else '())))

(define (lambda-params lam) (cadr lam))
(define (lambda-rest lam) (caddr lam))
(define (lambda-name lam) (cadddr lam))
(define (lambda-body lam) (car (cddddr lam)))

;; /**
;;  * The names a lambda binds on entry: its parameters and rest parameter.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} The names.
;;  */
(define (lambda-bound lam)
  (if (lambda-rest lam)
      (cons (lambda-rest lam) (lambda-params lam))
      (lambda-params lam)))

;; /**
;;  * Every node in a subtree satisfying a predicate, parents before children.
;;  * @param {procedure} keep? - The predicate.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The nodes.
;;  */
(define (ir-find keep? node)
  (let ((below (append-map (lambda (child) (ir-find keep? child)) (ir-children node))))
    (if (keep? node) (cons node below) below)))

;; /**
;;  * The lambdas directly inside a subtree: found, but not searched inside,
;;  * since what they contain belongs to them.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The lambda nodes.
;;  */
(define (outermost-lambdas node)
  (if (eq? (car node) 'lambda)
      (list node)
      (append-map outermost-lambdas (ir-children node))))

(define (tagged? tag) (lambda (node) (eq? (car node) tag)))

;; /**
;;  * Whether a subtree reads or assigns a local, nested lambdas included.
;;  * Names are unique after the expander's renaming, so any mention is a
;;  * mention of that one binding.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} name - A renamed local.
;;  * @returns {boolean}
;;  */
(define (mentions? node name)
  (case (car node)
    ((local) (eq? (cadr node) name))
    ((set) (or (and (caddr node) (eq? (cadr node) name))
               (mentions? (cadddr node) name)))
    (else (any (lambda (child) (mentions? child name)) (ir-children node)))))

;; ---------------------------------------------------------------------------
;; Free variables
;; ---------------------------------------------------------------------------

;; /**
;;  * The locals a lambda reads or assigns without binding, in the order first
;;  * seen.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} Its free variables.
;;  */
(define (free-variables lam)
  (reverse (free-in (lambda-body lam) (lambda-bound lam) '())))

;; /**
;;  * Adds a subtree's free variables to those found so far.
;;  *
;;  * Every internal definition in a body is in scope throughout it, not only
;;  * after itself -- that is what lets two internal procedures call each other
;;  * -- so a sequence binds all its definitions before scanning any of its
;;  * expressions. Binding them in order instead once reported a self-recursive
;;  * internal definition as free in its own procedure, and left the caller
;;  * passing a variable it never declared.
;;  *
;;  * @param {list} node - An IR node.
;;  * @param {list} bound - Names bound by enclosing forms.
;;  * @param {list} found - Free variables so far, most recent first.
;;  * @returns {list} The free variables, most recent first.
;;  */
(define (free-in node bound found)
  (define (scan-all nodes bound found)
    (fold (lambda (n acc) (free-in n bound acc)) found nodes))
  (define (note name)
    (if (or (memq name bound) (memq name found)) found (cons name found)))
  (case (car node)
    ((local) (note (cadr node)))
    ((set) (free-in (cadddr node) bound (if (caddr node) (note (cadr node)) found)))
    ((lambda) (free-in (lambda-body node) (append (lambda-bound node) bound) found))
    ((let) (free-in (cadddr node) (cons (cadr node) bound)
                    (free-in (caddr node) bound found)))
    ((letrec) (let ((inner (append (cadr node) bound)))
                (scan-all (ir-children node) inner found)))
    ((seq) (let ((inner (append (sequence-definitions (cadr node)) bound)))
             (scan-all (cadr node) inner found)))
    (else (scan-all (ir-children node) bound found))))

;; /**
;;  * The names a sequence's definitions bind: its own, and those of a sequence
;;  * nested in it. A macro used in a body that expands to definitions leaves
;;  * them in a `begin` of their own, a sequence inside the body's, and they
;;  * are the body's; taken as free in it, a procedure made inside another was
;;  * passed them from a parent that had no such variables.
;;  * @param {list} nodes - The sequence's IR nodes.
;;  * @returns {list} The names.
;;  */
(define (sequence-definitions nodes)
  (append-map (lambda (node)
                (case (car node)
                  ((define) (list (cadr node)))
                  ((seq) (sequence-definitions (cadr node)))
                  (else '())))
              nodes))

;; ---------------------------------------------------------------------------
;; The plan
;; ---------------------------------------------------------------------------

;; /**
;;  * Plans lifting for a lowered procedure.
;;  *
;;  * Which nested procedures to lift, what each is passed, and which locals
;;  * must be shared rather than copied are one question asked three ways, so
;;  * every reason a local is boxed is decided here.
;;  *
;;  * @param {list} ir - The unit's top-level lambda IR node.
;;  * @returns {lift-plan} The plan.
;;  */
(define (plan-lifting ir)
  (let* ((groups (ir-find (tagged? 'letrec) ir))
         (boxed (delete-duplicates (append (assigned-locals ir)
                                           (sibling-references groups)
                                           (defined-and-captured ir))
                                   eq?))
         (self (self-bindings groups boxed)))
    (make-lift-plan (factory-parameters ir self) boxed self)))

;; /**
;;  * The locals assigned by `set!` anywhere in a unit.
;;  *
;;  * A spilled frame copies each local's value, while Scheme shares the
;;  * binding: an assignment made after a continuation is captured is seen when
;;  * that continuation is invoked again, and by every closure over the
;;  * variable. Copying is right for temporaries, which are always written before
;;  * they are read, and wrong for a variable the program can name.
;;  *
;;  * @param {list} ir - An IR node.
;;  * @returns {list} The names.
;;  */
(define (assigned-locals ir)
  (map cadr (filter caddr (ir-find (tagged? 'set) ir))))

;; /**
;;  * The `letrec` names one of their siblings refers to. The sibling is
;;  * created before the name has a value, so it has to be handed a box.
;;  * @param {list} groups - Every `letrec` node in the unit.
;;  * @returns {list} The names.
;;  */
(define (sibling-references groups)
  (append-map
    (lambda (group)
      (let ((names (cadr group)) (inits (caddr group)))
        (filter (lambda (name)
                  (any (lambda (own init) (and (not (eq? own name)) (mentions? init name)))
                       names inits))
                names)))
    groups))

;; /**
;;  * The internal definitions a nested procedure refers to.
;;  *
;;  * An internal definition has the difficulty a `letrec` group has: its name
;;  * takes its value when the definition runs, so a procedure created earlier
;;  * in the same body that refers to it would capture nothing. The procedures a
;;  * body defines, never assigned, reach here as `letrec` groups instead
;;  * (`arranged-body` in ir.scm); what is left as a definition is a value that is
;;  * not a lambda, or a name assigned somewhere, which a procedure among those
;;  * groups may refer to before the definition runs.
;;  *
;;  * A loop placed inside the procedure that enters it is no procedure: its
;;  * parameters are the procedure's locals and its body the procedure's code
;;  * (`letrec-placed?` in emit.scm), so what it refers to is referred to as by
;;  * the procedure itself, and needs no box for it; a procedure created inside
;;  * it still does. Boxed, a vector `benchmarks/r7rs/src/array1.scm`'s
;;  * `create-x` defines and fills in a `do` loop was read from its box on
;;  * each iteration, which cost a write to the vector inline 1.08 times the
;;  * loop's time on V8 (`benchmarks/results/vector-writes-2026-11-29/`).
;;  *
;;  * @param {list} ir - The unit's top-level lambda.
;;  * @returns {list} The names.
;;  */
(define (defined-and-captured ir)
  (let* ((loops (append-map (lambda (group) (if (letrec-placed? group) (caddr group) '()))
                            (ir-find (tagged? 'letrec) ir)))
         (nested (remove (lambda (lam) (memq lam loops))
                         (ir-find (tagged? 'lambda) (lambda-body ir)))))
    (filter (lambda (name) (any (lambda (lam) (mentions? lam name)) nested))
            (map cadr (ir-find (tagged? 'define) ir)))))

;; /**
;;  * The name each `letrec` initializer may bind inside its own factory rather
;;  * than receive: its own, when that is not boxed. A boxed name is shared
;;  * through its box, so the factory has to be handed the box instead.
;;  * @param {list} groups - Every `letrec` node in the unit.
;;  * @param {list} boxed - Every boxed name.
;;  * @returns {list} Alist from initializer to a list of names.
;;  */
(define (self-bindings groups boxed)
  (append-map
    (lambda (group)
      (filter-pairs (lambda (name init)
                      (and (eq? (car init) 'lambda) (not (memq name boxed))))
                    (cadr group) (caddr group)))
    groups))

;; /**
;;  * `(init . (name))` for each name and initializer that satisfy a predicate.
;;  * @param {procedure} keep? - Takes a name and its initializer.
;;  * @param {list} names - Names.
;;  * @param {list} inits - Their initializers.
;;  * @returns {list} The alist.
;;  */
(define (filter-pairs keep? names inits)
  (cond ((null? names) '())
        ((keep? (car names) (car inits))
         (cons (cons (car inits) (list (car names)))
               (filter-pairs keep? (cdr names) (cdr inits))))
        (else (filter-pairs keep? (cdr names) (cdr inits)))))

;; /**
;;  * Every nested lambda's factory parameters: its free variables, less the
;;  * name it binds itself.
;;  * @param {list} lam - A lambda IR node.
;;  * @param {list} self - The self-binding alist.
;;  * @returns {list} Alist from lambda node to parameter names.
;;  */
(define (factory-parameters lam self)
  (append-map
    (lambda (nested)
      (let ((own (cond ((assq nested self) => cdr) (else '()))))
        (cons (cons nested (remove (lambda (v) (memq v own)) (free-variables nested)))
              (factory-parameters nested self))))
    (outermost-lambdas (lambda-body lam))))

;;; ==========================================================================
;;; src/compiler/inline.scm, but for its record types
;;; ==========================================================================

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

;;; ==========================================================================
;;; src/compiler/liveness.scm, but for its record types
;;; ==========================================================================

;;; liveness.scm -- which locals are live where a suspended frame will resume.
;;;
;;; When a continuation is captured beneath a compiled procedure, the procedure
;;; saves its locals into a frame and its resumable form restores them later.
;;; Saving every local at every suspension point is quadratic -- a procedure
;;; with n locals and n call sites writes n^2 names -- and measured, frame
;;; literals were once 57% of all generated code in the benchmark corpus. A
;;; frame only needs what can still be read after it resumes, and this works
;;; that out per block of the resumable form, with ordinary backward liveness.
;;;
;;; It runs over the twin's statements rather than over the IR because what a
;;; frame must save includes values the IR has no name for: in
;;; `(list (one) (capturer))` the result of `(one)` sits in a temporary while
;;; `(capturer)` runs, and is live across it. The statements are data
;;; (`emit.scm`), with every local an expression reads marked as a symbol, so
;;; reads and writes are read off them directly.
;;;
;;; Getting it wrong one way loses a value on resume; the other way saves a
;;; name unnecessarily. A guarded jump -- the statements a tail call to the
;;; procedure's own global runs when the global still holds it, then a jump to
;;; its head -- is a path of its own: what it assigns is dead above it only on
;;; that path, and what it reads is live, and the path past it joins the
;;; other. Counted as reads, its assignments made the copies a loop's jump
;;; takes of its arguments live at every call before it.

;; ---------------------------------------------------------------------------
;; Sets of locals, as bits
;; ---------------------------------------------------------------------------

;; Each set is an exact integer with a bit for each local in it (SRFI 151), so
;; that a union, or what is left once a local is written, is one operation
;; whatever the sets' sizes. As lists, those were most of the analysis: a large
;; procedure has hundreds of locals live across its call sites, and a list's
;; union tests each member of one set against the whole of the other.


;; /**
;;  * A local's bit, numbering it if it has none yet.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @param {symbol} local - The local.
;;  * @returns {integer} Its bit's index.
;;  */
(define (local-bit numbering local)
  (or (weak-table-ref (numbering-bits numbering) local)
      (let ((k (numbering-count numbering)))
        (weak-table-set! (numbering-bits numbering) local k)
        (set-numbering-count! numbering (+ k 1))
        (set-numbering-locals! numbering (cons local (numbering-locals numbering)))
        k)))

;; /**
;;  * The set of some locals.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @param {list} locals - The locals, possibly with repeats.
;;  * @returns {integer} The set.
;;  */
(define (set-of numbering locals)
  (fold (lambda (local set) (bitwise-ior set (arithmetic-shift 1 (local-bit numbering local))))
        0 locals))


;; /**
;;  * A statement's transfer.
;;  * @param {list} st - The statement.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @returns {transfer}
;;  */
(define (statement-transfer st numbering)
  (let ((def (statement-def st)))
    (make-transfer (if def (bitwise-not (arithmetic-shift 1 (local-bit numbering def))) -1)
                   (set-of numbering (statement-reads st))
                   (statement-spill st)
                   (and (eq? (car st) 'guarded)
                        (reverse (map (lambda (inner) (statement-transfer inner numbering)) (caddr st))))
                   (and (eq? (car st) 'guarded) (pair? (caddr st))
                        (let ((last (list-ref (caddr st) (- (length (caddr st)) 1))))
                          (case (car last)
                            ((goto) (cadr last))
                            ((return tail) 'ends)
                            (else #f)))))))

;; ---------------------------------------------------------------------------
;; The analysis
;; ---------------------------------------------------------------------------


;; /**
;;  * The locals live on entry to each block of a resumable form.
;;  *
;;  * Every symbol a statement names is followed, not only the frame's slots: a
;;  * nested procedure's statements also name its factory's parameters, which
;;  * are never written here, so they are live everywhere and harmless, and the
;;  * caller asks only about the slots when it builds each frame (`live-among`).
;;  *
;;  * @param {list} blocks - Each block's statements, in block order; a block's
;;  *   position is the `$pc` that selects it.
;;  * @returns {liveness} What is live on entry to each block.
;;  */
(define (live-in blocks)
  (let* ((numbering (make-numbering (make-weak-table) 0 '()))
         ;; Each block's transfers, last statement first, for going backwards.
         (code (list->vector
                 (map (lambda (stmts)
                        (reverse (map (lambda (st) (statement-transfer st numbering)) stmts)))
                      blocks)))
         (n (vector-length code))
         (successors (list->vector
                       (map (lambda (stmts i)
                              (filter (lambda (s) (< s n)) (block-successors stmts i)))
                            blocks (iota n))))
         (live (make-vector n 0)))
    ;; Standard backward dataflow. Each set only grows, so one that has not
    ;; changed is at its fixed point, and visiting the blocks last-first makes
    ;; one pass nearly always enough, because the twin mostly jumps forward.
    (let sweep ()
      (let ((changed
             (fold (lambda (i changed)
                     (let ((entry (block-entry (vector-ref code i)
                                               (fold (lambda (s set) (bitwise-ior (vector-ref live s) set))
                                                     0 (vector-ref successors i))
                                               live)))
                       (if (= entry (vector-ref live i))
                           changed
                           (begin (vector-set! live i entry) #t))))
                   #f
                   (reverse (iota n)))))
        (if changed (sweep) (make-liveness numbering live))))))

;; /**
;;  * The locals live on entry to a block, given those live on its exit.
;;  * @param {list} transfers - The block's transfers, last statement first.
;;  * @param {integer} exit - Locals live on exit.
;;  * @param {vector} live - Live-in sets so far, for what a spill reads.
;;  * @returns {integer} Locals live on entry.
;;  */
(define (block-entry transfers exit live)
  (fold (lambda (transfer current)
          (if (transfer-inner transfer)
              (let ((jump (transfer-jump transfer)))
                (bitwise-ior current
                             (transfer-reads transfer)
                             (block-entry (transfer-inner transfer)
                                          (cond ((eq? jump 'ends) 0)
                                                (jump (vector-ref live jump))
                                                (else current))
                                          live)))
              (bitwise-ior (bitwise-and current (transfer-keeps transfer))
                           (transfer-reads transfer)
                           (let ((n (transfer-spill transfer))) (if n (vector-ref live n) 0)))))
        exit
        transfers))

;; /**
;;  * Those of some locals that are live on entry to a block, in their order.
;;  * @param {liveness} liveness - The analysis.
;;  * @param {integer} block - The block.
;;  * @param {list} locals - The locals asked about.
;;  * @returns {list} The live ones.
;;  */
(define (live-among liveness block locals)
  (members (numbered-locals (liveness-numbering liveness) locals)
           (vector-ref (liveness-live liveness) block)))

;; /**
;;  * Some locals with their bits, for asking of many sets which of those
;;  * locals each holds (`members`): each local's bit is looked up once, not
;;  * once for every set, which for a frame at each of a procedure's call sites
;;  * was a lookup for every pair of a call site and a local.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @param {list} locals - The locals.
;;  * @returns {list} Pairs (local . bit), in the locals' order, of those
;;  *   numbered: a local never numbered is in no set.
;;  */
(define (numbered-locals numbering locals)
  (filter-map (lambda (local)
                (let ((bit (weak-table-ref (numbering-bits numbering) local)))
                  (and bit (cons local bit))))
              locals))

;; /**
;;  * Those of some numbered locals that a set holds, in their order.
;;  * @param {list} numbered - Pairs (local . bit), from `numbered-locals`.
;;  * @param {integer} set - The set.
;;  * @returns {list} The locals.
;;  */
(define (members numbered set)
  (filter-map (lambda (entry) (and (bit-set? (cdr entry) set) (car entry))) numbered))

;; /**
;;  * Every local live on entry to a block, in the order they were numbered.
;;  * @param {liveness} liveness - The analysis.
;;  * @param {integer} block - The block.
;;  * @returns {list} The live locals.
;;  */
(define (live-locals liveness block)
  (live-among liveness block (reverse (numbering-locals (liveness-numbering liveness)))))

;; /**
;;  * The local a statement certainly writes: the target of an assignment that
;;  * is a local on its own. A write through a box reads the box.
;;  * @param {list} st - A statement.
;;  * @returns {symbol|boolean} The local, or #f.
;;  */
(define (statement-def st)
  (and (eq? (car st) 'assign)
       (let ((target (cadr st)))
         (and (null? (cdr target)) (symbol? (car target)) (car target)))))

;; /**
;;  * The locals a statement reads.
;;  * @param {list} st - A statement.
;;  * @returns {list} The locals, possibly with repeats.
;;  */
(define (statement-reads st)
  (case (car st)
    ((assign) (append (if (statement-def st) '() (expr-locals (cadr st)))
                      (expr-locals (caddr st))))
    ((eval return raw) (expr-locals (cadr st)))
    ((branch switch-branch) (expr-locals (cadr st)))
    ((spill) (if (cadr st) (expr-locals (cadr st)) '()))
    ;; Its own statements are a path of their own (`statement-transfer`).
    ((guarded) (expr-locals (cadr st)))
    ((tail) (append (expr-locals (cadr st)) (append-map expr-locals (caddr st))))
    (else '())))

;; /**
;;  * The block a statement spills a frame for, whose live-in set it reads:
;;  * the frame is the only way those values reach the code after a capture.
;;  * @param {list} st - A statement.
;;  * @returns {integer|boolean} The resume block, or #f.
;;  */
(define (statement-spill st)
  (and (eq? (car st) 'spill) (caddr st)))

;; /**
;;  * The blocks control goes on to from a block's end: where its last
;;  * statement jumps, none if it returns -- a tail call returns whichever way
;;  * it is made -- and otherwise the next block, which it falls through to. A
;;  * guarded jump inside the block goes where it goes on its own path
;;  * (`statement-transfer`), not from the block's end.
;;  * @param {list} stmts - The block's statements.
;;  * @param {integer} index - The block's own number.
;;  * @returns {list} Successor block numbers.
;;  */
(define (block-successors stmts index)
  (let ((last (and (pair? stmts) (list-ref stmts (- (length stmts) 1)))))
    (case (and last (car last))
      ((goto) (list (cadr last)))
      ((branch) (delete-duplicates (list (caddr last) (cadddr last)) eqv?))
      ((switch-branch) (delete-duplicates (cons (cadddr last) (map cdr (caddr last))) eqv?))
      ((return tail) '())
      (else (list (+ index 1))))))

;; ---------------------------------------------------------------------------
;; What the fast form's frames save
;; ---------------------------------------------------------------------------
;;
;; The fast form decides for itself what each of its frames saves, without the
;; resumable form, so that the resumable form need not be generated before the
;; procedure runs: the tier makes it only when one of the procedure's frames is
;; first resumed (`late-twin` in emit.scm), and generating it was half of what
;; compiling cost. A frame saved where the procedure suspends holds what is
;; live just after the call it suspended at, but the value that call returns,
;; which the resumable form takes from the resume: the code after the call is
;; the same in both forms, so what it reads is the same.
;;
;; The fast form's statements are structured, not blocks: a JavaScript `if`
;; with its arms, a `guarded` statement's conditional ones, and the loops and
;; labelled blocks a `break` or `continue` leaves, each open and close a
;; statement of its own in the list they are in (emit.scm). So the analysis
;; follows the structure backwards: an `if` joins what its arms need, a
;; `break` needs what is live after the block or loop it leaves, a `continue`
;; what is live at its loop's head, which is found by going round the loop
;; until nothing more is live there. A statement inside a `guarded` one kills
;; only on its own path, which joins the path past it.

;; /**
;;  * The statements of a list with each loop and labelled block made one
;;  * statement holding its own: `(loop label body)` and `(block label body)`,
;;  * and so within the arms of an `if` and a `guarded` statement.
;;  * @param {list} statements - Statements, with open and close statements.
;;  * @returns {list} The statements, nested.
;;  */
(define (nested-statements statements)
  (let-values (((nested rest) (nest-until-close statements)))
    (if (pair? rest) (error "liveness: a close with nothing open" rest))
    nested))

;; /**
;;  * Nested statements up to the close of what is open, and the statements
;;  * after that close.
;;  * @param {list} statements - Statements.
;;  * @returns {list} Two values: the nested statements, and the rest, which
;;  *   begins after the close, or is '() at the end of the list.
;;  */
(define (nest-until-close statements)
  (let walk ((sts statements) (out '()))
    (if (null? sts)
        (values (reverse out) '())
        (let ((st (car sts)))
          (case (car st)
            ((close) (values (reverse out) (cons st (cdr sts))))
            ((open-loop open-block)
             (let-values (((body rest) (nest-until-close (cdr sts))))
               (if (null? rest) (error "liveness: a loop or block never closed" (cadr st)))
               (walk (cdr rest)
                     (cons (list (if (eq? (car st) 'open-loop) 'loop 'block) (cadr st) body) out))))
            ((if) (walk (cdr sts) (cons (list 'if (cadr st) (nested-statements (caddr st))
                                              (nested-statements (cadddr st)))
                                        out)))
            ((switch)
             (walk (cdr sts)
                   (cons (list 'switch (cadr st)
                               (map (lambda (c) (cons (car c) (nested-statements (cdr c)))) (caddr st))
                               (nested-statements (cadddr st)))
                         out)))
            ((guarded) (walk (cdr sts) (cons (list 'guarded (cadr st) (nested-statements (caddr st))) out)))
            (else (walk (cdr sts) (cons st out))))))))

;; /**
;;  * What each suspension point of a fast form saves.
;;  * @param {list} statements - The fast form's statements, as it emitted
;;  *   them, its suspension points `(suspend result site resumed)`.
;;  * @param {boolean} loops? - Whether its body is a loop of its own, `$loop`,
;;  *   which a tail call to itself continues.
;;  * @param {list} slots - The locals a frame can hold, in their order.
;;  * @param {list} aliases - Pairs (symbol . local): a symbol an expression
;;  *   names that reads the local, as the rest parameter made a list where it
;;  *   is first used is named (`rest-list` in emit.scm).
;;  * @returns {list} Pairs (site . locals), the locals among `slots` live
;;  *   just after the site but for the value it resumes with, in their order.
;;  */
(define (fast-frames statements loops? slots aliases)
  (let* ((numbering (make-numbering (make-weak-table) 0 '()))
         ;; What each site saves, by its number, or #f for a number not met.
         (sites (make-vector (+ (last-site statements) 1) #f))
         (reads (lambda (expr)
                  (set-of numbering (map (lambda (s) (cond ((assq s aliases) => cdr) (else s)))
                                         (expr-locals expr)))))
         (body (nested-statements statements)))
    (define (bit local) (arithmetic-shift 1 (local-bit numbering local)))
    ;; What is live before statements, given what is live after them and the
    ;; loops and blocks around them, each (label leave . head), `head` #f for
    ;; a block.
    (define (before statements after around)
      (fold (lambda (st live) (transfer st live around)) after (reverse statements)))
    (define (transfer st live around)
      (case (car st)
        ((assign)
         (let ((target (cadr st)))
           (if (and (null? (cdr target)) (symbol? (car target)))
               (bitwise-ior (bitwise-and live (bitwise-not (bit (car target)))) (reads (caddr st)))
               (bitwise-ior live (reads target) (reads (caddr st))))))
        ((eval raw) (bitwise-ior live (reads (cadr st))))
        ((return) (reads (cadr st)))
        ;; Without a closure: written as a fold over `(lambda (arg set) ...)`,
        ;; Kawa 3.1.1, compiling the compiler as the benchmark `sjscompiler`,
        ;; inlines the closure into `before`'s and emits bytecode the JVM
        ;; rejects.
        ((tail) (apply bitwise-ior (reads (cadr st)) (map reads (caddr st))))
        ((break) (cadr (label-of (cadr st) around)))
        ((continue) (cddr (label-of (cadr st) around)))
        ((if) (bitwise-ior (reads (cadr st))
                           (before (caddr st) live around)
                           (before (cadddr st) live around)))
        ((switch)
         (let loop ((cases (caddr st))
                    (acc (bitwise-ior (reads (cadr st)) (before (cadddr st) live around))))
           (if (null? cases)
               acc
               (loop (cdr cases) (bitwise-ior acc (before (cdar cases) live around))))))
        ((guarded) (bitwise-ior (reads (cadr st)) live (before (caddr st) live around)))
        ((block) (before (caddr st) live (cons (cons* (cadr st) live #f) around)))
        ((loop) (loop-head-of st live around))
        ((suspend)
         (let* ((resumed (cadddr st))
                (frame (if resumed (bitwise-and live (bitwise-not (bit resumed))) live))
                (site (caddr st)))
           (vector-set! sites site (bitwise-ior frame (or (vector-ref sites site) 0)))
           (if (cadr st) (bitwise-ior live (reads (cadr st))) frame)))
        (else live)))
    ;; What is live at a loop's head: what its body needs, going round again
    ;; at its end and at each `continue`, found by going round until it grows
    ;; no more. Every set only grows, so it ends.
    (define (loop-head label statements after around start)
      (let round ((head start))
        (let ((next (before statements head (cons (cons* label after head) around))))
          (if (= next head) head (round next)))))
    ;; A loop statement's head. A loop inside another is met again at each
    ;; round of the outer one: given what it was given last time, it answers
    ;; as it did, and given more, it starts from its last head, which what is
    ;; live there can only have grown past. Gone round afresh each time, a
    ;; loop nested n deep would be gone round 2^n times or more.
    (define (loop-head-of st after around)
      (let* ((given (cons after (map cdr around)))
             (last (weak-table-ref heads st)))
        (if (and last (equal? (car last) given))
            (cdr last)
            (let ((head (loop-head (cadr st) (caddr st) after around (if last (cdr last) 0))))
              (weak-table-set! heads st (cons given head))
              head))))
    (define heads (make-weak-table))
    (define (label-of label around)
      (or (assoc label around) (error "liveness: a jump to no loop or block around it" label)))
    (if loops?
        (loop-head "$loop" body 0 '() 0)
        (before body 0 '()))
    (let ((numbered (numbered-locals numbering slots)))
      (filter-map (lambda (site)
                    (let ((set (vector-ref sites site)))
                      (and set (cons site (members numbered set)))))
                  (iota (vector-length sites))))))

;; /**
;;  * The highest number of a suspension point among statements, in the arms
;;  * of an `if` and a `guarded` statement too; 0 if there is none.
;;  * @param {list} statements - Statements.
;;  * @returns {integer}
;;  */
(define (last-site statements)
  (fold (lambda (st n)
          (case (car st)
            ((suspend) (max n (caddr st)))
            ((if) (max n (last-site (caddr st)) (last-site (cadddr st))))
            ((switch)
             (fold (lambda (c m) (max m (last-site (cdr c))))
                   (max n (last-site (cadddr st)))
                   (caddr st)))
            ((guarded) (max n (last-site (caddr st))))
            (else n)))
        0
        statements))

;;; ==========================================================================
;;; src/compiler/scopes.scm, but for its record types
;;; ==========================================================================

;;; scopes.scm -- where each variable of the Scheme is in the generated code,
;;; for a debugger.
;;;
;;; A source map's `scopes` and `ranges` (ECMA-426's scopes proposal, which
;;; sourcemap.scm writes) give a debugger two trees. One is the scopes of the source: each
;;; procedure's, each `let`'s and `letrec`'s, and the file's, with the
;;; variables each binds by the names the source gives them. The other is the
;;; ranges of the generated code: for each stretch of it, the scope it is, and
;;; for each of that scope's variables the JavaScript that reads it there -- a
;;; local by the name the emitter gave it, one a procedure assigns and a
;;; closure captures through its box, a global through its cell -- or nothing,
;;; where the code cannot reach it. A debugger paused in compiled code then
;;; shows the frame's variables as Scheme names them, each scope as the source
;;; nests them, and none of the compiler's temporaries. DevTools' Scope pane
;;; does in a browser run with its `DevToolsSourceMapScopesInSourcesPanel`
;;; feature on, and otherwise shows the generated names, which `local-name`
;;; in emit.scm keeps readable.
;;;
;;; The source's scopes are made from a unit's IR before its code is
;;; generated (`original-scopes`), each node that binds a variable noted with
;;; its scope. The emitter notes the scope each statement it emits is in
;;; (`form-scope` in emit.scm) and wraps each function and factory it renders
;;; in the scopes it is (`ranged-items`); `render-items` makes the ranges from
;;; them as it writes the lines, a line at a time, so a range is whole lines
;;; but for a function's, which begins at its head's `function`. That is
;;; exact enough: the emitter writes each statement on a line of its own.
;;; DevTools names a frame by the scope at its function's start, and a
;;; factory's statement that makes the function begins before it.
;;;
;;; A macro's expansion is not a scope of its own. DevTools could show one as
;;; a procedure inlined at its use, but steps over source-mapped JavaScript by
;;; its mappings alone, so it would step through the template's code on a
;;; step over the use; an expansion's code is placed at its use instead
;;; (`with-use-span` in expander.scm).

;; ---------------------------------------------------------------------------
;; The source's scopes
;; ---------------------------------------------------------------------------


;; /**
;;  * A scope with nothing in it yet.
;;  * @returns {original-scope}
;;  */
(define (make-original-scope kind name start end parent)
  (%make-original-scope kind name start end parent '() '() '()))

;; /**
;;  * Whether a scope is a procedure's, which a debugger shows as a frame.
;;  * @param {original-scope} s - The scope.
;;  * @returns {boolean}
;;  */
(define (original-scope-stack-frame? s) (string=? (original-scope-kind s) "function"))


;; /**
;;  * The scopes of a unit's Scheme: the file's, whose variables are the
;;  * globals the unit reads, and inside it the procedure's and the scopes
;;  * within that.
;;  * @param {list} lam - The unit's lambda IR node.
;;  * @param {list} globals - The globals it reads, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's own binding.
;;  * @returns {original-scopes}
;;  */
(define (original-scopes lam globals library-globals)
  (let* ((span (node-span lam))
         (root (make-original-scope "global" #f '(0 . 0) (span-end span) #f))
         (table (make-weak-table)))
    (procedure-scope! lam root table)
    (finish-scope! root)
    ;; The globals the lowering introduces are the runtime's, which the
    ;; source never names (`runtime-globals` in emit.scm).
    (let ((read (remove (lambda (g) (assq g runtime-globals)) globals)))
      (set-original-scope-locals! root read)
      (set-original-scope-variables! root (map (lambda (g) (global-shown g library-globals)) read)))
    (make-original-scopes (and span (span-file span)) root table)))

;; /**
;;  * A global's name as the source writes it: a library's own binding by its
;;  * name in the library, any other by its own.
;;  * @param {symbol} g - The global, as the lowering keys it.
;;  * @param {list} library-globals - As for `original-scopes`.
;;  * @returns {string}
;;  */
(define (global-shown g library-globals)
  (let ((library (assq g library-globals)))
    (symbol->string (if library (cadr library) g))))

;; /**
;;  * Where a span begins, (line . column) from zero, or the file's start if
;;  * there is no span.
;;  * @param {object|boolean} span - A source span, or #f.
;;  * @returns {pair}
;;  */
(define (span-start span)
  (if span (cons (- (js-ref span "line") 1) (- (js-ref span "column") 1)) '(0 . 0)))

;; /**
;;  * Where a span ends, (line . column) from zero: where it begins, if the
;;  * span does not say.
;;  * @param {object|boolean} span - A source span, or #f.
;;  * @returns {pair}
;;  */
(define (span-end span)
  (if (and span (not (js-undefined? (js-ref span "endLine"))))
      (cons (- (js-ref span "endLine") 1) (- (js-ref span "endColumn") 1))
      (span-start span)))

;; /**
;;  * A new scope in another, noted as the scope of the node that makes it, if
;;  * one does.
;;  * @param {string} kind - Its kind.
;;  * @param {string|boolean} name - Its name, or #f.
;;  * @param {object|boolean} span - The span of the form that makes it.
;;  * @param {original-scope} parent - The scope it is in.
;;  * @param {weak-table} table - The unit's scopes by node.
;;  * @param {list|boolean} node - The IR node that makes it, or #f.
;;  * @returns {original-scope}
;;  */
(define (new-scope! kind name span parent table node)
  (let ((s (make-original-scope kind name (span-start span) (span-end span) parent)))
    (set-original-scope-children! parent (cons s (original-scope-children parent)))
    (if node (weak-table-set! table node s))
    s))

;; /**
;;  * Notes a local as a variable of a scope, unless the system made it.
;;  * @param {original-scope} scope - The scope.
;;  * @param {symbol} local - The renamed local.
;;  * @returns {unspecified}
;;  */
(define (add-local! scope local)
  (if (not (system-name? local))
      (set-original-scope-locals! scope (cons local (original-scope-locals scope)))))

;; /**
;;  * Whether a local is one the system made, not the source: its name begins
;;  * with `%`, as the lowering's own locals' do (`%cwv0`, `%this0`).
;;  * @param {symbol} local - The local.
;;  * @returns {boolean}
;;  */
(define (system-name? local)
  (char=? (string-ref (symbol->string local) 0) #\%))

;; /**
;;  * Puts a scope's children and variables in order, and names its variables
;;  * as the source writes them, and its children's.
;;  * @param {original-scope} scope - The scope.
;;  * @returns {unspecified}
;;  */
(define (finish-scope! scope)
  (let ((locals (reverse (original-scope-locals scope))))
    (set-original-scope-locals! scope locals)
    (set-original-scope-variables! scope (map (lambda (local) (written-name (symbol->string local))) locals))
    (set-original-scope-children! scope (reverse (original-scope-children scope)))
    (for-each finish-scope! (original-scope-children scope))))

;; /**
;;  * Makes the scopes inside an IR node, in a scope.
;;  * @param {list} node - The node.
;;  * @param {original-scope} scope - The scope it is in.
;;  * @param {weak-table} table - The unit's scopes by node.
;;  * @returns {unspecified}
;;  */
(define (scopes-within! node scope table)
  (case (car node)
    ((lambda) (procedure-scope! node scope table))
    ((let) (let-scope! node scope table))
    ((letrec) (letrec-scope! node scope table))
    ;; An internal definition binds a variable of the body it is in.
    ((define) (add-local! scope (cadr node)) (scopes-within! (caddr node) scope table))
    (else (for-each (lambda (child) (scopes-within! child scope table)) (ir-children node)))))

;; /**
;;  * Makes a procedure's scope, its parameters its first variables.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {original-scope} parent - The scope it is in.
;;  * @param {weak-table} table - The unit's scopes by node.
;;  * @param {symbol} [variable] - The variable it is the value of, which
;;  *   names it if its definition does not.
;;  * @returns {unspecified}
;;  */
(define (procedure-scope! lam parent table . variable)
  (let ((scope (new-scope! "function" (shown-procedure-name lam variable) (node-span lam) parent table lam)))
    (for-each (lambda (p) (add-local! scope p)) (parameters-in-order lam))
    (scopes-within! (lambda-body lam) scope table)))

;; /**
;;  * A procedure's name: the one its definition gives it, or else that of the
;;  * variable a `let` or `letrec` binds to it, as JavaScript names a function
;;  * by the variable it initializes; or #f. The expander names only a
;;  * definition's lambda, and any other `anonymous`.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {list} variable - The variable it is bound to, in a list, or '().
;;  * @returns {string|boolean}
;;  */
(define (shown-procedure-name lam variable)
  (let ((name (lambda-name lam)))
    (cond ((and (string? name) (not (string=? name "anonymous"))) name)
          ((pair? variable) (written-name (symbol->string (car variable))))
          (else #f))))

;; /**
;;  * Makes the scopes inside a variable's initial value: a procedure's, named
;;  * for the variable, if the value is a lambda.
;;  * @param {list} init - The value's IR node.
;;  * @param {symbol} variable - The variable.
;;  * @param {original-scope} scope - The scope the value is in.
;;  * @param {weak-table} table - The unit's scopes by node.
;;  * @returns {unspecified}
;;  */
(define (value-scopes! init variable scope table)
  (if (eq? (car init) 'lambda)
      (procedure-scope! init scope table variable)
      (scopes-within! init scope table)))

;; /**
;;  * The `let` nodes one `let` of the source was lowered to: a node, and each
;;  * `let` with no span of its own that is the body of the one before -- a
;;  * `let` of several variables lowers to one node a variable, the outermost
;;  * given its span (`wrap-bindings` in ir.scm).
;;  * @param {list} node - A `let` IR node.
;;  * @returns {list} The nodes, outermost first.
;;  */
(define (let-group node)
  (cons node
        (let more ((body (cadddr node)))
          (if (and (eq? (car body) 'let) (not (node-span body)))
              (cons body (more (cadddr body)))
              '()))))

;; /**
;;  * Makes a `let`'s block: one for the variables of its group (`let-group`),
;;  * whose initial values are outside it, as they are evaluated before any is
;;  * bound. A group binding only names the system made makes none.
;;  * @param {list} node - A `let` IR node.
;;  * @param {original-scope} scope - The scope it is in.
;;  * @param {weak-table} table - The unit's scopes by node.
;;  * @returns {unspecified}
;;  */
(define (let-scope! node scope table)
  (let ((group (let-group node)))
    (for-each (lambda (n) (value-scopes! (caddr n) (cadr n) scope table)) group)
    (let ((block (if (every system-name? (map cadr group))
                     scope
                     (new-scope! "block" #f (node-span node) scope table #f))))
      (if (not (eq? block scope))
          (for-each (lambda (n) (weak-table-set! table n block)) group))
      (for-each (lambda (n) (add-local! block (cadr n))) group)
      (scopes-within! (cadddr (last group)) block table))))

;; /**
;;  * Makes a `letrec`'s block, its procedures' scopes inside it -- but a loop
;;  * the emitter places inside the procedure around it binds no variable
;;  * there, its name never one, and its procedure's scope is in the scope
;;  * around it.
;;  * @param {list} node - A `letrec` IR node.
;;  * @param {original-scope} scope - The scope it is in.
;;  * @param {weak-table} table - The unit's scopes by node.
;;  * @returns {unspecified}
;;  */
(define (letrec-scope! node scope table)
  (if (or (letrec-placed? node) (letrec-lifted? node))
      (begin (for-each (lambda (name lam) (procedure-scope! lam scope table name)) (cadr node) (caddr node))
             (scopes-within! (cadddr node) scope table))
      (let ((block (new-scope! "block" #f (node-span node) scope table node)))
        (for-each (lambda (name) (add-local! block name)) (cadr node))
        (for-each (lambda (name init) (value-scopes! init name block table)) (cadr node) (caddr node))
        (scopes-within! (cadddr node) block table))))

;; /**
;;  * The scope an IR node makes, or #f.
;;  * @param {original-scopes|boolean} scopes - The unit's, or #f.
;;  * @param {list} node - The node.
;;  * @returns {original-scope|boolean}
;;  */
(define (scope-of-node scopes node)
  (and scopes (weak-table-ref (original-scopes-table scopes) node)))

;; /**
;;  * The scopes a scope is in, outermost first, but the file's.
;;  * @param {original-scope} scope - The scope.
;;  * @returns {list}
;;  */
(define (enclosing-scopes scope)
  (let up ((s (original-scope-parent scope)) (outer '()))
    (if (or (not s) (not (original-scope-parent s)))
        outer
        (up (original-scope-parent s) (cons s outer)))))

;; ---------------------------------------------------------------------------
;; The generated code's ranges
;; ---------------------------------------------------------------------------






;; /**
;;  * A range finished at a line.
;;  * @param {open-range} open - The range.
;;  * @param {integer} line - The line after its last.
;;  * @returns {generated-range}
;;  */
(define (finished-range open line)
  (let ((scope (open-range-scope open)))
    (make-generated-range (open-range-start open) (cons line 0) scope
                          (map (open-range-binder open) (original-scope-locals scope))
                          (open-range-frame? open)
                          (reverse (open-range-children open)))))

;; /**
;;  * An open range with one more range finished in it.
;;  * @param {open-range} open - The range.
;;  * @param {generated-range} child - The range finished in it.
;;  * @returns {open-range}
;;  */
(define (open-range-adding open child)
  (make-open-range (open-range-scope open) (open-range-binder open) (open-range-frame? open)
                   (open-range-block? open) (open-range-start open)
                   (cons child (open-range-children open))))

;; /**
;;  * The scopes a line in a scope is in below a function's, outermost first:
;;  * none for a line in the function's own scope.
;;  * @param {original-scope|boolean} scope - The line's innermost scope, or
;;  *   #f for the function's.
;;  * @param {original-scope} function-scope - The function's.
;;  * @returns {list}
;;  */
(define (blocks-between scope function-scope)
  (let up ((s scope) (blocks '()))
    (cond ((not s) '())
          ((eq? s function-scope) blocks)
          (else (up (original-scope-parent s) (cons s blocks))))))

;;; ==========================================================================
;;; src/compiler/emit.scm, but for its record types
;;; ==========================================================================

;;; emit.scm -- JavaScript for a lowered procedure.
;;;
;;; ## Two forms of every procedure
;;;
;;; A compiled procedure runs as straight-line JavaScript -- the *fast form*:
;;; ordinary `if`s, a non-tail call as a JavaScript call, a tail call made as a
;;; JavaScript call too while the stack allows and otherwise returned to the
;;; trampoline as a `TailCall`. One live Scheme frame is one JavaScript frame,
;;; which is what lets a debugger show a Scheme stack.
;;;
;;; A JavaScript function cannot be resumed part-way through, and Scheme needs
;;; exactly that when a continuation captured beneath a compiled frame is
;;; invoked. So each procedure is also emitted as its *resumable form*, the
;;; twin: the same body as a state machine,
;;;
;;;     function name$r($pc, $f, $r) {
;;;       let a, $t1, ...;
;;;       ({ a, $t1, ... } = $f);
;;;       for (;;) switch ($pc) {
;;;         case 0: ...            // ordinary entry
;;;         case 1: $t3 = $r; ...  // resumed just after call site 1
;;;       }
;;;     }
;;;
;;; in which every branch and every call ends a block, so every point the
;;; procedure can be suspended at begins one. When a callee reports a capture,
;;; the fast form saves its live locals and the block to resume at, and
;;; returns; the twin later restores them, with the value the call returned
;;; as `$r`, and carries on. The arrangement is
;;; Marshall's, after Pettyjohn et al.: a capture is signalled by *returning* a
;;; distinguished value rather than throwing, which costs orders of magnitude
;;; less on a JavaScript engine.
;;;
;;; The two forms differ only in control flow -- `if`, calls, captures, loop
;;; heads -- so one emitter produces both, with a mode. Everything else is the
;;; same code, and that is what keeps them agreeing: the fast form spills
;;; locals by name into a frame the twin restores by name, so both must give
;;; every value the same name, and they do because they allocate names in the
;;; same order.
;;;
;;; ## Statements are data
;;;
;;; The emitter builds statements as tagged lists and renders them to text
;;; last. An expression is a list of parts: a string is JavaScript text, and a
;;; symbol is a local the frame can hold -- not a temporary the expression
;;; writes and reads itself, which is text (`scratch!`). So which locals a
;;; statement reads is in the data, and the liveness that decides what a frame
;;; saves reads it there rather than scanning text -- where a local's name
;;; inside a string literal used to count as a read.
;;;
;;;   (assign target expr)     target = expr;   (a symbol target defines it)
;;;   (eval expr)              expr;
;;;   (return expr)            return expr;
;;;   (raw expr)               a statement written out whole, such as a loop
;;;   (text string)            a fixed line: a loop label, a closing brace
;;;   (if test then else)      a JavaScript if, in the fast form only
;;;   (goto n)                 $pc = n; continue;
;;;   (branch test n m)        to block n if test is not #f, else to m
;;;   (spill result n)         if result is the unwind sentinel, save the frame
;;;                            to resume at block n and return; with result #f,
;;;                            unconditionally
;;;   (guarded test stmts)     if (test) { stmts }, for a guarded loop jump and
;;;                            for what ends a call (`settle-call!`)
;;;   (suspend result n resumed) the fast form's spill at its site n, into its
;;;                            twin's block n, `resumed` the local the value it
;;;                            resumes with goes into
;;;   (tail callee args entry) a tail call, made directly to the callee's raw
;;;                            entry, which `entry` holds, or returned to the
;;;                            trampoline; it returns either way
;;;
;;; and, in the fast form only, the loops and labelled blocks its statements
;;; are in, which the analysis of what its frames save follows:
;;;
;;;   (open-loop label)        label: for (;;) {
;;;   (open-block label)       label: {
;;;   (close)                  }, closing the innermost of them
;;;   (break label [prefix])   prefix break label;
;;;   (continue label)         continue label;
;;;
;;; ## Nested procedures
;;;
;;; Every nested lambda is emitted once, at the top of the unit, as a factory
;;; over its free variables (`lift.scm`), and created by calling it. Both forms
;;; of a parent ask for the same node and get the same factory.

;; ---------------------------------------------------------------------------
;; Locals' names
;; ---------------------------------------------------------------------------
;;
;; A Scheme local is named in the JavaScript as it was written, as near as
;; JavaScript allows, since a debugger shows the generated code's variables:
;; `items`, `found_p` and `list_to_vector`, not `items_$12`. The expander's
;; number is dropped, and a character JavaScript does not allow in an
;; identifier is spelled with a word, or with its code.
;;
;; A name only has to be unique in the JavaScript function it is a variable
;; of, and each procedure the unit lifts is a function of its own, emitted
;; beside its parent as a factory rather than inside it: a nested procedure's
;; `x` and its parent's are both `x`, each shown in its own frame. Inside one
;; function, though, two locals spelled alike -- `x` bound twice, or `a-b`
;; beside `a_b` -- must be told apart, since a frame saved while both are live
;; holds both, by name; the later one bound gets a suffix, `x_2`. A function's
;; locals are named in the order the source binds them (`local-names-for`),
;; before any code is generated, so a parameter keeps its name when the body
;; binds it again, and a factory's free variables keep theirs. Each function's
;; names are kept in the unit (`function-names`).
;;
;; The emitter's own names are kept apart from them. They begin with `$` --
;; temporaries, the runtime values a unit declares, its functions and labels
;; -- or are a capital and digits -- the runtime `R`, the environment `E`, the
;; constants `K`, a global's cell and accessors `C0`, `G0`, `P0` and `W0`. No
;; local's name has a `$`, and one that would be a capital and digits, a word
;; JavaScript reserves, or a global the code names gets a trailing `_`.


;; /**
;;  * The names of a unit's locals, none given yet.
;;  * @returns {local-names}
;;  */
(define (make-local-names) (make-local-names* (make-weak-table) (make-weak-table)))

;; /**
;;  * A local's JavaScript name in a unit: the one it was given, or a new one.
;;  * @param {local-names} names - The unit's names.
;;  * @param {symbol} local - The local, as the expander renamed it.
;;  * @returns {string} A JavaScript identifier.
;;  */
(define (local-name names local)
  (or (weak-table-ref (local-names-by-local names) local)
      (let ((name (untaken-name names (readable-name local))))
        (weak-table-set! (local-names-by-local names) local name)
        (weak-table-set! (local-names-taken names) (string->symbol name) #t)
        name)))

;; /**
;;  * A name not yet given in a unit: the one wanted, or the first of it with a
;;  * suffix, `_2`, `_3`, that is not.
;;  * @param {local-names} names - The unit's names.
;;  * @param {string} wanted - The name wanted.
;;  * @returns {string}
;;  */
(define (untaken-name names wanted)
  (let try ((n 1))
    (let ((name (if (= n 1) wanted (string-append wanted "_" (number->string n)))))
      (if (weak-table-ref (local-names-taken names) (string->symbol name))
          (try (+ n 1))
          name))))

;; /**
;;  * A local's name as written, as a JavaScript identifier: the expander's
;;  * numbers dropped, its characters spelled as JavaScript allows, `_` before
;;  * a leading digit, and `_` after a name the emitter's code or JavaScript
;;  * already has a use for.
;;  * @param {symbol} local - The local.
;;  * @returns {string}
;;  */
(define (readable-name local)
  (let* ((spelled (spell-identifier (written-name (symbol->string local))))
         (name (if (or (string=? spelled "") (char-numeric? (string-ref spelled 0)))
                   (string-append "_" spelled)
                   spelled)))
    (if (or (member name javascript-words) (emitter-name? name))
        (string-append name "_")
        name)))

;; /**
;;  * A name as it was written, without the numbers the expander appends to a
;;  * local it renames (`x_$12`), once for each time it renamed it.
;;  * @param {string} s - The name.
;;  * @returns {string}
;;  */
(define (written-name s)
  (let ((at (string-contains-right s "_$")))
    (if (and at
             (< (+ at 2) (string-length s))
             (string-every char-numeric? s (+ at 2)))
        (written-name (substring s 0 at))
        s)))

;; /**
;;  * Text as the characters of a JavaScript identifier: an ASCII letter, digit
;;  * or `_` kept, `->` as `_to_`, and any other character as a word
;;  * (`character-words`) or as `_` and its code in hex.
;;  * @param {string} s - The text.
;;  * @returns {string}
;;  */
(define (spell-identifier s)
  (let spell ((chars (string->list s)) (pieces '()))
    (cond ((null? chars) (string-concatenate-reverse pieces))
          ((and (char=? (car chars) #\-) (pair? (cdr chars)) (char=? (cadr chars) #\>))
           (spell (cddr chars) (cons "_to_" pieces)))
          (else (spell (cdr chars) (cons (spell-character (car chars)) pieces))))))

;; /**
;;  * The words the characters common in Scheme names are spelled with: `?` as
;;  * `_p`, as Lisp has long named a predicate, `-` and `/` as `_`, and `%`,
;;  * which begins the names the system makes for itself, as `_`.
;;  */
(define character-words
  '((#\- . "_") (#\? . "_p") (#\! . "_bang") (#\* . "_star") (#\+ . "_plus")
    (#\< . "_lt") (#\> . "_gt") (#\= . "_eq") (#\/ . "_") (#\% . "_")))

;; /**
;;  * A character as part of a JavaScript identifier.
;;  * @param {char} c - The character.
;;  * @returns {string}
;;  */
(define (spell-character c)
  (cond ((and (< (char->integer c) 128)
              (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))
         (string c))
        ((assv c character-words) => cdr)
        (else (string-append "_" (number->string (char->integer c) 16)))))

;; /**
;;  * The names a local cannot have: the words JavaScript reserves, those
;;  * strict code cannot bind, and the globals generated code names --
;;  * `undefined` for an unspecified value, `arguments` to check a call's
;;  * arity, `Number` for the infinities and the checks of integers, `Error`
;;  * and `Array`. A global the emitter comes to name belongs here.
;;  */
(define javascript-words
  '("await" "break" "case" "catch" "class" "const" "continue" "debugger" "default" "delete"
    "do" "else" "enum" "export" "extends" "false" "finally" "for" "function" "if"
    "implements" "import" "in" "instanceof" "interface" "let" "new" "null" "package"
    "private" "protected" "public" "return" "static" "super" "switch" "this" "throw"
    "true" "try" "typeof" "var" "void" "while" "with" "yield"
    "arguments" "eval"
    "undefined" "Array" "Error" "Number"
    ;; A frame's constructor stores each local it saves as
    ;; `this.name = name` (`frame-constructors`), which, for this name,
    ;; would set the frame's prototype instead.
    "__proto__"))

;; /**
;;  * Whether a name has the shape of the emitter's own short names: a capital
;;  * and digits, or a capital alone.
;;  * @param {string} name - The name.
;;  * @returns {boolean}
;;  */
(define (emitter-name? name)
  (and (char-upper-case? (string-ref name 0))
       (< (char->integer (string-ref name 0)) 128)
       (string-every char-numeric? name 1)))

;; /**
;;  * The names of the locals of the function a procedure of a unit is emitted
;;  * as, worked out the first time they are asked for.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node: the unit's own, or
;;  *   one it lifts.
;;  * @returns {local-names}
;;  */
(define (function-names u lam)
  (or (weak-table-ref (unit-names u) lam)
      (let ((names (local-names-for u lam)))
        (weak-table-set! (unit-names u) lam names)
        names)))

;; /**
;;  * The names of a procedure's function's locals, given in the order the
;;  * source binds them: what its factory takes -- its free variables, and the
;;  * name it binds itself by -- then its parameters, then what its body binds,
;;  * each binding before what is inside it. A local the lowering made, which
;;  * none of these binds, is named where the code first reads it.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @returns {local-names}
;;  */
(define (local-names-for u lam)
  (let ((names (make-local-names))
        (plan (unit-plan u)))
    (for-each (lambda (local) (local-name names local))
              (append (plan-free-of plan lam)
                      (plan-self-of plan lam)
                      (parameters-in-order lam)
                      (bound-in-order (lambda-body lam))))
    names))

;; /**
;;  * A lambda's parameters, its rest parameter last.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} The names.
;;  */
(define (parameters-in-order lam)
  (if (lambda-rest lam)
      (append (lambda-params lam) (list (lambda-rest lam)))
      (lambda-params lam)))

;; /**
;;  * The locals a subtree binds in the function it is emitted in, each binding
;;  * before what is inside it. A loop emitted inline is part of that function,
;;  * its parameters among its locals, and its name never a variable; any other
;;  * nested procedure is a function of its own.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The locals.
;;  */
(define (bound-in-order node)
  (define (inside node) (append-map bound-in-order (ir-children node)))
  (case (car node)
    ((lambda) '())
    ((let define) (cons (cadr node) (inside node)))
    ((letrec)
     (cond ((letrec-placed? node)
            (let ((lam (car (caddr node))))
              (append (parameters-in-order lam)
                      (bound-in-order (lambda-body lam))
                      (bound-in-order (cadddr node)))))
           ((letrec-lifted? node) (bound-in-order (cadddr node)))
           (else (append (cadr node) (inside node)))))
    (else (inside node))))

;; /**
;;  * A local's JavaScript name in the function an emission makes.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed Scheme local.
;;  * @returns {string} A JavaScript identifier.
;;  */
;; Inside the copy of a loop, a local the copy holds raw or small has a
;; variable of the copy's own (`copy-variable!`).
(define (js-name form name)
  (let ((own (assq name (form-own form))))
    (if own
        (cdr own)
        (local-name (function-names (form-unit form) (form-ir form)) name))))

;; /**
;;  * The symbol that stands for a Scheme local in an expression.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed Scheme local.
;;  * @returns {symbol} Its JavaScript name, as a symbol.
;;  */
(define (js-local form name) (string->symbol (js-name form name)))

;; ---------------------------------------------------------------------------
;; JavaScript text
;; ---------------------------------------------------------------------------


;; /**
;;  * A string as a JavaScript string literal, escaped as `JSON.stringify` does.
;;  * Its characters are taken as `string->list` gives them: a string's
;;  * positions count UTF-16 code units, so walking them would meet a character
;;  * beyond the basic plane twice, the second time as half of it. Half of a
;;  * surrogate pair alone, which text cannot hold, is written as its escape.
;;  * @param {string} s - The string.
;;  * @returns {string} The literal.
;;  */
(define (js-string s)
  (let ((out (open-output-string)))
    (write-char #\" out)
    (for-each
      (lambda (c)
        (let ((code (char->integer c)))
          (cond ((char=? c #\") (write-string "\\\"" out))
                ((char=? c #\\) (write-string "\\\\" out))
                ((= code 8) (write-string "\\b" out))
                ((= code 9) (write-string "\\t" out))
                ((= code 10) (write-string "\\n" out))
                ((= code 12) (write-string "\\f" out))
                ((= code 13) (write-string "\\r" out))
                ((< code 32)
                 (write-string "\\u00" out)
                 (if (< code 16) (write-char #\0 out))
                 (write-string (number->string code 16) out))
                ((<= #xD800 code #xDFFF)
                 (write-string "\\u" out)
                 (write-string (number->string code 16) out))
                (else (write-char c out)))))
      (string->list s))
    (write-char #\" out)
    (get-output-string out)))

;; /**
;;  * A flonum as a JavaScript number literal. Scheme writes an integral flonum
;;  * as `1.0`, which JavaScript reads the same, but JavaScript's own spelling
;;  * drops the `.0`, and that is kept. The infinities and NaN have no literal.
;;  * @param {number} x - An inexact real.
;;  * @returns {string} A JavaScript expression.
;;  */
(define (js-number x)
  (cond ((not (= x x)) "Number(\"NaN\")")
        ((= x (/ 1. 0)) "Number(\"Infinity\")")
        ((= x (/ -1. 0)) "Number(\"-Infinity\")")
        (else (let* ((s (number->string x))
                     (n (string-length s)))
                (if (and (> n 2) (string=? (substring s (- n 2) n) ".0"))
                    (substring s 0 (- n 2))
                    s)))))

;; ---------------------------------------------------------------------------
;; Expressions and statements
;; ---------------------------------------------------------------------------

;; /**
;;  * Builds an expression from parts: strings, locals as symbols, integers,
;;  * and other expressions, which are spliced in.
;;  * @param {...*} parts - The parts.
;;  * @returns {list} The expression.
;;  */
(define (js . parts)
  (append-map (lambda (part)
                (cond ((or (string? part) (symbol? part)) (list part))
                      ((number? part) (list (number->string part)))
                      (else part)))
              parts))

;; /**
;;  * An expression rendered as JavaScript text.
;;  * @param {list} expr - The expression.
;;  * @returns {string} Its text.
;;  */
(define (expr->string expr)
  (apply string-append
         (map (lambda (part) (if (symbol? part) (symbol->string part) part)) expr)))

;; /**
;;  * The locals an expression reads.
;;  * @param {list} expr - The expression.
;;  * @returns {list} The symbols in it.
;;  */
(define (expr-locals expr) (filter symbol? expr))

;; /**
;;  * Whether an expression is a literal or a lone variable -- something that
;;  * can be written twice without evaluating anything twice.
;;  * @param {list} expr - The expression.
;;  * @returns {boolean}
;;  */
(define (repeatable? expr)
  (and (pair? expr)
       (null? (cdr expr))
       (or (symbol? (car expr)) (literal-text? (car expr)))))

;; /**
;;  * Whether an expression is a literal, or a temporary: something no parameter
;;  * assignment can change, so a loop's jump can assign it without first
;;  * copying it aside.
;;  * @param {list} expr - The expression.
;;  * @returns {boolean}
;;  */
(define (settled? expr)
  (and (pair? expr)
       (null? (cdr expr))
       (if (symbol? (car expr))
           (temporary? (car expr))
           (or (literal-text? (car expr)) (string=? (car expr) "undefined")))))

;; /**
;;  * Whether a symbol names one of this emitter's temporaries, `$t` or, of the
;;  * fast form's alone, `$u` (`unshared-temp!`), and digits.
;;  * @param {symbol} sym - A local.
;;  * @returns {boolean}
;;  */
(define (temporary? sym)
  (let ((s (symbol->string sym)))
    (and (> (string-length s) 2)
         (member (substring s 0 2) '("$t" "$u"))
         (string-every char-numeric? (substring s 2 (string-length s))))))

;; /**
;;  * Whether text is a literal the emitter writes inline: an exact integer, a
;;  * `null`/`true`/`false`, or a reference into the constant pool.
;;  * @param {string} s - The text.
;;  * @returns {boolean}
;;  */
(define (literal-text? s)
  (define (digits? str) (and (> (string-length str) 0) (string-every char-numeric? str)))
  (let ((n (string-length s)))
    (or (member s '("null" "true" "false"))
        (let* ((unsigned (if (and (> n 0) (char=? (string-ref s 0) #\-)) (substring s 1 n) s))
               (m (string-length unsigned)))
          (or (digits? unsigned)
              (and (> m 1) (char=? (string-ref unsigned (- m 1)) #\n)
                   (digits? (substring unsigned 0 (- m 1))))))
        (and (> n 3)
             (string=? (substring s 0 2) "K[")
             (char=? (string-ref s (- n 1)) #\])
             (digits? (substring s 2 (- n 1)))))))

;; /**
;;  * A statement as a line of JavaScript: any but the fast form's `if`, whose
;;  * branches are lines of their own (`statement-lines`).
;;  * @param {form} form - The emission it belongs to, which names the
;;  *   procedure and says what a spill saves.
;;  * @param {list} st - The statement.
;;  * @returns {string} Its text.
;;  */
(define (render-statement form st)
  (let ((expr (lambda (e) (expr->string e)))
        (unwind (lambda () (runtime form '$UNWIND))))
    (case (car st)
      ((assign) (string-append (expr (cadr st)) " = " (expr (caddr st)) ";"))
      ((eval) (string-append (expr (cadr st)) ";"))
      ((return) (string-append "return " (expr (cadr st)) ";"))
      ((raw) (expr (cadr st)))
      ((text) (cadr st))
      ((open-loop) (string-append (cadr st) ": for (;;) {"))
      ((open-block) (string-append (cadr st) ": {"))
      ((close) "}")
      ((break) (string-append (if (pair? (cddr st)) (caddr st) "") "break " (cadr st) ";"))
      ((continue) (string-append "continue " (cadr st) ";"))
      ((goto) (goto-text (cadr st)))
      ((branch) (string-append "if (" (expr (cadr st)) " !== false) { "
                               (goto-text (caddr st)) " } " (goto-text (cadddr st))))
      ((switch-branch)
       (string-append "switch (" (expr (cadr st)) ") { "
                      (string-join
                        (map (lambda (c)
                               (string-append
                                 (string-join (map (lambda (l) (string-append "case " l ":")) (car c)) " ")
                                 " " (goto-text (cdr c))))
                             (caddr st))
                        " ")
                      " default: " (goto-text (cadddr st)) " }"))
      ((spill)
       (let ((reify (string-append "R.reify(" (form-name form) ", "
                                   (number->string (caddr st)) ", "
                                   (frame-object form (form-frame form (caddr st))) ");")))
         (if (cadr st)
             (string-append "if (" (expr (cadr st)) " === " (unwind) ") { " reify " return " (unwind) "; }")
             reify)))
      ((guarded) (string-append "if (" (expr (cadr st)) ") { "
                                (string-join (map (lambda (s) (render-statement form s)) (caddr st)) " ")
                                " }"))
      ((suspend)
       (let ((spill (string-append "R.reify(" (form-name form) "$r, " (number->string (caddr st))
                                   ", " (frame-object form (form-frame form (caddr st))) "); return " (unwind) ";")))
         (if (cadr st)
             (string-append "if (" (expr (cadr st)) " === " (unwind) ") { " spill " }")
             spill)))
      ((tail)
       (let* ((callee (expr (cadr st)))
              (entry (expr (cadddr st)))
              (arglist (string-join (map expr (caddr st)) ", "))
              (fallback (string-append "return " (runtime form '$tailCall) "(" callee ", [" arglist "]);")))
         ;; The resumable form runs only when a continuation is resumed, so it
         ;; always takes the fallback, which halves what direct calls add to
         ;; the generated code.
         ;;
         ;; The entry is called directly if it takes Scheme values: its mark
         ;; is `true`, a primitive's or a unit's procedure's, or its lambda's
         ;; descriptor, a nested procedure's, and nothing else has one. Tested
         ;; against undefined, not for truth: V8 tests the truth of a value
         ;; that is sometimes an object more slowly, and a chain of three
         ;; tail calls took 8.9 ns against 7.9 so.
         (if (twin? form)
             fallback
             (string-append "if ($d > 0 && (" entry " = " callee "?.[" (runtime form '$RAW) "] ?? " callee
                            ")?.[" (runtime form '$PRIM) "] !== undefined) { "
                            (runtime form '$stack) ".room = $d; return " entry "(" arglist "); } "
                            fallback))))
      (else (error "emit: unknown statement" st)))))

;; /**
;;  * An estimate of the stack a procedure's frame takes, in slots: one for each
;;  * local and parameter, and the fixed part of a V8 interpreter frame -- return
;;  * address, frame pointer, context, function, argument count, bytecode and
;;  * its offset, and the receiver. A frame the optimizing compiler has built is
;;  * smaller, so this overestimates hot code, which errs the safe way. It is
;;  * what a procedure takes from the room it is entered with (see `depth-entry`).
;;  * @param {form} form - The emission, after every local has been declared.
;;  * @returns {integer} Slots.
;;  */
(define (frame-size form)
  (let ((ir (form-ir form)))
    (+ (length (form-declared form))
       (length (lambda-params ir))
       (if (lifted-loop-lambda? ir) (length (plan-free-of (plan-of form) ir)) 0)
       (if (lambda-rest ir) 1 0)
       8)))

;; /**
;;  * The lines that begin a procedure which calls anything: the room it leaves,
;;  * `$d`, and in the fast form the test that moves compiled frames to the heap.
;;  *
;;  * Compiled frames live on the JavaScript stack, which holds a few thousand of
;;  * them, where the interpreter's live on the heap. So how much more stack the
;;  * compiled frames above the nearest interpreter frame may take is kept, in
;;  * slots (see `frame-size`), in `R.stack.room`: each call site stores the room
;;  * its procedure leaves before calling, and a procedure entered takes its own
;;  * frame from what it finds there. A fast form entered with no room left does
;;  * not run: it returns the unwind sentinel with itself and its arguments
;;  * recorded as a pending call (`R.flush`), each compiled frame beneath it saves
;;  * itself on the way out as it would for a continuation capture, and the
;;  * interpreter puts the saved frames on its heap stack and makes the call from
;;  * there, with the JavaScript stack empty again -- if the interpreter is there
;;  * to do it, which `R.stack.flushable` says; see `compiledStack` in
;;  * `src/core/interpreter/unwind.js`. A procedure entered with the whole room,
;;  * `R.stack.limit`, runs whatever it needs: moving no frames, a move would
;;  * call it again with the same room, and one whose frame and arguments are
;;  * more than that -- a rest parameter given a long list by `apply` -- moved
;;  * and was called again forever. The test is at entry rather than at each
;;  * call site because a procedure is entered once and may call from many
;;  * places: the arguments recorded for the call are its parameters.
;;  *
;;  * Room is stored before a call rather than taken before and given back
;;  * after, so returning restores nothing and an exception that skips the code
;;  * after a call cannot leave it wrong: the next call site stores it again.
;;  * Counting that way, on every call, measured at 1-4% on programs made of
;;  * calls, against 5-12% for taking and giving back, testing at each call. A procedure that calls
;;  * nothing cannot deepen the stack and gets none of it.
;;  *
;;  * The resumable form is entered only by the interpreter, directly above its
;;  * frames, so it keeps room for its callees but never moves its frames.
;;  *
;;  * @param {form} form - The emission, after its body.
;;  * @param {list} args - The fast form's arguments, as JavaScript text.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (depth-entry form args)
  (let* ((rest (lambda-rest (form-ir form)))
         ;; Arguments arrive on the stack, and a rest parameter's can be any
         ;; number: `apply` spreading a long list is the case.
         (spread (if (and rest (not (twin? form))) (string-append " - " (js-name form rest) "$raw.length") ""))
         (depth (lambda ()
                  (string-append "const $d = " (runtime form '$stack) ".room - "
                                 (number->string (frame-size form)) spread ";"))))
    (cond ((not (form-depth form)) '())
          ((and (eq? (form-depth form) 'call) (not (twin? form)))
           (let ((stack (runtime form '$stack)))
             (list (depth)
                   ;; Only when frames are beneath it: entered with the
                   ;; whole room, a move would call it again with no more.
                   (string-append "if ($d < 0 && " stack ".flushable && " stack ".room < " stack ".limit) return "
                                  (runtime form '$flush) "(" (procedure-value-name form)
                                  ", [" (string-join args ", ") "]);"))))
          (else (list (depth))))))

(define (goto-text n) (string-append "$pc = " (number->string n) "; continue;"))

;; /**
;;  * The frame a suspended procedure saves, as a JavaScript expression: an
;;  * object made by the unit's constructor for the locals it saves
;;  * (`frame-constructor`).
;;  *
;;  * Not an object literal. V8 keeps statistics by the place each literal is
;;  * made, and allocates in the old generation what is made where most objects
;;  * have lived through a collection. Once the system has loaded, a frame saved
;;  * at a capture often has -- a collection comes while a continuation is
;;  * kept -- so V8 took the places saving frames for long-lived and allocated
;;  * every frame made there where only a full collection frees it: `ctak`,
;;  * `fibc` and `puzzle` ran 1.3-1.5 times as long as they do with no system
;;  * beneath. An object a constructor makes carries no such statistics.
;;  * @param {form} form - The emission.
;;  * @param {list} slots - The locals it saves, as JavaScript names.
;;  * @returns {string} The expression.
;;  */
(define (frame-object form slots)
  (let ((lazy (and (form-lazy-rest form) (js-local form (form-lazy-rest form)))))
    (string-append "new " (frame-constructor (form-unit form) slots) "("
                   (string-join (map (lambda (slot)
                                       ;; The frame holds the rest parameter as the list
                                       ;; the resumable form reads.
                                       (if (eq? slot lazy)
                                           (expr->string (rest-list form))
                                           (symbol->string slot)))
                                     slots)
                                ", ")
                   ")")))

;; /**
;;  * The name of a unit's constructor for frames that save some locals,
;;  * declared once for each set of locals a frame of the unit saves
;;  * (`frame-constructors`).
;;  * @param {unit} u - The unit.
;;  * @param {list} slots - The locals, as JavaScript names, in order.
;;  * @returns {string} The constructor's name, `$S` and its number.
;;  */
(define (frame-constructor u slots)
  (let ((shapes (unit-frame-shapes u)))
    (string-append "$S" (number->string
                          (cond ((member slots shapes) => (lambda (tail) (- (length tail) 1)))
                                (else (set-unit-frame-shapes! u (cons slots shapes))
                                      (length shapes)))))))

;; /**
;;  * The declarations of a unit's frame constructors, one for each set of
;;  * locals a frame of the unit saves, each storing what it is given.
;;  *
;;  * Functions, not classes: the unit's code declares them every time it
;;  * runs, and V8 makes a function's prototype only when it is first asked
;;  * for, where a class's is made with it. Declared as classes, the libraries'
;;  * two thousand added 7 ms to the command line's start; as functions, 2.
;;  * @param {unit} u - The unit, after its code has been generated.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (frame-constructors u)
  (let ((shapes (reverse (unit-frame-shapes u))))
    (map (lambda (slots i)
           (let ((names (map symbol->string slots)))
             (string-append "function $S" (number->string i) "("
                            (string-join names ", ") ") {"
                            (string-concatenate
                              (map (lambda (n) (string-append " this." n " = " n ";")) names))
                            " }")))
         shapes (iota (length shapes)))))

;; ---------------------------------------------------------------------------
;; Lines
;; ---------------------------------------------------------------------------
;;
;; A procedure is rendered as a list of items, each a line or a group of them:
;;
;;   string            a line
;;   (text . span)     a line the source map maps to `span`
;;   #(prefix items)   items, each line of them indented by `prefix`
;;   scoped-items      items in a block of the function they are in
;;   ranged-items      items that are a function, a factory or the unit
;;
;; The function, the factory and the unit around a procedure each wrap the
;; items inside rather than indenting every line again, and the unit's text is
;; written once, at the end (`render-items`), which also lists the span of
;; each line it writes, for the source map (`sourcemap.scm`), and the ranges
;; the scoped and ranged items make, for its scopes (`scopes.scm`).

;; /**
;;  * A statement's items: one line, but for the fast form's `if`, whose
;;  * branches are lines of their own, indented; in the block the statement is
;;  * in, if it is in one.
;;  * @param {form} form - The emission.
;;  * @param {list} st - The statement.
;;  * @returns {list}
;;  */
(define (statement-lines form st)
  (let ((lines (cond
                 ((eq? (car st) 'if)
                  (list (spanned (string-append "if (" (expr->string (cadr st))
                                                (if (boolean-test? form (cadr st)) ") {" " !== false) {"))
                                 (statement-span st))
                        (vector "  " (append-map (lambda (s) (statement-lines form s)) (caddr st)))
                        "} else {"
                        (vector "  " (append-map (lambda (s) (statement-lines form s)) (cadddr st)))
                        "}"))
                 ((eq? (car st) 'switch)
                  (append (list (spanned (string-append "switch (" (expr->string (cadr st)) ") {")
                                         (statement-span st)))
                          (append-map
                            (lambda (c)
                              (let* ((stmts (cdr c))
                                     (ends? (and (pair? stmts)
                                                 (memq (car (last stmts)) '(return tail break continue))))
                                     (body (append-map (lambda (s) (statement-lines form s)) stmts)))
                                (append (map (lambda (l) (string-append "  case " l ":")) (car c))
                                        (list "  {"
                                              (vector "    " (if ends? body (append body (list "break;"))))
                                              "  }"))))
                            (caddr st))
                          (list "  default: {"
                                (vector "    " (append-map (lambda (s) (statement-lines form s)) (cadddr st)))
                                "  }"
                                "}")))
                 (else (list (spanned (render-statement form st) (statement-span st))))))
        (scope (statement-scope st)))
    (if scope (list (make-scoped-items scope lines)) lines)))

;; /**
;;  * Whether an `if`'s test is a temporary the copy of a loop gave an inlined
;;  * comparison's value (`emit-inline!`): a JavaScript boolean, which the `if`
;;  * tests as it is rather than against `false`. They mean the same, since a
;;  * Scheme boolean is JavaScript's, but JavaScriptCore did not fuse a
;;  * comparison with a test of it against `false`, and ran `sum` in
;;  * benchmarks/r7rs/src twice as long so, in Safari as on the shell; V8 runs
;;  * both alike. Another expansion's value may not be a boolean: one guarded
;;  * on its primitive's binding calls whatever the name is bound to when it is
;;  * not.
;;  * @param {form} form - The emission.
;;  * @param {list} test - The test's expression.
;;  * @returns {boolean}
;;  */
(define (boolean-test? form test)
  (and (pair? test) (null? (cdr test)) (symbol? (car test))
       (memq (car test) (form-booleans form)) #t))

;; /**
;;  * A line, with its span if it has one.
;;  * @param {string} text - The line.
;;  * @param {object|boolean} span - Its span, or #f.
;;  * @returns {string|pair}
;;  */
(define (spanned text span) (if span (cons text span) text))


;; /**
;;  * Items as text, and the span of each line, in order: #f for a line with
;;  * none. The text is appended to line by line, which a JavaScript engine
;;  * does as a rope, joined once when the code is read; a string port, which
;;  * checks its port at each write, made rendering a unit a third dearer.
;;  * A scoped or ranged group's lines are rendered as any group's, and make no
;;  * range: a unit with scopes is rendered by `render-items-with-ranges`,
;;  * whose rendering of a line, a record where this conses a pair, made
;;  * generating every unit 4% dearer.
;;  * @param {list} items - The items.
;;  * @returns {list} (text spans ranges), the ranges none.
;;  */
(define (render-items items)
  ;; The accumulator is (text . spans), the text #f until the first line and
  ;; the spans most recent first.
  (define (add acc indent text span)
    (cons (if (car acc) (string-append (car acc) "\n" indent text) (string-append indent text))
          (cons span (cdr acc))))
  (define (walk items indent acc)
    (fold (lambda (item acc)
            (cond ((string? item) (add acc indent item #f))
                  ((pair? item) (add acc indent (car item) (cdr item)))
                  ((vector? item) (walk (vector-ref item 1) (string-append indent (vector-ref item 0)) acc))
                  (else (walk (group-items item) indent acc))))
          acc
          items))
  (let ((acc (walk items "" (cons #f '()))))
    (list (or (car acc) "") (reverse (cdr acc)) '())))

;; /**
;;  * `render-items`, with the ranges its scoped and ranged items make.
;;  * @param {list} items - The items.
;;  * @returns {list} (text spans ranges).
;;  */
(define (render-items-with-ranges items)
  (define (line r indent text span scope)
    (let ((r (if (eq? scope (rendering-scope r)) r (enter-scope r scope))))
      (make-rendering (if (rendering-text r)
                          (string-append (rendering-text r) "\n" indent text)
                          (string-append indent text))
                      (cons span (rendering-spans r)) (+ (rendering-line r) 1)
                      (rendering-open r) (rendering-ranges r) scope)))
  ;; `scope` is the innermost scope the lines are in, or #f for the scope of
  ;; the function they are in.
  (define (walk items indent scope r)
    (fold (lambda (item r)
            (cond ((string? item) (line r indent item #f scope))
                  ((pair? item) (line r indent (car item) (cdr item) scope))
                  ((vector? item) (walk (vector-ref item 1) (string-append indent (vector-ref item 0)) scope r))
                  ((scoped-items? item) (walk (scoped-items-items item) indent (scoped-items-scope item) r))
                  (else
                   (let* ((start (cons (rendering-line r) (+ (string-length indent) (ranged-items-column item))))
                          (inside (walk (ranged-items-items item) indent #f (open-ranged (enter-scope r #f) item start))))
                     (close-ranges inside (+ (open-blocks inside) (length (ranged-items-scopes item))))))))
          r
          items))
  (let ((r (walk items "" #f (make-rendering #f '() 0 '() '() 'unknown))))
    (list (or (rendering-text r) "") (reverse (rendering-spans r)) (reverse (rendering-ranges r)))))

;; /**
;;  * How many of the ranges open are blocks of the function they are in.
;;  * @param {rendering} r - The rendering.
;;  * @returns {integer}
;;  */
(define (open-blocks r)
  (length (take-while open-range-block? (rendering-open r))))

;; /**
;;  * The rendering with the ranges of a function, a factory or the unit
;;  * opened.
;;  * @param {rendering} r - The rendering.
;;  * @param {ranged-items} item - The items.
;;  * @param {pair} start - Where in the next line they begin, (line . column).
;;  * @returns {rendering}
;;  */
(define (open-ranged r item start)
  (let open ((scopes (ranged-items-scopes item)) (r r))
    (if (null? scopes)
        r
        (open (cdr scopes)
              (opening r (car scopes) (ranged-items-binder item)
                       (and (null? (cdr scopes)) (ranged-items-frame? item)) #f start)))))

;; /**
;;  * The rendering with a range opened.
;;  * @param {rendering} r - The rendering.
;;  * @param {original-scope} scope - The scope it is.
;;  * @param {procedure} binder - The JavaScript reading a local there.
;;  * @param {boolean} frame? - Whether it is a frame.
;;  * @param {boolean} block? - Whether it is a block of a function.
;;  * @param {pair} start - Where it begins, (line . column).
;;  * @returns {rendering}
;;  */
(define (opening r scope binder frame? block? start)
  (make-rendering (rendering-text r) (rendering-spans r) (rendering-line r)
                  (cons (make-open-range scope binder frame? block? start '()) (rendering-open r))
                  (rendering-ranges r) 'unknown))

;; /**
;;  * The rendering with the innermost ranges open closed, at the next line.
;;  * @param {rendering} r - The rendering.
;;  * @param {integer} n - How many.
;;  * @returns {rendering}
;;  */
(define (close-ranges r n)
  (if (zero? n)
      r
      (let* ((range (finished-range (car (rendering-open r)) (rendering-line r)))
             (outer (cdr (rendering-open r))))
        (close-ranges
          (make-rendering (rendering-text r) (rendering-spans r) (rendering-line r)
                          (if (null? outer) '() (cons (open-range-adding (car outer) range) (cdr outer)))
                          (if (null? outer) (cons range (rendering-ranges r)) (rendering-ranges r))
                          'unknown)
          (- n 1)))))

;; /**
;;  * The rendering with the blocks open those a line in a scope is in: those
;;  * of the blocks open it is still in kept, the others closed, and those it
;;  * enters opened, each with the function's binder.
;;  * @param {rendering} r - The rendering.
;;  * @param {original-scope|boolean} scope - The line's innermost scope, or
;;  *   #f for the function's.
;;  * @returns {rendering}
;;  */
(define (enter-scope r scope)
  (let* ((open (rendering-open r))
         (blocks (reverse (take-while open-range-block? open)))
         (function (find (lambda (o) (not (open-range-block? o))) open))
         (wanted (if function (blocks-between scope (open-range-scope function)) '()))
         (kept (let count ((blocks blocks) (wanted wanted) (n 0))
                 (if (and (pair? blocks) (pair? wanted) (eq? (open-range-scope (car blocks)) (car wanted)))
                     (count (cdr blocks) (cdr wanted) (+ n 1))
                     n))))
    (fold (lambda (block r) (opening r block (open-range-binder function) #f #t (cons (rendering-line r) 0)))
          (close-ranges r (- (length blocks) kept))
          (drop wanted kept))))

;; ---------------------------------------------------------------------------
;; The unit
;; ---------------------------------------------------------------------------


;; /**
;;  * The local name generated code knows a runtime value by, noted as one its
;;  * unit uses, so that the unit declares it (see `runtime-prelude`). Every
;;  * piece of generated code that names a runtime value names it through this.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The value's local name, one of `runtime-constants`.
;;  * @returns {string} The name, as text.
;;  */
(define (runtime form name)
  (unit-runtime-name (form-unit form) name))

;; /**
;;  * The local naming a runtime value, for code a unit generates outside its
;;  * forms (`runtime`).
;;  * @param {unit} u - The unit.
;;  * @param {symbol} name - The local, from `runtime-constants`.
;;  * @returns {string} The local's name.
;;  */
(define (unit-runtime-name u name)
  (if (not (memq name (unit-runtime u)))
      (set-unit-runtime! u (cons name (unit-runtime u))))
  (symbol->string name))

;; /**
;;  * The globals the lowering itself introduces, which are the runtime's
;;  * procedures whatever the environment binds under their names
;;  * (`lower-call-with-values`, `lower-values-in-place` and
;;  * `receiver-binding` in ir.scm), each with what reads it. `%value-at` is
;;  * not among them: it is never read, only emitted inline
;;  * (`emit-value-read!`).
;;  */
(define runtime-globals
  '((%apply . "R.applyProcedure") (%values->list . "R.valuesToList")
    (%call-with-values-argument . "R.callWithValuesArgument")
    (%single-value . "R.singleValue") (%spread-values . "R.spreadValues")
    (%values-from . "R.valuesFrom")
    (%this-at . "R.thisAt") (%this-of . "R.thisOf")))

;; /**
;;  * The JavaScript expression that reads a global: the value of its cell
;;  * `C`, or, while that is `null` or `undefined`, its resolver `G`'s answer.
;;  * `C` starts as `R.UNRESOLVED`, whose value is `undefined`, so the first
;;  * read goes to `G`, which finds the cell and keeps it in `C`
;;  * (`global-accessors`). A global holding `'()` (`null`) or `undefined`
;;  * goes to `G` at every read, which then returns `C`'s value without
;;  * finding the cell again.
;;  *
;;  * Two other forms that also keep such a global from being looked up again
;;  * were slower on every other global, `C` starting as `null` in each:
;;  * `(C ? C.v : G())` made calls through globals 1.08-1.42 times slower
;;  * (`takl`, `puzzle`, `fib`, `tak`), and `(C ?? G()).v`, `G` answering the
;;  * cell, a chain of ten tail calls 1.18 times slower and `takl` 1.07. This
;;  * form is level with the one before them, whose `G` found the cell again
;;  * at every read of a global holding `'()`. See `R.globalCell` for why a
;;  * global is read through a cell. One the lowering introduced is read from
;;  * the runtime (`runtime-globals`).
;;  * @param {unit} u - The unit.
;;  * @param {symbol} name - The global.
;;  * @returns {string} The expression.
;;  */
(define (global-read u name)
  (cond ((assq name runtime-globals) => cdr)
        (else (let ((i (global-index u name)))
                (string-append "(C" i ".v ?? G" i "())")))))

;; /**
;;  * A global's position in the unit's list, which numbers its accessor.
;;  * @param {unit} u - The unit.
;;  * @param {symbol} name - The global.
;;  * @returns {string} The position, as text.
;;  */
(define (global-index u name)
  (or (weak-table-ref (unit-global-indices u) name)
      (error "emit: not a global of this unit" name)))

;; /**
;;  * Each of some globals' positions in their list, as text, for
;;  * `global-index`: a global is read wherever the code names it, and finding
;;  * it in the list each time grew with the square of the globals.
;;  * @param {list} globals - The globals, as symbols.
;;  * @returns {weak-table} Each global's position.
;;  */
(define (global-indices globals)
  (let ((table (make-weak-table)))
    (for-each (lambda (g i) (weak-table-set! table g (number->string i)))
              globals (iota (length globals)))
    table))

;; /**
;;  * A value that survived to compile time, as a JavaScript expression.
;;  *
;;  * Only immediates are written inline. Pairs, symbols, vectors and the like
;;  * go into the constant pool: they have identity `eq?` can observe, so
;;  * re-creating them per evaluation would be wrong as well as slow.
;;  *
;;  * @param {unit} u - The unit, holding the pool.
;;  * @param {*} v - The value.
;;  * @returns {string} A JavaScript expression.
;;  */
(define (constant u v)
  (cond ((null? v) "null")
        ((js-undefined? v) "undefined")
        ((eq? v #t) "true")
        ((eq? v #f) "false")
        ;; An exact integer is a JavaScript number in the safe range, a BigInt
        ;; beyond it; an inexact real a number unless its value is an integer,
        ;; when it is boxed, and goes into the pool
        ;; (src/core/interpreter/number_representation.js).
        ((exact-integer? v)
         (if (<= (abs v) 9007199254740991)
             (number->string v)
             (string-append (number->string v) "n")))
        ((and (real? v) (inexact? v) (not (integer? v))) (js-number v))
        ((string? v) (js-string v))
        (else
         (let ((index (length (unit-constants u))))
           (set-unit-constants! u (cons v (unit-constants u)))
           (string-append "K[" (number->string index) "]")))))

;; ---------------------------------------------------------------------------
;; One emission of one procedure
;; ---------------------------------------------------------------------------


;; /**
;;  * A fresh emission of a procedure.
;;  * @param {string} name - The JavaScript function's name.
;;  * @param {list} ir - The procedure's lambda IR node.
;;  * @param {unit} u - The unit.
;;  * @param {symbol} mode - 'fast or 'twin.
;;  * @param {string} path - Where the procedure sits in the tree of procedures.
;;  * @returns {form} The emission.
;;  */
(define (new-form name ir u mode path)
  (make-form name ir u mode path 0 0 #f '() '() '() '() 1 0 '() '() #f #f #f #f
             (and (eq? mode 'fast) (lazy-rest ir (unit-plan u))) 0 '() '() '() '() '() #f #f))

(define (twin? form) (eq? (form-mode form) 'twin))

;; /**
;;  * Whether the emission is inside the copy of a loop run on raw doubles or
;;  * small integers, which only the fast form has.
;;  * @param {form} form - The emission.
;;  * @returns {boolean}
;;  */
(define (in-loop-copy? form)
  (or (pair? (form-doubles form)) (pair? (form-smalls form)) (and (form-leave form) #t)))
(define (plan-of form) (unit-plan (form-unit form)))

;; /**
;;  * The source span each statement was emitted from: the node's whose code it
;;  * begins (`form-placing`), or the call's it was emitted while (`form-span`).
;;  * It is what the line the statement renders to maps to in the source map
;;  * (`sourcemap.scm`). Kept beside the statements rather
;;  * than in them, since every reader of a statement -- liveness, the blocks of
;;  * the resumable form, rendering -- would otherwise have to step over it.
;;  */
(define statement-spans (make-weak-table))

;; /**
;;  * The source span a statement was emitted from, or #f.
;;  * @param {list} st - The statement.
;;  * @returns {object|boolean}
;;  */
(define (statement-span st) (weak-table-ref statement-spans st))

;; /**
;;  * The innermost scope of the Scheme each statement was emitted in, below
;;  * its procedure's (`form-scope`), which the lines it renders to are in. Kept
;;  * beside the statements, as their spans are.
;;  */
(define statement-scopes (make-weak-table))

;; /**
;;  * The scope a statement was emitted in, below its procedure's, or #f.
;;  * @param {list} st - The statement.
;;  * @returns {original-scope|boolean}
;;  */
(define (statement-scope st) (weak-table-ref statement-scopes st))

;; /**
;;  * Appends a statement to the emission, noting the span it comes from: the
;;  * node's whose code it is the first of, or else the call's it is emitted
;;  * while. A fixed line, a closing brace or a label, is no node's code. It
;;  * notes the scope it is emitted in, too.
;;  * @param {form} form - The emission.
;;  * @param {list} st - The statement.
;;  * @returns {unspecified}
;;  */
(define (emit! form st)
  (let ((placing (and (not (memq (car st) '(text open-loop open-block close break continue))) (form-placing form))))
    (if placing (set-form-placing! form #f))
    (let ((span (or placing (form-span form))))
      (if span (weak-table-set! statement-spans st span) #f)))
  (if (form-scope form) (weak-table-set! statement-scopes st (form-scope form)))
  (set-form-out! form (cons st (form-out form))))

;; /**
;;  * Emits a node, placing the first statement of its code at its span, if it
;;  * has one. A node inside it with a span, whose code comes first, takes that
;;  * place, and the rest of the node's code -- the `if` after its test's call,
;;  * a binding after its value's -- is placed as the code around it is: a
;;  * debugger, stepping from the inner node to a line placed at the outer
;;  * node's start, would seem to step back. A node that emits no statement,
;;  * a constant written into its parent's, leaves the place to its parent.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {procedure} emit - Emits it, and returns what it returns.
;;  * @returns {*} What `emit` returns.
;;  */
(define (with-node-placed form node emit)
  (let ((span (node-span node)))
    (if (not span)
        (emit)
        (let ((outer (form-placing form)))
          (set-form-placing! form span)
          (let ((result (emit)))
            (if (eq? (form-placing form) span) (set-form-placing! form outer))
            result)))))

;; /**
;;  * Emits a call node with its source span as the emission's, so that the
;;  * statements it makes are noted as coming from it; a call with none leaves
;;  * the span of the call it is in, and its first statement may begin the
;;  * node it is in (`with-node-placed`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @param {procedure} emit - Emits it, and returns what it returns.
;;  * @returns {*} What `emit` returns.
;;  */
(define (with-call-span form node emit)
  (let ((span (call-span node)))
    (if (not span)
        (emit)
        (let ((outer (form-span form)))
          (set-form-span! form span)
          ;; The call's code comes first in any node it begins.
          (set-form-placing! form #f)
          (let ((result (emit)))
            (set-form-span! form outer)
            result)))))

;; /**
;;  * Emits code with the scope a node makes, if it makes one, as the scope it
;;  * is in (`form-scope`): a `let`'s or `letrec`'s body, an inline loop's.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The node.
;;  * @param {procedure} emit - Emits the code, and returns what it returns.
;;  * @returns {*} What `emit` returns.
;;  */
(define (with-scope-of form node emit)
  (let ((scope (scope-of-node (unit-source-scopes (form-unit form)) node)))
    (if (not scope)
        (emit)
        (let ((outer (form-scope form)))
          (set-form-scope! form scope)
          (let ((result (emit)))
            (set-form-scope! form outer)
            result)))))

;; /**
;;  * Records a local as introduced by this emission, keeping first-seen order.
;;  * @param {form} form - The emission.
;;  * @param {symbol} sym - The local.
;;  * @returns {unspecified}
;;  */
(define (declare! form sym)
  (if (not (memq sym (form-declared form)))
      (set-form-declared! form (cons sym (form-declared form)))))

;; /**
;;  * Takes the next number from the emission's counter, which names both
;;  * temporaries and nested procedures.
;;  * @param {form} form - The emission.
;;  * @returns {integer} The number.
;;  */
(define (next-number! form)
  (let ((n (form-counter form)))
    (set-form-counter! form (+ n 1))
    n))

;; /**
;;  * A fresh temporary. It is declared without `declare!`'s search of what the
;;  * emission has declared, which cannot hold it: its number is new to the
;;  * emission, and only temporaries are named `$t` and `$u`. Inside the copy of
;;  * a loop run on raw doubles or small integers it is one of the fast form's
;;  * alone (`unshared-temp!`).
;;  * @param {form} form - The emission.
;;  * @returns {symbol} Its name.
;;  */
(define (temp! form)
  (if (in-loop-copy? form)
      (unshared-temp! form)
      (let ((sym (string->symbol (string-append "$t" (number->string (next-number! form))))))
        (set-form-declared! form (cons sym (form-declared form)))
        sym)))

;; /**
;;  * A fresh temporary for code the resumable form has none of -- the copy of
;;  * a loop on raw doubles or small integers, which only the fast form runs --
;;  * named `$u` and numbered apart. A frame the fast form saves the resumable
;;  * form restores by name,
;;  * so both must number the temporaries they share alike; numbered with them,
;;  * these put every temporary after the loop out by as many, which code in
;;  * the other arm of an `if` around the loop then saved under the wrong names.
;;  * @param {form} form - The fast form's emission.
;;  * @returns {symbol} Its name.
;;  */
(define (unshared-temp! form)
  (let ((sym (string->symbol (string-append "$u" (number->string (form-unshared form))))))
    (set-form-unshared! form (+ (form-unshared form) 1))
    (set-form-declared! form (cons sym (form-declared form)))
    sym))

;; /**
;;  * A variable of the copy of a loop's own, for a local the copy holds as a
;;  * raw double or a small integer: named as the local is, with a suffix --
;;  * `i_small`, `x_double` -- or the first of that with a further suffix that
;;  * is not yet taken, so that a debugger shows what it holds. JavaScriptCore
;;  * predicts a variable's type from every use of it, so a variable the copy
;;  * shared with the ordinary loop, which holds the same local boxed or as any
;;  * exact integer, was taken for either there: the copy's test at the head of
;;  * an iteration made `sum` in benchmarks/r7rs/src 3.2 times as long wherever
;;  * JavaScriptCore inlined the loop into its caller, in Safari as on the
;;  * shell. The resumable form has no copy, and so none of these.
;;  * @param {form} form - The emission.
;;  * @param {symbol} local - The local.
;;  * @param {string} suffix - `"_small"` or `"_double"`.
;;  * @returns {string} The variable's name.
;;  */
(define (copy-variable! form local suffix)
  (let* ((names (function-names (form-unit form) (form-ir form)))
         (name (untaken-name names (string-append (local-name names local) suffix))))
    (weak-table-set! (local-names-taken names) (string->symbol name) #t)
    (declare! form (string->symbol name))
    name))

;; /**
;;  * A fresh temporary that one expression writes and then reads, with no call
;;  * between that could suspend the procedure, so that no frame ever needs it.
;;  * It is text in the expression rather than a local: liveness sees no write
;;  * inside an expression, so as a local it would be live, and saved, at every
;;  * call before it -- in a loop, at every call in every arm.
;;  * @param {form} form - The emission.
;;  * @returns {string} Its name.
;;  */
(define (scratch! form) (symbol->string (temp! form)))

;; /**
;;  * The name and position of the next procedure nested directly in this one.
;;  * The name spells out where it sits -- `$fn2_0` is the first inside the
;;  * third inside the outermost -- which makes it unique in the unit without a
;;  * shared counter. It must be: a procedure refers to its own resumable form
;;  * by name, and a nested name that collided with its parent's would shadow it.
;;  * @param {form} form - The emission.
;;  * @returns {pair} (name . path).
;;  */
(define (nested-name! form)
  (let* ((index (number->string (next-number! form)))
         (path (if (string=? (form-path form) "") index
                   (string-append (form-path form) "_" index))))
    (cons (string-append "$fn" path) path)))

;; /**
;;  * The statements a thunk emits, collected apart from the emission's own and
;;  * returned in order. The fast form emits the branches of a JavaScript `if`
;;  * this way.
;;  * @param {form} form - The emission.
;;  * @param {procedure} thunk - Emits the statements.
;;  * @returns {list} The statements.
;;  */
(define (collect-statements form thunk)
  (let ((saved (form-out form))
        (placing (form-placing form)))
    ;; The statement the collected ones go into, emitted after them, is what
    ;; begins the node being placed, if any is.
    (set-form-out! form '())
    (set-form-placing! form #f)
    (thunk)
    (let ((collected (reverse (form-out form))))
      (set-form-out! form saved)
      (set-form-placing! form placing)
      collected)))

;; --- Locals ----------------------------------------------------------------

(define (boxed-local? form name) (boxed? (plan-of form) name))

;; /**
;;  * An expression reading a local; a boxed one is read through its box, and a
;;  * rest parameter not yet made a list is made one (`rest-list`).
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed local.
;;  * @returns {list} The expression.
;;  */
(define (read-local form name)
  (cond ((boxed-local? form name) (js (js-local form name) "[0]"))
        ((eq? name (form-lazy-rest form)) (rest-list form))
        (else (js (js-local form name)))))

;; /**
;;  * The statement binding a local to its first value. A boxed local's box is
;;  * made here, so every reader -- a closure, a resumed frame -- reaches it.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed local.
;;  * @param {list} value - Its value.
;;  * @returns {list} The statement.
;;  */
(define (bind-local form name value)
  (declare! form (js-local form name))
  (list 'assign (js (js-local form name))
        (if (boxed-local? form name) (js "[" value "]") value)))

;; /**
;;  * Makes the boxes for the internal definitions in a body, before any of it
;;  * runs. A procedure defined earlier in a body can refer to one defined later,
;;  * so it has to be handed something that will hold that procedure once the
;;  * later definition runs. Only names some nested procedure refers to are
;;  * boxed, so an ordinary internal helper stays a plain variable. A loop that
;;  * stands for a fresh call makes them again each iteration.
;;  * @param {form} form - The emission.
;;  * @param {list} body - The body.
;;  * @returns {unspecified}
;;  */
(define (emit-define-boxes! form body)
  (for-each (lambda (def)
              (let ((name (cadr def)))
                (if (boxed-local? form name)
                    (begin (declare! form (js-local form name))
                           (emit! form (list 'assign (js (js-local form name)) (js "[undefined]")))))))
            (definitions-in body)))

;; /**
;;  * The internal definitions in a procedure's own body -- in any branch, but
;;  * not inside a nested procedure, which makes its own.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The `define` nodes.
;;  */
(define (definitions-in node)
  (case (car node)
    ((lambda) '())
    ((define) (cons node (definitions-in (caddr node))))
    (else (append-map definitions-in (ir-children node)))))

;; ---------------------------------------------------------------------------
;; Expressions
;; ---------------------------------------------------------------------------

;; /**
;;  * Emits an IR node whose value is wanted, returning an expression for it,
;;  * its code placed at its span (`with-node-placed`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-value! form node)
  (with-node-placed form node (lambda () (emit-value-of! form node))))

;; /**
;;  * Emits an IR node whose value is wanted (`emit-value!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-value-of! form node)
  (case (car node)
    ((const) (js (constant (form-unit form) (cadr node))))
    ((local) (if (memq (cadr node) (form-doubles form))
                 (js "R.inexactReal(" (js-local form (cadr node)) ")")
                 (read-local form (cadr node))))
    ;; Read through its cell on every reference, because a top-level binding
    ;; can be redefined after this code was compiled -- by the REPL running it,
    ;; for one.
    ((global) (js (global-read (form-unit form) (cadr node))))
    ((lambda) (emit-closure! form node))
    ((set) (emit-assignment! form node))
    ((define) (emit-definition! form node))
    ((seq) (fold (lambda (expr last) (emit-value! form expr)) (js "undefined") (cadr node)))
    ((if) (if (twin? form) (emit-twin-value-if! form node) (emit-value-if! form node)))
    ;; A `let`'s body, and a `letrec`'s bindings and body, are in its block.
    ((let)
     (declare! form (js-local form (cadr node)))
     (if (double-let? form node)
         (with-double form (cadr node) (caddr node)
           (lambda () (with-scope-of form node (lambda () (emit-value! form (cadddr node))))))
         (let ((init (emit-value! form (caddr node))))
           (emit! form (bind-local form (cadr node) init))
           (with-scope-of form node (lambda () (emit-value! form (cadddr node)))))))
    ((letrec)
     (cond ((letrec-placed? node)
            (let ((result (temp! form)))
              (emit-inline-loop! form node result)
              (js result)))
           ((letrec-lifted? node) (emit-lifted-loop! form node))
           (else
            (with-scope-of form node
              (lambda ()
                (emit-letrec-bindings! form node)
                (emit-value! form (cadddr node)))))))
    ((capture) (emit-capture! form node))
    ((escape) (emit-escape! form node))
    ((call) (with-call-span form node (lambda () (or (emit-inline! form node) (emit-call! form node)))))
    (else (error "emit: cannot emit IR node" (car node)))))

;; /**
;;  * Emits operands, left to right, each settled before any after it can
;;  * change what it reads.
;;  *
;;  * A call's value is a statement and a temporary, but a global read, a boxed
;;  * local's read or a sequence's last expression is an expression, written into
;;  * the call that uses it -- and so evaluated after every operand to its right.
;;  * If one of those assigns what it reads, the operand sees the new value:
;;  * `(list g (f))`, with `f` assigning `g`, was `(5 10)` compiled where the
;;  * interpreter says `(0 10)`. R7RS leaves the order unspecified, so both are
;;  * Scheme; but the interpreter is the reference semantics, and a program that
;;  * depended on the order would change its answer when compiled. So such an
;;  * operand goes into a temporary first, when an operand after it could have
;;  * an effect at all -- anything but a literal, a variable or a lambda. A
;;  * literal and an unassigned local are left alone, since nothing can change
;;  * them.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} nodes - The operands' IR nodes, in order.
;;  * @returns {list} Their expressions.
;;  */
(define (emit-operands! form nodes)
  (let loop ((nodes nodes) (acc '()))
    (if (null? nodes)
        (reverse acc)
        (let ((expr (emit-value! form (car nodes))))
          (loop (cdr nodes)
                (cons (if (and (not (repeatable? expr)) (any effectful? (cdr nodes)))
                          (let ((t (temp! form)))
                            (emit! form (list 'assign (js t) expr))
                            (js t))
                          expr)
                      acc))))))

;; /**
;;  * Whether evaluating an IR node could change what another reads: anything
;;  * but a literal, a variable read or the making of a procedure.
;;  * @param {list} node - The node.
;;  * @returns {boolean}
;;  */
(define (effectful? node)
  (not (memq (car node) '(const local global lambda))))

;; /**
;;  * Creates a nested procedure by calling its factory with its free variables.
;;  *
;;  * One with none is made once, the first time it is needed, and the same
;;  * procedure given each time after: every procedure its factory makes
;;  * would do the same, so making another each time the code runs -- a
;;  * lambda written in a loop, or in a procedure called often -- only costs
;;  * the allocation, which R7RS leaves an implementation free to skip, since
;;  * whether two such procedures are `eqv?` is unspecified (6.1). It is kept
;;  * on the factory, which the unit's resumable forms share, made with it or
;;  * later (`late-twin-code`).
;;  * @param {form} form - The emission.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} The expression holding the procedure.
;;  */
(define (emit-closure! form lam)
  (let* ((named (nested-name! form))
         (factory (factory-for! (form-unit form) (car named) (cdr named) lam))
         (args (map (lambda (v) (js-local form v)) (plan-free-of (plan-of form) lam)))
         (result (temp! form)))
    (emit! form (list 'assign (js result)
                      (if (null? args)
                          (js "(" factory ".$one ??= " factory "())")
                          (js factory "(" (join-exprs (map js args) ", ") ")"))))
    (js result)))

;; /**
;;  * Emits a call to a lifted value-position loop (`inline-loop?` in ir.scm).
;;  * Evaluates the entry arguments left to right, then calls the flat unit-level
;;  * helper directly with its free variables followed by the entry arguments.
;;  * When the helper can suspend or return a pending tail call, the call site
;;  * records stack room and ends as a call does (`settle-call!`); a
;;  * pure helper is called directly with none of that protocol.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `letrec` IR node marked `lifted`.
;;  * @returns {list} The expression holding the loop's value.
;;  */
(define (emit-lifted-loop! form node)
  (let* ((lam (car (caddr node)))
         (entries (caddr (cadddr node)))
         (entry (emit-operands! form entries))
         (named (nested-name! form))
         (helper (lifted-loop-for! (form-unit form) (car named) (cdr named) lam))
         (free (map (lambda (v) (js (js-local form v))) (plan-free-of (plan-of form) lam)))
         (arglist (join-exprs (append free entry) ", "))
         (result (temp! form)))
    (if (weak-table-ref lifted-suspends lam)
        (begin
          (set-form-depth! form 'call)
          (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;")))
          (emit! form (list 'assign (js result) (js helper "(" arglist ")")))
          (settle-call! form node result))
        (emit! form (list 'assign (js result) (js helper "(" arglist ")"))))
    (js result)))

;; /**
;;  * Expressions joined by a separator, as one expression.
;;  * @param {list} exprs - The expressions.
;;  * @param {string} separator - The separator.
;;  * @returns {list} The expression.
;;  */
(define (join-exprs exprs separator)
  (if (null? exprs)
      '()
      (fold (lambda (e acc) (js acc separator e)) (car exprs) (cdr exprs))))

;; /**
;;  * Emits `set!`, whose value is unspecified. A global is assigned through
;;  * its assigner, made on the first assignment and kept by the unit
;;  * (`global-accessors`), which finds the frame holding it and its cell once
;;  * rather than on every assignment.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `set` IR node.
;;  * @returns {list} The expression for its value.
;;  */
(define (emit-assignment! form node)
  (let* ((value (emit-value! form (cadddr node)))
         (name (cadr node))
         (u (form-unit form)))
    (emit! form (if (caddr node)
                    (list 'assign (read-local form name) value)
                    (let ((i (global-index u name)))
                      (list 'eval (js "(S" i " ?? A" i "())(" value ")")))))
    (js "undefined")))

;; /**
;;  * The globals a unit assigns.
;;  * @param {list} ir - The unit's top-level lambda IR node.
;;  * @returns {list} The globals, as symbols, each once.
;;  */
(define (assigned-globals ir)
  (delete-duplicates (filter-map (lambda (node) (and (not (caddr node)) (cadr node)))
                                 (ir-find (tagged? 'set) ir))
                     eq?))

;; /**
;;  * Emits an internal definition. A boxed name's box already exists -- made
;;  * at the head of the body, since something defined earlier may hold it --
;;  * so the definition fills it rather than making one.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `define` IR node.
;;  * @returns {list} The expression for its value.
;;  */
(define (emit-definition! form node)
  (let ((name (cadr node)))
    (if (boxed-local? form name)
        (begin
          (declare! form (js-local form name))
          (let ((value (emit-value! form (caddr node))))
            (emit! form (list 'assign (js (js-local form name) "[0]") value))))
        (let ((value (emit-value! form (caddr node))))
          (emit! form (bind-local form name value))))
    (js "undefined")))

;; /**
;;  * Emits a `letrec` group's bindings.
;;  *
;;  * Every name is declared, and every boxed name's box made, before any
;;  * initializer, so an initializer can refer to a sibling in either order: a
;;  * name a sibling refers to is boxed exactly so that the sibling, built first,
;;  * can be handed something that will hold it later. Every initializer is a
;;  * lambda, so their order is unobservable.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-letrec-bindings! form node)
  (let ((names (cadr node)))
    (for-each (lambda (name) (declare! form (js-local form name))) names)
    (for-each (lambda (name)
                (if (boxed-local? form name)
                    (emit! form (list 'assign (js (js-local form name)) (js "[undefined]")))))
              names)
    (for-each (lambda (name init)
                (let ((value (emit-value! form init)))
                  (emit! form (list 'assign
                                    (if (boxed-local? form name)
                                        (js (js-local form name) "[0]")
                                        (js (js-local form name)))
                                    value))))
              names (caddr node))))

;; /**
;;  * Emits an `if` whose value is wanted, in the fast form: a JavaScript `if`
;;  * assigning a temporary in each branch.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {list} The expression holding its value.
;;  */
;; ---------------------------------------------------------------------------
;; Case dispatch: switch jump tables, character code-point ranges & disjunctions
;; ---------------------------------------------------------------------------
;;
;; R7RS `case` expands in `(scheme control)` into a nested chain of `if`s whose
;; tests are disjunctions of `(eqv? key 'datum)` on the same immutable local
;; `key`. When `eqv?` is a fixed primitive in this unit and every datum tests
;; by identity (`eqv-by-identity?`):
;;   - Character dispatches emit either a compact code-point range test (for a
;;     single contiguous clause such as `#\0..#\9`) or `switch (k instanceof
;;     R.Char ? k.codePoint : -1)` with integer labels (compiling to a single
;;     V8 jump table with zero body duplication).
;;   - Exact 32-bit integer dispatches emit `switch (typeof k === 'number' ? k
;;     : NaN)` with integer labels (rejecting boxed `Flonum`s and `BigInt`s).
;;   - Large symbol dispatches (>= 24 datums) emit a unit-level `Map` from
;;     interned symbol to dense clause index followed by an integer `switch` in
;;     the fast form, and `switch (k)` against `K[i]` in the resumable twin.
;;   - Smaller multi-datum `eqv?` tests collapse their nested test `if`s into a
;;     single `||` expression with no intermediate temporaries.

;; /**
;;  * Matches `(call (global eqv?) (a b))` where `eqv?` is a fixed primitive in
;;  * `u`, one operand is an unboxed local `(var k)`, and the other is a constant
;;  * satisfying `eqv-by-identity?`.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - An IR node.
;;  * @returns {pair|boolean} `(local-sym . datum)` or #f.
;;  */
(define (eqv-datum-test u node)
  (and (eq? (car node) 'call)
       (let ((fn (cadr node))
             (args (caddr node)))
         (and (= (length args) 2)
              (eq? (guarded-primitive u fn) 'eqv?)
              (not (primitive-guard u (cadr fn)))
              (let ((a (car args)) (b (cadr args)))
                (cond ((and (eq? (car a) 'local) (eqv-by-identity? b)) (cons (cadr a) (cadr b)))
                      ((and (eq? (car b) 'local) (eqv-by-identity? a)) (cons (cadr b) (cadr a)))
                      (else #f)))))))

;; /**
;;  * Extracts `(local-sym . datums)` from an `eqv?` test or nested `case` `"any"`
;;  * disjunction `(if (eqv? k 'd1) #t (if (eqv? k 'd2) #t ...))` on the same
;;  * local variable.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - Test IR node.
;;  * @returns {pair|boolean} `(local-sym . datums)` or #f.
;;  */
(define (extract-eqv-clause u node)
  (let ((single (eqv-datum-test u node)))
    (if single
        (list (car single) (cdr single))
        (and (eq? (car node) 'if)
             (let ((head (eqv-datum-test u (cadr node)))
                   (then (caddr node)))
               (and head
                    (eq? (car then) 'const)
                    (eq? (cadr then) #t)
                    (let ((rest (extract-eqv-clause u (cadddr node))))
                      (and rest
                           (eq? (car rest) (car head))
                           (cons (car head) (cons (cdr head) (cdr rest)))))))))))

;; /**
;;  * Whether a value is an exact 32-bit signed integer (safe for JS `switch`
;;  * integer labels).
;;  * @param {*} x
;;  * @returns {boolean}
;;  */
(define (switch-int32? x)
  (and (exact-integer? x) (<= -2147483648 x 2147483647)))

;; /**
;;  * Collects a chain of `if` nodes dispatching on the same local via fixed
;;  * `eqv?` tests, deduplicating datums so R7RS first-clause-wins semantics hold.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - Outer `if` IR node.
;;  * @returns {list|boolean} `(key-sym clauses default-node)` or #f.
;;  */
(define (collect-case-chain u node)
  (let ((first (and (eq? (car node) 'if) (extract-eqv-clause u (cadr node)))))
    (and first
         (let ((key (car first)))
           (let loop ((cur node) (seen '()) (clauses '()))
             (let ((matched (and (eq? (car cur) 'if) (extract-eqv-clause u (cadr cur)))))
               (if (and matched (eq? (car matched) key))
                   (let* ((fresh (let keep ((ds (cdr matched)) (seen seen) (acc '()))
                                   (if (null? ds)
                                       (cons (reverse acc) seen)
                                       (let ((d (car ds)))
                                         (if (memv d seen)
                                             (keep (cdr ds) seen acc)
                                             (keep (cdr ds) (cons d seen) (cons d acc)))))))
                          (ds (car fresh))
                          (seen2 (cdr fresh)))
                     (loop (cadddr cur) seen2
                           (if (pair? ds) (cons (cons ds (caddr cur)) clauses) clauses)))
                   (and (pair? clauses)
                        (list key (reverse clauses) cur)))))))))

;; /**
;;  * Sorts unique integers and groups them into contiguous `(lo . hi)` runs.
;;  * @param {list} nums - Distinct exact integers.
;;  * @returns {list} Pairs `(lo . hi)` in ascending order.
;;  */
(define (integer-runs nums)
  (define (insert x sorted)
    (cond ((null? sorted) (list x))
          ((< x (car sorted)) (cons x sorted))
          (else (cons (car sorted) (insert x (cdr sorted))))))
  (let ((sorted (fold insert '() nums)))
    (let group ((xs (cdr sorted)) (lo (car sorted)) (hi (car sorted)) (acc '()))
      (cond ((null? xs) (reverse (cons (cons lo hi) acc)))
            ((= (car xs) (+ hi 1)) (group (cdr xs) lo (car xs) acc))
            (else (group (cdr xs) (car xs) (car xs) (cons (cons lo hi) acc)))))))

;; /**
;;  * Decides how a collected `case` chain should compile:
;;  *   - `(char-range key-sym runs body default)` for a single character clause
;;  *     compressing to <= 2 runs containing a run of length >= 4;
;;  *   - `(char-switch key-sym clauses default)` for >= 3 character datums;
;;  *   - `(int-switch key-sym clauses default)` for >= 3 32-bit exact integers;
;;  *   - `(sym-map-switch key-sym clauses default)` for >= 24 symbol datums;
;;  *   - #f otherwise.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - Outer `if` IR node.
;;  * @returns {list|boolean}
;;  */
(define (plan-case-dispatch u node)
  (let ((chain (collect-case-chain u node)))
    (and chain
         (let* ((key (car chain))
                (clauses (cadr chain))
                (default (caddr chain))
                (all-datums (append-map car clauses))
                (total (length all-datums)))
           (cond
             ((and (>= total 3) (every char? all-datums))
              (if (= (length clauses) 1)
                  (let ((runs (integer-runs (map char->integer all-datums))))
                    (if (and (<= (length runs) 2)
                             (any (lambda (r) (>= (- (cdr r) (car r)) 3)) runs))
                        (list 'char-range key runs (cdar clauses) default)
                        (list 'char-switch key clauses default)))
                  (list 'char-switch key clauses default)))
             ((and (>= total 3) (every switch-int32? all-datums))
              (list 'int-switch key clauses default))
             ((and (>= total 24) (every symbol? all-datums))
              (list 'sym-map-switch key clauses default))
             (else #f))))))

;; /**
;;  * Builds the JavaScript switch expression and per-clause label lists for a
;;  * planned switch dispatch (`char-switch`, `int-switch`, or `sym-map-switch`).
;;  * @param {form} form - The emission (fast or twin).
;;  * @param {list} plan - From `plan-case-dispatch`.
;;  * @returns {pair} `(switch-expr . labelled-clauses)` where each entry is
;;  *   `(labels-list . body-node)`.
;;  */
(define (switch-dispatch-parts form plan)
  (let* ((kind (car plan))
         (key-expr (read-local form (cadr plan)))
         (clauses (caddr plan))
         (u (form-unit form)))
    (case kind
      ((char-switch)
       (cons (js "(" key-expr " instanceof R.Char ? " key-expr ".codePoint : -1)")
             (map (lambda (c)
                    (cons (map (lambda (ch) (number->string (char->integer ch))) (car c))
                          (cdr c)))
                  clauses)))
      ((int-switch)
       (cons (js "(typeof " key-expr " === 'number' ? " key-expr " : NaN)")
             (map (lambda (c)
                    (cons (map number->string (car c)) (cdr c)))
                  clauses)))
      ((sym-map-switch)
       (if (twin? form)
           (cons key-expr
                 (map (lambda (c)
                        (cons (map (lambda (sym) (constant u sym)) (car c)) (cdr c)))
                      clauses))
           (let* ((table-name (string-append "$sw" (number->string (length (unit-factories u)))))
                  (indexed (let loop ((cs clauses) (i 0) (pairs '()) (arms '()))
                             (if (null? cs)
                                 (cons (reverse pairs) (reverse arms))
                                 (let* ((ds (caar cs))
                                        (idx (number->string i))
                                        (ps (map (lambda (sym)
                                                   (string-append "[" (constant u sym) ", " idx "]"))
                                                 ds)))
                                   (loop (cdr cs) (+ i 1)
                                         (append (reverse ps) pairs)
                                         (cons (cons (list idx) (cdar cs)) arms)))))))
             (set-unit-factories!
               u (cons (list (string-append "const " table-name " = new Map(["
                                            (string-join (car indexed) ", ") "]);"))
                       (unit-factories u)))
             (cons (js table-name ".get(" key-expr ")")
                   (cdr indexed))))))))

;; /**
;;  * Builds the compact JavaScript boolean expression for a `char-range` plan.
;;  * @param {form} form - The emission.
;;  * @param {symbol} key - Local variable.
;;  * @param {list} runs - Contiguous `(lo . hi)` code-point runs.
;;  * @returns {list} JS expression.
;;  */
(define (char-range-expr form key runs)
  (let* ((k (read-local form key))
         (parts (map (lambda (r)
                       (let ((lo (number->string (car r)))
                             (hi (number->string (cdr r))))
                         (if (= (car r) (cdr r))
                             (js k ".codePoint === " lo)
                             (js "(" k ".codePoint >= " lo " && " k ".codePoint <= " hi ")"))))
                     runs))
         (check (fold (lambda (p acc) (js acc " || " p)) (car parts) (cdr parts))))
    (js "(" k " instanceof R.Char && (" check "))")))

;; /**
;;  * If `test-node` is a multi-datum `eqv?` disjunction on one local (from `case`
;;  * with fixed `eqv?`), returns a single flat `||` JavaScript expression with no
;;  * intermediate temporaries; otherwise `#f`.
;;  * @param {form} form - The emission.
;;  * @param {list} test-node - The `if` test IR node.
;;  * @returns {list|boolean}
;;  */
(define (collapsed-eqv-test form test-node)
  (and (eq? (car test-node) 'if)
       (let ((matched (extract-eqv-clause (form-unit form) test-node)))
         (and matched
              (>= (length (cdr matched)) 2)
              (let* ((u (form-unit form))
                     (k (read-local form (car matched)))
                     (checks (map (lambda (d) (js k " === " (constant u d)))
                                  (delete-duplicates (cdr matched) eqv?))))
                (js "(" (fold (lambda (e acc) (js acc " || " e)) (car checks) (cdr checks)) ")"))))))

;; /**
;;  * Emits an `if` whose value is wanted, as a JavaScript `if` (or `switch` for
;;  * qualifying `case` chains) assigning a temporary in each branch.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {list} The expression holding its value.
;;  */
(define (emit-value-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (result (temp! form))
              (arm (lambda (branch)
                     (collect-statements form
                       (lambda ()
                         (let ((value (emit-value! form branch)))
                           (emit! form (list 'assign (js result) value)))))))
              (then (arm (cadddr plan)))
              (other (arm (car (cddddr plan)))))
         (emit! form (list 'if test then other))
         (js result)))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (result (temp! form))
              (arm (lambda (branch)
                     (collect-statements form
                       (lambda ()
                         (let ((value (emit-value! form branch)))
                           (emit! form (list 'assign (js result) value)))))))
              (cases (map (lambda (c) (cons (car c) (arm (cdr c)))) (cdr parts)))
              (other (arm (cadddr plan))))
         (emit! form (list 'switch (car parts) cases other))
         (js result)))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (result (temp! form))
              (arm (lambda (branch)
                     (collect-statements form
                       (lambda ()
                         (let ((value (emit-value! form branch)))
                           (emit! form (list 'assign (js result) value)))))))
              (then (arm (caddr node)))
              (other (arm (cadddr node))))
         (emit! form (list 'if test then other))
         (js result))))))

;; /**
;;  * Attempts to expand a call to a primitive inline, returning #f when the
;;  * call is not one: the operator must be a global with an expansion at this
;;  * argument count, bound to its primitive when this was compiled.
;;  *
;;  * The expansion is guarded on the binding, since Scheme allows the
;;  * primitive to be redefined afterwards: it is used while the primitive's
;;  * cell says the name has never been rebound, or failing that while the
;;  * binding is the primitive anyway, and otherwise the call goes to whatever
;;  * the name is bound to now. Operands are evaluated into temporaries first,
;;  * since an expansion may mention one more than once.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-inline! form node)
  (or (cond ((or (and (pair? (form-smalls form)) (emit-small-inline form node))
                 (and (pair? (form-doubles form)) (emit-double-inline form node)))
             ;; In a statement of its own, placed at the call, as the other
             ;; expansions' values are: a debugger stepping through the copy
             ;; of a loop stops at each, as in the ordinary loop.
             => (lambda (expression)
                  (let ((result (temp! form)))
                    (emit! form (list 'assign (js result) expression))
                    ;; A comparison's value here is a JavaScript boolean,
                    ;; which an `if` tests as it is (`boolean-test?`).
                    (if (memq (inlined-operator form node) '(< > <= >= =))
                        (set-form-booleans! form (cons result (form-booleans form))))
                    (js result))))
            (else #f))
      (emit-rest-view! form node)
      (emit-plain-runtime-call! form node)
      (emit-argument-check! form node)
      (emit-value-read! form node)
      (emit-guarded-inline! form node)
      (emit-folded-arithmetic! form node)
      (emit-record-access! form node)))

;; /**
;;  * The procedures of the runtime's the lowering calls that are called as
;;  * JavaScript calls a function (`runtime-globals`): each returns a value,
;;  * and never calls Scheme, captures or returns a pending tail call, so a
;;  * call of one needs nothing a call of a procedure does (`emit-call!`) -- no
;;  * test of the callee, no room stored, no place to suspend. Two read the
;;  * receiver: a lambda that reads `this` calls one as it is entered, and the
;;  * other at each read (`receiver-binding`, `receiver-read` in ir.scm), so
;;  * each read of a field of a `define-class` method's object made both
;;  * through the whole protocol of a call. The others take a producer's
;;  * values apart for a consumer run where it is written
;;  * (`lower-values-in-place` in ir.scm), as many times as a `let-values`
;;  * runs.
;;  */
(define plain-runtime-globals
  '(%this-at %this-of %single-value %spread-values %values-from %values->list))

;; /**
;;  * A call of one of `plain-runtime-globals`, as a JavaScript call, or #f
;;  * for any other call (`emit-inline!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-plain-runtime-call! form node)
  (let ((fn (cadr node)))
    (and (eq? (car fn) 'global)
         (memq (cadr fn) plain-runtime-globals)
         (let ((operands (emit-operands! form (caddr node)))
               (result (temp! form)))
           (emit! form (list 'assign (js result)
                             (js (global-read (form-unit form) (cadr fn))
                                 "(" (join-exprs operands ", ") ")")))
           (js result)))))

;; /**
;;  * The lowering's check that an operand of `call-with-values` is a procedure
;;  * (`lower-call-with-values` in ir.scm), inline, or #f for any other call
;;  * (`emit-inline!`): a statement that passes an operand that is a function,
;;  * as every procedure is, and otherwise has the runtime report it, naming
;;  * the operand as the primitive does. Not a call, so it is no call site,
;;  * with no resume point; and not guarded, since what it reads is the
;;  * runtime's.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the operand, or #f.
;;  */
(define (emit-argument-check! form node)
  (let ((fn (cadr node)))
    (and (eq? (car fn) 'global)
         (eq? (cadr fn) '%call-with-values-argument)
         (let* ((args (caddr node))
                (value (emit-repeatable! form (car args)))
                ;; Which operand, a constant the lowering wrote.
                (position (cadr (cadr args))))
           (emit! form (list 'raw (js "if (typeof " value " !== 'function') "
                                      (global-read (form-unit form) '%call-with-values-argument)
                                      "(" value ", " (number->string position) ");")))
           value))))

;; /**
;;  * A read of one of a producer's values from their array, which the
;;  * lowering's spreading of them into a consumer's parameters makes
;;  * (`lower-values-in-place` in ir.scm), inline, or #f for any other call
;;  * (`emit-inline!`): an element of the array `R.spreadValues` checked holds
;;  * as many as the consumer takes, which nothing changes, at a position the
;;  * lowering wrote as a constant.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-value-read! form node)
  (let ((fn (cadr node)))
    (and (eq? (car fn) 'global)
         (eq? (cadr fn) '%value-at)
         (let ((args (caddr node)))
           (js (emit-repeatable! form (car args)) "[" (number->string (cadr (cadr args))) "]")))))

;; /**
;;  * An inline expansion of a call to a primitive whose binding is guarded, or
;;  * #f (`emit-inline!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-guarded-inline! form node)
  (let* ((fn (cadr node))
         (u (form-unit form))
         (entry (and (eq? (car fn) 'global)
                     (memq (cadr fn) (unit-guarded u))
                     (inline-expansion (global-written-name (unit-library-globals u) (cadr fn))
                                       (caddr node)))))
    (and entry
         (let* ((operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) (caddr node)))
                (index (global-index u (cadr fn)))
                (read (global-read u (cadr fn)))
                (shape ((caddr entry) operands))
                (fast (let ((value (cadddr entry)))
                        (cond ((symbol? value)
                               (js (runtime form value) "(" (join-exprs operands ", ") ")"))
                              ((pair? value)
                               ((cdr value) operands (and (car value) (runtime form (car value))) (caddr node)))
                              (else (value operands)))))
                (binding (primitive-guard u (cadr fn)))
                (test (cond ((and binding shape) (js binding " && (" shape ")"))
                            (binding binding)
                            (shape shape)
                            (else #f)))
                (result (temp! form))
                (site? (call-site-expansion? entry)))
           ;; A call site stores the room it leaves, as a call does
           ;; (`emit-call!`), and is a place to suspend: what the binding is
           ;; called with otherwise answers with a value, settled.
           (when site?
             (set-form-depth! form 'call)
             (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;"))))
           (emit! form (list 'assign (js result)
                             (if test
                                 (js test " ? (" fast ") : R.callBinding(" read ", ["
                                     (join-exprs operands ", ") "])")
                                 (js "(" fast ")"))))
           ;; What the call answers with is settled and suspended on as a
           ;; call's (`settle-call!`): a pending tail call, from a procedure
           ;; `apply` calls; the sentinel, from anything a site calls.
           (when site? (settle-call! form node result))
           (js result)))))

;; /**
;;  * `+`, `-` or `*` of more than two operands, inline where every operand is
;;  * a JavaScript number or an inexact integer's box: the two-operand
;;  * expansion folded from the left, as the primitive folds, each partial
;;  * result in a temporary; or #f (`emit-inline!`).
;;  *
;;  * Called, the primitive takes its operands as a rest array and applies a
;;  * function of its own to each pair, at one site every caller in the process
;;  * shares, so V8 inlines that function there only where nothing else in the
;;  * process has called the primitive: `nucleic`, whose transforms sum three
;;  * and four products, ran 1.19 times faster built ahead of time and 1.29
;;  * times compiled in the process with its sums written out two operands at
;;  * a time (`benchmarks/results/up-front-gap-2026-11-28/`).
;;  *
;;  * A box is an inexact real whose value is an integer, so it comes of
;;  * arithmetic on inexact reals that are not: `(* 2. x)` is one where `x` is
;;  * 1.5, and with only JavaScript numbers taken, `(+ (* x x) (* 2. x) 1.)`
;;  * took the call, 1.75 times slower than the call it replaced; taking
;;  * boxes, it is 1.69 times faster than that call, and `ray`, whose sums of
;;  * products meet them, 1.06-1.13, for `nucleic` 1.03-1.05 slower than with
;;  * the smaller test. A step sends a box, as any operand it has no operator
;;  * for, to the runtime's operation, which takes every number.
;;  *
;;  * Where an operand is neither -- a BigInt, a rational, a complex number or
;;  * a wrong type -- or the name no longer the primitive's, the call is the
;;  * primitive's with every operand, so its value is as called, and an error
;;  * names a wrong operand by its place among all of them: no step meets a
;;  * wrong type. A constant operand that is no number is left to the call.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-folded-arithmetic! form node)
  (let* ((fn (cadr node))
         (u (form-unit form))
         (args (caddr node))
         (name (and (> (length args) 2) (guarded-primitive u fn)))
         (entry (and (memq name '(+ - * min max)) (inline-expansion name (list (car args) (cadr args))))))
    (and entry
         (every (lambda (arg)
                  (or (not (eq? (car arg) 'const))
                      (if (memq name '(min max)) (real? (cadr arg)) (number? (cadr arg)))))
                args)
         (let* ((operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) args))
                (value (cadddr entry))
                (helper (runtime form (car value)))
                (step (lambda (a b a-node b-node) ((cdr value) (list a b) helper (list a-node b-node))))
                (numbers (filter-map (lambda (op arg)
                                       (and (not (eq? (car arg) 'const))
                                            (js "(typeof " op " === 'number' || " op " instanceof R.Flonum)")))
                                     operands args))
                (binding (primitive-guard u (cadr fn)))
                (test (all-of (append (if binding (list (js binding)) '()) numbers)))
                (result (temp! form))
                (fold! (lambda ()
                         ;; A partial result's node is no constant, so each
                         ;; step tests it as it would a variable.
                         (let loop ((acc (car operands)) (acc-node (car args))
                                    (rest (cdr operands)) (nodes (cdr args)))
                           (let ((e (step acc (car rest) acc-node (car nodes))))
                             (if (null? (cdr rest))
                                 (emit! form (list 'assign (js result) e))
                                 (let ((partial (temp! form)))
                                   (emit! form (list 'assign (js partial) e))
                                   (loop (js partial) '(partial) (cdr rest) (cdr nodes))))))))
                (call! (lambda ()
                         (emit! form (list 'assign (js result)
                                           (js "R.callBinding(" (global-read u (cadr fn)) ", ["
                                               (join-exprs operands ", ") "])"))))))
           (cond ((and (not binding) (null? numbers)) (fold!))
                 ;; The twin's statements are blocks a liveness of its own
                 ;; reads (`check-frames!`): an arm is a block, as for an
                 ;; `if` whose value is wanted (`emit-twin-value-if!`).
                 ((twin? form)
                  (let ((then (new-block! form))
                        (other (new-block! form))
                        (join (new-block! form)))
                    (emit! form (list 'branch test then other))
                    (switch-to! form then)
                    (fold!)
                    (emit! form (list 'goto join))
                    (switch-to! form other)
                    (call!)
                    (emit! form (list 'goto join))
                    (switch-to! form join)))
                 (else (emit! form (list 'if test (collect-statements form fold!) (collect-statements form call!)))))
           (js result)))))

;; /**
;;  * The test that a guarded global still holds its primitive, as JavaScript:
;;  * its cell's note that nothing anywhere has bound the name to anything
;;  * else, or else its value compared with the primitive; or #f for a global
;;  * whose binding nothing can change where the code will run (`unit-fixed`).
;;  * @param {unit} u - The unit.
;;  * @param {symbol} g - The global.
;;  * @returns {string|boolean}
;;  */
(define (primitive-guard u g)
  (and (not (memq g (unit-fixed u)))
       (let ((i (global-index u g)))
         (js "(W" i ".intact || " (global-read u g) " === P" i ")"))))

;; /**
;;  * Emits an operand an inline expansion reads, as an expression it may read
;;  * more than once: a temporary holding it, unless it is one already.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The operand's IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-repeatable! form node)
  (let ((value (emit-value! form node)))
    (if (repeatable? value)
        value
        (let ((t (temp! form)))
          (emit! form (list 'assign (js t) value))
          (js t)))))

;; ---------------------------------------------------------------------------
;; Records
;; ---------------------------------------------------------------------------
;;
;; Every record accessor is one function, made over a field's name, so the
;; read inside it, of a property named as it runs, is one site for every
;; record type and field there is, which V8 reads by hashing: a call of one
;; cost compiled code 10 ns, a modifier's 11, where `car`'s field read costs
;; 3 (`run_codegen.js`'s `records` group). A constructor is worse: it took its
;; arguments as an array, and the record type's class, one function for every
;; type, set each field by a name it read from a list, so that a record of two
;; fields cost 68 ns to make and one of four 95, where a pair costs about 10.
;; And a call of any of them is a call, which V8 inlines into a small
;; procedure but not into a large one -- the loop of an evaluator, say -- and
;; which has a resume point beneath it.
;;
;; So a call of a global that held a record's constructor, predicate, accessor
;; or modifier as the code was compiled (`record-globals` in driver.scm) does
;; what it does itself, at a site of its own, by the field's name: makes the
;; record and sets each field (`record-make`), tests the record's type
;; (`record-test`), or reads or writes the field (`record-read`,
;; `record-write`). As it runs it checks that the global still holds one that
;; does the same, whose record type it carries (`src/core/primitives/
;; record.js`) -- a constructor of a type with those fields from those
;; arguments, by the key it carries; a predicate; an accessor or modifier of
;; that field, and the record of its type -- and otherwise calls what the global
;; holds, which signals the procedure's error, or is what the name was bound to
;; since. Only names and the key are written into the code, so a prebuilt table
;; holds it. A number read or written goes through the table of inexacts stored
;; as numbers, as the procedures' do (`storedToScheme`, `noteSchemeStore` in
;; js_interop.js). As for a primitive expanded inline, a procedure the name was
;; bound to since runs with no resume point beneath it (`callBinding` in
;; runtime.js).

;; /**
;;  * The inline making, testing, reading or writing of a record, for a call
;;  * of a global holding its constructor, predicate, accessor or modifier, or
;;  * #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-record-access! form node)
  (let* ((fn (cadr node))
         (u (form-unit form))
         (record (and (eq? (car fn) 'global) (assq (cadr fn) (unit-records u))))
         (args (caddr node)))
    (and record
         (= (length args) (record-arity (cdr record)))
         (let ((callee (temp! form)))
           (emit! form (list 'assign (js callee) (js (global-read u (cadr fn)))))
           (let* ((operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) args))
                  (kind (cadr record))
                  (result (temp! form)))
             (emit! form (list 'assign (js result)
                               (case kind
                                 ((accessor) (record-read form callee (car operands) (field-key (cddr record))))
                                 ((modifier) (record-write form callee (car operands) (cadr operands)
                                                           (field-key (cddr record))))
                                 ((predicate) (record-test form callee (car operands)))
                                 (else (record-make form callee operands (cddr record))))))
             (js result))))))

;; /**
;;  * How many arguments a record's procedure takes.
;;  * @param {list} kind - What it does, as `%record-procedure-kind` answers.
;;  * @returns {number}
;;  */
(define (record-arity kind)
  (case (car kind)
    ((accessor predicate) 1)
    ((modifier) 2)
    (else (length (constructor-tags (cdr kind))))))

;; A constructor's (key fields tags): the key it carries, its record type's
;; fields in field order, and the fields its arguments set, in argument order.
(define constructor-key car)
(define constructor-fields cadr)
(define constructor-tags caddr)

;; /**
;;  * A field's name as a JavaScript string literal, a property's key.
;;  * @param {symbol} field - The field.
;;  * @returns {string}
;;  */
(define (field-key field) (js-string (symbol->string field)))

;; /**
;;  * The read of a field by its accessor, held in a temporary.
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} record - The record's expression.
;;  * @param {string} key - The field's name, as a JavaScript string literal.
;;  * @returns {list} The expression.
;;  */
(define (record-read form callee record key)
  (let ((value (scratch! form)))
    (js callee "?.[" (runtime form '$READS) "] === " key
        " && " record " instanceof " callee "[" (runtime form '$RTYPE) "]"
        " ? ((" value " = " (property-object record) "[" key "]), typeof " value " === 'number'"
        " ? R.storedToScheme(" record ", " key ", " value ") : " value ")"
        " : R.callBinding(" callee ", [" record "])")))

;; /**
;;  * The write of a field by its modifier, held in a temporary.
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} record - The record's expression.
;;  * @param {list} value - The value's expression.
;;  * @param {string} key - The field's name, as a JavaScript string literal.
;;  * @returns {list} The expression.
;;  */
(define (record-write form callee record value key)
  (js callee "?.[" (runtime form '$WRITES) "] === " key
      " && " record " instanceof " callee "[" (runtime form '$RTYPE) "]"
      " ? (" (property-object record) "[" key "] = " value
      ", (typeof " value " === 'number' || " value " instanceof R.Flonum) && R.noteSchemeStore("
      record ", " key ", " value "), undefined)"
      " : R.callBinding(" callee ", [" record ", " value "])"))

;; /**
;;  * The test of a value's type by a record's predicate.
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} value - The value's expression.
;;  * @returns {list} The expression.
;;  */
(define (record-test form callee value)
  (js callee "?.[" (runtime form '$TESTS) "] === true"
      " ? " value " instanceof " callee "[" (runtime form '$RTYPE) "]"
      " : R.callBinding(" callee ", [" value "])"))

;; /**
;;  * The making of a record by its constructor: the record type's class made
;;  * with no arguments, which sets no field, then every field set, in field
;;  * order, from its argument or else undefined -- as the constructor sets
;;  * them, so that records made either way share one shape. A record just
;;  * made has no notes in the table of inexacts, so only an inexact number
;;  * needs one (`noteConstructorStores` in record.js).
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} operands - The arguments' expressions, each repeatable.
;;  * @param {list} made - The constructor's (key fields tags).
;;  * @returns {list} The expression.
;;  */
(define (record-make form callee operands made)
  (let ((record (scratch! form))
        (tags (constructor-tags made)))
    (define (argument-of field)
      (let loop ((tags tags) (operands operands))
        (cond ((null? tags) (js "undefined"))
              ((eq? (car tags) field) (car operands))
              (else (loop (cdr tags) (cdr operands))))))
    (js callee "?.[" (runtime form '$MAKES) "] === " (js-string (constructor-key made))
        " ? (" record " = new (" callee "[" (runtime form '$RTYPE) "])()"
        (append-map (lambda (field) (js ", " record "[" (field-key field) "] = " (argument-of field)))
                    (constructor-fields made))
        (append-map (lambda (tag operand)
                      (js ", " operand " instanceof R.Flonum && R.noteSchemeStore("
                          record ", " (field-key tag) ", " operand ")"))
                    tags operands)
        ", " record ")"
        " : R.callBinding(" callee ", [" (join-exprs operands ", ") "])")))

;; ---------------------------------------------------------------------------
;; A rest parameter
;; ---------------------------------------------------------------------------
;;
;; A rest parameter arrives as JavaScript's arguments, an array, and making it
;; a list on every call cost a procedure taking an optional argument 3 ns a
;; call more than one of fixed arity (`run_codegen.js`'s `optional` group), and
;; a `case-lambda`, which takes its arguments as one, more. Most such procedures
;; only take the list apart: is there an argument, what is it. So in the fast
;; form a rest parameter the procedure neither assigns nor lets a procedure
;; inside it capture (`lazy-rest`) stays the array until it is used as a list:
;; `null?`, `pair?` and `car` of it, and of its tails by `cdr`, read the array
;; (`emit-rest-view!`), and any other reading of it -- passing it on, returning
;; it, saving the frame, which the resumable form reads a list from -- makes
;; it, once, in the local that holds it (`rest-list`). Once made, a list that is
;; not empty may have been changed by whatever it was passed to, so the array
;; is read only while the local holds no list or the empty one, which nothing
;; can change; and only while the operators are still the primitives, as for
;; any expansion. Otherwise the list is made and the operators called on it.

;; /**
;;  * The rest parameter of a procedure, if its fast form need make it a list
;;  * only where it is used as one: one the procedure does not assign, nor any
;;  * procedure inside it read -- which is conservative for a loop placed inline,
;;  * whose procedure reads it as the procedure around it does.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @param {lift-plan} plan - The unit's lifting plan.
;;  * @returns {symbol|boolean} The parameter, or #f.
;;  */
(define (lazy-rest lam plan)
  (let ((rest (lambda-rest lam)))
    (and rest
         (not (boxed? plan rest))
         (not (memq rest (assigned-locals lam)))
         (not (any (lambda (inner) (mentions? inner rest)) (outermost-lambdas (lambda-body lam))))
         rest)))

;; /**
;;  * The rest parameter as a list, made from the arguments the first time.
;;  * The empty list, which is `null`, is made again each time, which costs
;;  * nothing. Making it again is no change, so the expression may be written
;;  * twice, as a variable may, and it is one part, which `repeatable?` takes:
;;  * the resumable form, where the parameter is a variable, gives an operand
;;  * no temporary for it, and the two forms must number their temporaries
;;  * alike, since a frame one saves the other restores by name.
;;  * @param {form} form - The fast form's emission.
;;  * @returns {list} The expression.
;;  */
(define (rest-list form)
  (let ((name (symbol->string (js-local form (form-lazy-rest form)))))
    (js (string->symbol (string-append "(" name " ??= R.listFrom(" name "$raw))")))))

;; /**
;;  * The global a call calls, by its written name, if it is still bound to its
;;  * primitive where the code runs, or #f.
;;  * @param {unit} u - The unit.
;;  * @param {list} fn - The callee's IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (guarded-primitive u fn)
  (and (eq? (car fn) 'global)
       (memq (cadr fn) (unit-guarded u))
       (global-written-name (unit-library-globals u) (cadr fn))))

;; /**
;;  * The `cdr`s a node takes of the rest parameter, as the globals they call,
;;  * outermost first: '() for the parameter itself, and #f for a node that is
;;  * no tail of it.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} rest - The rest parameter.
;;  * @returns {list|boolean}
;;  */
(define (rest-tail u node rest)
  (case (car node)
    ((local) (and (eq? (cadr node) rest) '()))
    ((call) (and (eq? (guarded-primitive u (cadr node)) 'cdr)
                 (= (length (caddr node)) 1)
                 (let ((inner (rest-tail u (car (caddr node)) rest)))
                   (and inner (cons (cadr (cadr node)) inner)))))
    (else #f)))

;; /**
;;  * `null?`, `pair?` or `car` of the rest parameter, or of a tail of it, read
;;  * from the arguments while it is not a list that might have changed, or #f
;;  * for any other call.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-rest-view! form node)
  (let ((rest (form-lazy-rest form))
        (u (form-unit form)))
    (and rest
         (= (length (caddr node)) 1)
         (let ((op (guarded-primitive u (cadr node))))
           (and (memq op '(null? pair? car))
                (let ((cdrs (rest-tail u (car (caddr node)) rest)))
                  (and cdrs
                       ;; The resumable form expands each `cdr` into a
                       ;; temporary of its own; the fast form takes them too,
                       ;; unused, so the temporaries after are numbered alike.
                       (begin
                         (for-each (lambda (c) (temp! form)) cdrs)
                         (let ((result (temp! form)))
                           (emit! form (list 'assign (js result) (rest-view form op (cadr (cadr node)) cdrs)))
                           (js result))))))))))

;; /**
;;  * The reading of the arguments `null?`, `pair?` or `car` of a tail is, and
;;  * the list's otherwise.
;;  * @param {form} form - The emission.
;;  * @param {symbol} op - The operator's written name.
;;  * @param {symbol} op-global - The global it is.
;;  * @param {list} cdrs - The globals of the `cdr`s taken, outermost first.
;;  * @returns {list} The expression.
;;  */
(define (rest-view form op op-global cdrs)
  (let* ((u (form-unit form))
         (name (js-local form (form-lazy-rest form)))
         (raw (string-append (symbol->string name) "$raw"))
         (k (number->string (length cdrs)))
         (guards (filter-map (lambda (g) (primitive-guard u g))
                             (delete-duplicates (cons op-global cdrs) eq?)))
         ;; Whether the tail exists -- the arguments themselves always do --
         ;; and what the operator gives of it.
         (exists (if (null? cdrs) '() (list (js raw ".length >= " k))))
         (shape (case op
                  ((null?) (cons exists (js raw ".length === " k)))
                  ((pair?) (cons exists (js raw ".length > " k)))
                  (else (cons (list (js raw ".length > " k)) (js raw "[" k "]")))))
         (made (fold (lambda (g inner) (js "R.callBinding(" (global-read u g) ", [" inner "])"))
                     (rest-list form)
                     (reverse cdrs))))
    (js (join-exprs (append guards (list (js name " == null")) (car shape)) " && ") " ? " (cdr shape)
        " : R.callBinding(" (global-read u op-global) ", [" made "])")))

;; /**
;;  * Emits a call whose value is wanted.
;;  *
;;  * A primitive takes Scheme values directly. An interpreted closure or a
;;  * compiled procedure is a callable function too, but calling it that way
;;  * enters Scheme from JavaScript and converts -- exact integers to doubles --
;;  * so it is called through its raw entry. Which kind the callee is belongs to
;;  * the value, not the name, so it is tested at the call.
;;  *
;;  * Before any of that the callee is tested for being a function at all:
;;  * called, anything else makes JavaScript report the temporary holding it --
;;  * "$t0 is not a function" -- where the interpreter says "application: not a
;;  * procedure", and reading the raw entry of the empty list, which is `null`,
;;  * fails before that. How it is tested was measured, since it runs on every
;;  * call. Written into the call expression -- only a callee with no raw entry,
;;  * the entry read with `?.` -- it made `benchmarks/r7rs/src/divrec.scm` 9%
;;  * slower; as a statement of its own, 2-4.5% on the programs made of calls
;;  * between compiled procedures. Catching the call's failure in a `try`
;;  * instead cost those nothing but a call into an interpreted procedure 15%,
;;  * which is what the compiled library calling a program's callbacks makes,
;;  * so `benchmarks/r7rs/src/quicksort.scm` ran 9% slower. The callee may
;;  * return a pending tail call, which is run out here, or report a capture --
;;  * or that there was no room on the stack for it to run (see `depth-entry`)
;;  * -- which this frame then joins (`settle-call!`).
;;  *
;;  * Before the call it stores the room this procedure leaves for the callee,
;;  * and `settleAt` again before each step of a pending tail call, since
;;  * whatever returned it had stored room of its own.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list} The expression holding the value.
;;  */
(define (emit-call! form node)
  ;; The procedure first, as the interpreter evaluates it (`emit-operands!`).
  (let* ((operands (emit-operands! form (cons (cadr node) (caddr node))))
         (fn (car operands))
         (args (cdr operands))
         (callee (temp! form))
         (raw (temp! form))
         (result (temp! form))
         (arglist (join-exprs args ", ")))
    (emit! form (list 'assign (js callee) fn))
    (emit! form (list 'raw (js "if (typeof " callee " !== 'function') " (runtime form '$notProc) "(" callee ");")))
    (emit! form (list 'assign (js raw) (js callee "[" (runtime form '$RAW) "]")))
    (set-form-depth! form 'call)
    (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;")))
    ;; No raw entry: a primitive, or a procedure compiled code makes nested
    ;; in another, which is its fast form alone (`render-factory`), called
    ;; directly; or anything else -- a JavaScript function -- through
    ;; `$foreign`, which converts its arguments as the interpreter does.
    (emit! form (list 'assign (js result)
                      (js raw " === undefined ? (" callee "[" (runtime form '$PRIM) "] ? "
                          callee "(" arglist ") : " (runtime form '$foreign) "(" callee ", [" arglist "])) : "
                          raw "(" arglist ")")))
    (settle-call! form node result)
    (js result)))

;; /**
;;  * Ends a call whose value is wanted, once the callee has returned. A callee
;;  * may answer with other than a value: a pending tail call it could not make
;;  * for want of room, or one a primitive answers with in place of a call; or
;;  * the sentinel a capture or a move to the heap returns through every
;;  * compiled frame, each recording itself. Whatever answers so says so on the
;;  * stack's record, `compiledStack.unsettled` (src/core/interpreter/unwind.js),
;;  * and the call looks at its value only when the record says to: the pending
;;  * calls are made then, each given the room this procedure leaves, as the
;;  * call was (`settleAt` in src/compiler/runtime.js), and on the sentinel the
;;  * frame suspends -- the fast form saving its locals (`suspension`), the
;;  * resumable form spilling them (`resume-after!`).
;;  *
;;  * Each value was tested before, for its class and against the sentinel, at
;;  * every call: 27 canonical programs built ahead of time took 1.07 times as
;;  * long that way as with the one test of the record, and 1.11 times as long
;;  * as with no test at all, which is unsound.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The IR node that made the call.
;;  * @param {symbol} result - The temporary holding what the callee returned.
;;  * @returns {unspecified}
;;  */
(define (settle-call! form node result)
  (let ((test (js (runtime form '$stack) ".unsettled"))
        (settle (list 'assign (js result) (js (runtime form '$settle) "(" result ", $d)"))))
    (if (twin? form)
        (resume-after! form node result (lambda (spill) (list 'guarded test (list settle spill))))
        (emit! form (list 'guarded test (list settle (suspension form node (js result) result)))))))

;; /**
;;  * Emits a continuation capture. It always suspends; the value the
;;  * continuation is later invoked with arrives where the procedure resumes.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `capture` IR node.
;;  * @returns {list} The expression holding the captured value.
;;  */
(define (emit-capture! form node)
  (let* ((receiver (emit-value! form (cadr node)))
         (result (temp! form)))
    (emit! form (list 'eval (js "R.capture(" receiver ")")))
    (if (twin? form)
        (let ((resume (resume-block! form node)))
          (note-resume-site! form node resume)
          (emit! form (list 'spill #f resume))
          (emit! form (list 'return (js (runtime form '$UNWIND))))
          (switch-to! form resume)
          (emit! form (list 'assign (js result) (js "$r"))))
        (emit! form (suspension form node #f result)))
    (js result)))

;; /**
;;  * Emits a region: a `call/cc` whose continuation is used only to escape
;;  * (src/compiler/escape.scm), as a call of the runtime's `callWithEscape`
;;  * with the receiver, which calls it with an escape procedure and answers
;;  * with the region's value (src/compiler/runtime.js). It captures nothing,
;;  * but is a call like any other to whatever is beneath it -- given the room
;;  * this procedure leaves, settled, suspended at by a capture or a move to the
;;  * heap inside it -- so that a frame saved there resumes with the region's
;;  * value. In tail position it is a value returned, its frame kept: the
;;  * region is this frame's.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `escape` IR node.
;;  * @returns {list} The expression holding the region's value.
;;  */
(define (emit-escape! form node)
  (let* ((receiver (emit-value! form (cadr node)))
         (result (temp! form)))
    (set-form-depth! form 'call)
    (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;")))
    (emit! form (list 'assign (js result) (js "R.callWithEscape(" receiver ")")))
    (settle-call! form node result)
    (js result)))

;; /**
;;  * The fast form's statement for when a callee reports a capture beneath this
;;  * frame: save the locals the twin needs where it resumes, and pass the
;;  * report outward, so every frame between the capture and the interpreter
;;  * records itself. The fast form numbers its suspension points from one, in
;;  * the order it meets them, and a frame saved at one resumes at the twin's
;;  * block of that number (`resume-block!`); what the frame saves is found
;;  * once the fast form is whole (`fast-frames` in liveness.scm).
;;  * @param {form} form - The emission.
;;  * @param {list} node - The call or capture IR node.
;;  * @param {list|boolean} result - The call's result, or #f for a capture,
;;  *   which suspends unconditionally.
;;  * @param {symbol} resumed - The temporary the value it resumes with goes
;;  *   into, which the frame need not save.
;;  * @returns {list} The statement.
;;  */
(define (suspension form node result resumed)
  (let ((site (+ (length (form-sites form)) 1)))
    (set-form-sites! form (cons (cons node site) (form-sites form)))
    (list 'suspend result site resumed)))

;; ---------------------------------------------------------------------------
;; Statements
;; ---------------------------------------------------------------------------

;; /**
;;  * Emits an IR node as a statement, its code placed at its span
;;  * (`with-node-placed`). A node in tail position ends the procedure;
;;  * anything else contributes its effects and its value is discarded.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-statement! form node)
  (with-node-placed form node (lambda () (emit-statement-of! form node))))

;; /**
;;  * Emits an IR node as a statement (`emit-statement!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-statement-of! form node)
  (cond
    ;; In the copy of a loop, a way out of the iteration that the ordinary
    ;; loop takes (writes.scm).
    ((eq? (car node) 'leave) (emit! form (list 'break (form-leave form))))
    ((not (node-tail? node))
     (emit! form (list 'eval (emit-value! form node))))
    (else
      (case (car node)
        ((if) (if (twin? form) (emit-twin-tail-if! form node) (emit-tail-if! form node)))
        ((seq)
         (if (null? (cadr node))
             (emit-return! form (js "undefined"))
             (for-each (lambda (expr) (emit-statement! form expr)) (cadr node))))
        ((let)
         (if (double-let? form node)
             (begin (declare! form (js-local form (cadr node)))
                    (with-double form (cadr node) (caddr node)
                      (lambda () (with-scope-of form node (lambda () (emit-statement! form (cadddr node)))))))
             (let ((init (emit-value! form (caddr node))))
               (emit! form (bind-local form (cadr node) init))
               (with-scope-of form node (lambda () (emit-statement! form (cadddr node)))))))
        ((letrec)
         (cond ((letrec-inline? node) (emit-inline-loop! form node #f))
               ((letrec-lifted? node) (emit-return! form (emit-lifted-loop! form node)))
               (else
                (with-scope-of form node
                  (lambda ()
                    (emit-letrec-bindings! form node)
                    (emit-statement! form (cadddr node)))))))
        ((call) (with-call-span form node (lambda () (emit-tail-call! form node))))
        (else (emit-return! form (emit-value! form node)))))))

;; /**
;;  * Ends a path through the procedure with a value: returns it, or, in the
;;  * body of a loop placed where its value is wanted, gives the loop that value
;;  * and leaves it for the code after it (`emit-inline-loop!`).
;;  * @param {form} form - The emission.
;;  * @param {list} value - The value's expression.
;;  * @returns {unspecified}
;;  */
(define (emit-return! form value)
  (let ((exit (form-exit form)))
    (if exit
        (begin (emit! form (list 'assign (js (car exit)) value))
               (emit! form (cdr exit)))
        (emit! form (list 'return value)))))

;; /**
;;  * Whether an IR node is in tail position. Every node records it, in the
;;  * field after its own.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (node-tail? node)
  (case (car node)
    ((const local global capture escape) (caddr node))
    ((call) (cadddr node))
    ((set) (car (cddddr node)))
    ((define) (cadddr node))
    ((if) (car (cddddr node)))
    ((seq) (caddr node))
    ((lambda) (cadr (cddddr node)))
    ((let letrec) (car (cddddr node)))
    (else #f)))

;; /**
;;  * Whether a `letrec` group is a loop placed inside the procedure that enters
;;  * it in tail position (`inline-loop?` in ir.scm).
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {boolean}
;;  */
(define (letrec-inline? node) (eq? (list-ref node 6) #t))

;; /**
;;  * Whether a `letrec` group is a loop placed inline inside the procedure that
;;  * enters it, in tail position or where its value is wanted: either way its
;;  * parameters are the procedure's locals and its body the procedure's code.
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {boolean}
;;  */
(define (letrec-placed? node) (and (memq (list-ref node 6) '(#t value)) #t))

;; /**
;;  * Whether a `letrec` group is a value-position loop lifted into a flat
;;  * unit-level helper taking its free variables and loop parameters directly
;;  * (`inline-loop?` in ir.scm).
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {boolean}
;;  */
(define (letrec-lifted? node) (eq? (list-ref node 6) 'lifted))

;; /**
;;  * A tail `if` in the fast form: a JavaScript `if` whose branches each end
;;  * the procedure.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-tail-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (then (collect-statements form (lambda () (emit-statement! form (cadddr plan)))))
              (other (collect-statements form (lambda () (emit-statement! form (car (cddddr plan)))))))
         (emit! form (list 'if test then other))))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (cases (map (lambda (c)
                            (cons (car c)
                                  (collect-statements form (lambda () (emit-statement! form (cdr c))))))
                          (cdr parts)))
              (other (collect-statements form (lambda () (emit-statement! form (cadddr plan))))))
         (emit! form (list 'switch (car parts) cases other))))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (then (collect-statements form (lambda () (emit-statement! form (caddr node)))))
              (other (collect-statements form (lambda () (emit-statement! form (cadddr node))))))
         (emit! form (list 'if test then other)))))))

;; /**
;;  * Emits a call in tail position.
;;  *
;;  * An inlined primitive needs no trampoline: it cannot tail-call, so its
;;  * value is this procedure's value, returned directly. A call the lowering
;;  * found to be to the loop it is in reassigns that loop's parameters and
;;  * jumps back to its head; a call to this procedure's own global does so only
;;  * while the global still holds this procedure, or a closure running it
;;  * (`self-loop-test`). `apply` of the primitive calls the procedure itself
;;  * where it can (`emit-tail-apply!`). Anything else is a `tail` statement
;;  * (see `emit-transfer!`).
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node in tail position.
;;  * @returns {unspecified}
;;  */
(define (emit-tail-call! form node)
  (let ((apply-entry (and (not (form-exit form)) (tail-apply-entry form node))))
    (if apply-entry
        (emit-tail-apply! form node apply-entry)
        (emit-tail-call-of! form node))))

;; /**
;;  * Emits a call in tail position that is not `apply`'s (`emit-tail-call!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node in tail position.
;;  * @returns {unspecified}
;;  */
(define (emit-tail-call-of! form node)
  (let ((inlined (emit-inline! form node)))
    (cond
      (inlined (emit-return! form inlined))
      ;; In the body of a loop placed where its value is wanted, a call that
      ;; is not one of its looping calls, or of a loop placed inside it, gives
      ;; the loop its value: a call like any other, and a place the procedure
      ;; can suspend at. The lowering tags no call there as a jump to a loop
      ;; around it, nor to the procedure's own global.
      ((and (form-exit form) (not (eq? (call-loop node) 'local)))
       (emit-return! form (emit-call! form node)))
      (else
        (let* ((kind (call-loop node))
               (target (loop-target form node))
               (operands (if (and kind (pair? (form-doubles form)))
                             (cons (emit-value! form (cadr node))
                                   (map (lambda (arg param)
                                          (if (memq param (form-doubles form))
                                              (emit-double form arg)
                                              (emit-value! form arg)))
                                        (caddr node) (loop-params target)))
                             (emit-operands! form (cons (cadr node) (caddr node)))))
               (fn (car operands))
               (args (cdr operands)))
          (cond
            ((and kind (loop-fixed-arity? target) (= (length args) (length (loop-params target))))
             (let ((jump (loop-back! form args target)))
               (if (loop-procedure? target) (set-form-loops! form #t))
               (if (eq? kind 'local)
                   (for-each (lambda (st) (emit! form st)) jump)
                   (begin
                     (emit! form (list 'guarded (self-loop-test form fn) jump))
                     (emit-transfer! form fn args)))))
            (else (emit-transfer! form fn args))))))))

;; /**
;;  * The expansion of `apply` for a call, where the call is one of the
;;  * primitive's, its binding guarded, with an expansion for its operands
;;  * (`apply-expansions` in inline.scm); or #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expansion's entry, or #f.
;;  */
(define (tail-apply-entry form node)
  (let ((fn (cadr node))
        (u (form-unit form)))
    (and (eq? (car fn) 'global)
         (memq (cadr fn) (unit-guarded u))
         (let ((entry (inline-expansion (global-written-name (unit-library-globals u) (cadr fn))
                                        (caddr node))))
           (and entry (eq? (car entry) 'apply) entry)))))

;; /**
;;  * Emits `apply` of the primitive in tail position, a call R7RS makes a
;;  * tail call (3.5). While this procedure leaves room on the stack and `apply`
;;  * is still the primitive, the fast form returns what the runtime's
;;  * `applyList` returns, which calls the procedure itself where it can, as a
;;  * tail call is made directly (`emit-transfer!`): the procedure takes its
;;  * frame from that room, so a chain of tail calls through `apply` runs out
;;  * of room and goes back to the trampoline, in bounded space. Otherwise, and
;;  * in the resumable form, it is a tail call of `apply`, which answers with
;;  * the pending call.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node in tail position.
;;  * @param {list} entry - Its expansion (`tail-apply-entry`).
;;  * @returns {unspecified}
;;  */
(define (emit-tail-apply! form node entry)
  (let* ((u (form-unit form))
         (name (cadr (cadr node)))
         (operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) (caddr node)))
         (binding (primitive-guard u name)))
    (unless (twin? form)
      (unless (form-depth form) (set-form-depth! form 'tail))
      (emit! form (list 'guarded
                        (if binding (js binding " && $d > 0") (js "$d > 0"))
                        (list (list 'text (string-append (runtime form '$stack) ".room = $d;"))
                              (list 'return (js (runtime form (cadddr entry)) "("
                                                (join-exprs operands ", ") ")"))))))
    (emit-transfer! form (js (global-read u name)) operands)))

;; /**
;;  * Emits a tail call to a callee that is not known to be this procedure.
;;  *
;;  * A compiled procedure or a primitive is called directly -- a unit's own
;;  * compiled procedure through its raw entry, which faces Scheme where the
;;  * procedure itself faces JavaScript, and a nested one, which is its fast
;;  * form, as a primitive is, marked as taking Scheme values -- as long as this
;;  * procedure leaves room on the stack (see `depth-entry`); the callee then
;;  * takes its frame from that room, since this frame stays on the stack
;;  * beneath it. With no room, and for any other callee, the call is returned
;;  * as a `TailCall`, so whoever is trampolining -- compiled or interpreted --
;;  * continues it and a chain of tail calls runs in bounded space. An
;;  * interpreted closure is among the others because it is entered through the
;;  * interpreter, which a trampoline reaches as cheaply, and a continuation
;;  * because calling one directly throws to get where it is going: `fibc` ran
;;  * 2.6 times slower when its tail calls to continuations were made directly.
;;  *
;;  * The room is tested before the callee, so a call with none costs one
;;  * comparison rather than a property load on whatever the callee is: tested
;;  * the other way round, `earley`, which recurses deeply, ran slower than it
;;  * did before any call was made directly.
;;  *
;;  * Only the fast form tries the direct call; the resumable form, which runs
;;  * only when a continuation is resumed, always takes the fallback. The
;;  * fallback is a runtime helper, `tailCall`, rather than the `TailCall`
;;  * written out. Both keep down what every tail call site adds: the direct call
;;  * in both forms, with the fallback written out and the check a non-procedure
;;  * needs, made the generated code 9% larger. See `tailCall` for the check.
;;  *
;;  * A capture beneath a direct tail call needs nothing from this frame: its
;;  * continuation is the callee's, so the unwind sentinel is returned as the
;;  * callee's value, and the frame is correctly absent from what is recorded.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} fn - The callee expression.
;;  * @param {list} args - The argument expressions.
;;  * @returns {unspecified}
;;  */
(define (emit-transfer! form fn args)
  (if (and (not (twin? form)) (not (form-depth form))) (set-form-depth! form 'tail))
  (let ((callee (temp! form))
        (entry (temp! form)))
    (emit! form (list 'assign (js callee) fn))
    (emit! form (list 'tail (js callee) args (js entry)))))

;; /**
;;  * The identifier of this procedure's fast form, which is its raw entry.
;;  * @param {form} form - The emission.
;;  * @returns {string} The identifier.
;;  */
(define (procedure-name form)
  (let* ((name (form-name form)) (n (string-length name)))
    (if (and (twin? form) (> n 2) (string=? (substring name (- n 2) n) "$r"))
        (substring name 0 (- n 2))
        name)))

;; /**
;;  * The identifier of the procedure itself: what a global built ahead of time
;;  * holds, so the first thing a global self-call is compared against
;;  * (`self-loop-test`), and what a move of frames to the heap records to call
;;  * again, since it is what the interpreter knows to be compiled. The unit's
;;  * own procedure faces JavaScript and has the fast form as its raw entry
;;  * (`markProcedure` in `src/compiler/runtime.js`); a nested one is its fast
;;  * form (`render-factory`).
;;  * @param {form} form - The emission.
;;  * @returns {string} The identifier.
;;  */
(define (procedure-value-name form)
  (if (string=? (form-path form) "")
      (string-append (procedure-name form) "$js")
      (procedure-name form)))

;; /**
;;  * The test that a tail call through a global is to this procedure, and may
;;  * loop back to its head: that the callee is the procedure itself, or has
;;  * this procedure's fast form as its raw entry. The global holds the
;;  * procedure itself only in a build ahead of time; the tier's procedures and
;;  * the libraries' from their prebuilt tables are closures run compiled
;;  * (`runCompiled` in src/core/interpreter/values.js), which the global holds
;;  * and whose raw entry is the fast form, so a test of the procedure's
;;  * identity alone never held for them, and every such tail call was a call
;;  * -- `takl` took twice its time built ahead of time. The identity is tested
;;  * first, so a build's loop pays nothing for the raw entry's load: tested
;;  * alone, the load made a ten-step loop 10% slower built ahead of time
;;  * (`run_codegen.js`'s `self-loops`). A closure run interpreted again has its
;;  * own entry back, and the test fails, as it does for a global redefined.
;;  *
;;  * A loop does not pass through the procedure's entry, so where the entry
;;  * asks whether calls must go to an interpreted closure (`way-back`), the
;;  * test asks it too.
;;  * @param {form} form - The emission.
;;  * @param {string} fn - The callee's JavaScript.
;;  * @returns {list} The test, as JavaScript.
;;  */
(define (self-loop-test form fn)
  (let ((cell (entry-way-back-cell form))
        ;; Named as locals are, so that a nested procedure's frames save
        ;; them where the test follows (`captured-by-frames`).
        (same (js "(" fn " === " (string->symbol (procedure-value-name form)) " || "
                  fn "?.[" (runtime form '$RAW) "] === " (string->symbol (procedure-name form)) ")")))
    (if cell
        (js same " && " (runtime form cell) ".which === false")
        same)))

;; /**
;;  * The cell a procedure's fast form asks on entry whether to run as an
;;  * interpreted closure instead (`way-back`), or #f where it asks none: in a
;;  * unit compiled for DevTools, a procedure compiled code makes asks the
;;  * debugger's; in one taking imports for their primitives, every procedure
;;  * asks the fallback's.
;;  * @param {form} form - The emission.
;;  * @returns {symbol|boolean} `$dbg`, `$fb` or #f.
;;  */
(define (entry-way-back-cell form)
  (let ((ways-back (unit-ways-back? (form-unit form))))
    (cond ((eq? ways-back 'fallback) '$fb)
          ((and ways-back (not (string=? (form-path form) ""))) '$dbg)
          (else #f))))

;; ---------------------------------------------------------------------------
;; Loops
;; ---------------------------------------------------------------------------
;;
;; A loop target is what a looping tail call jumps to: this procedure itself,
;; or a loop emitted inline inside it, which has the name the loop is bound
;; to. Reassigning parameters in place is sound because every nested procedure
;; receives its free variables by value or by box, so a closure made in one
;; iteration keeps that iteration's bindings. The record's type is named
;; apart from `loop-target`, the procedure that finds one, since R7RS binds a
;; record type's name and a body may define a name only once.


;; /**
;;  * The loop a looping call made here jumps to: the inline loop it calls by
;;  * name, innermost first, or else this procedure. The lowering tags a call as
;;  * looping from inside the lambda it loops to, or from inside a loop placed
;;  * inline in it, any number deep (`settle-enclosing-jumps!` in ir.scm); an
;;  * inline loop's body is its lambda's body, and a call to this procedure, by
;;  * its local name or its global, names no inline loop.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The `call` IR node.
;;  * @returns {loop-target} The target.
;;  */
(define (loop-target form node)
  (or (and (eq? (call-loop node) 'local)
           (let ((name (cadr (cadr node))))
             (find (lambda (target) (eq? (loop-name target) name)) (form-loop-targets form))))
      (let ((ir (form-ir form)))
        (make-loop-target
          #f
          (lambda-params ir)
          (not (lambda-rest ir))
          #t
          ;; The fast form boxes its parameters at the top of its loop, as on
          ;; entry. The twin receives them from a frame already boxed and never
          ;; boxes on entry, so it gives a boxed parameter a fresh box here --
          ;; either way each iteration has its own, as a fresh call would.
          (lambda (param value)
            (list 'assign (js (js-local form param))
                  (if (and (twin? form) (boxed-local? form param)) (js "[" value "]") value)))
          (if (twin? form) (list 'goto 0) (list 'continue "$loop"))))))

;; /**
;;  * The statements that make a tail call a jump: new values into the
;;  * parameters, then the jump. Every argument is evaluated before any
;;  * parameter is assigned, since an argument may read a parameter an earlier
;;  * assignment would clobber -- a loop that swaps two arguments is the plain
;;  * case. A value no assignment can disturb is used as it is, and a parameter
;;  * passed back unchanged is not assigned at all.
;;  * @param {form} form - The emission.
;;  * @param {list} args - The argument expressions.
;;  * @param {loop-target} target - The loop.
;;  * @returns {list} The statements, in order.
;;  */
(define (loop-back! form args target)
  (let walk ((args args) (params (loop-params target)) (copies '()) (assigns '()))
    (if (null? args)
        (append (reverse copies) (reverse assigns) (list (loop-jump target)))
        (let ((value (car args)) (param (car params)))
          (cond ((and (equal? value (js (js-local form param))) (not (boxed-local? form param)))
                 (walk (cdr args) (cdr params) copies assigns))
                ((settled? value)
                 (walk (cdr args) (cdr params) copies
                       (cons ((loop-assign target) param value) assigns)))
                (else
                 (let ((t (temp! form)))
                   (walk (cdr args) (cdr params)
                         (cons (list 'assign (js t) value) copies)
                         (cons ((loop-assign target) param (js t)) assigns)))))))))

;; /**
;;  * A call's loop tag: 'local or 'global when it is a tail call to the loop it
;;  * is in, else #f. The calls lowering synthesizes carry no tag at all.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {symbol|boolean} The tag.
;;  */
(define (call-loop node)
  (let ((rest (cddddr node)))
    (and (pair? rest) (car rest))))

;; /**
;;  * A call's source span: that of the application it was lowered from, or #f.
;;  * The calls lowering synthesizes carry none.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {object|boolean} The span.
;;  */
(define (call-span node)
  (let ((rest (cddddr node)))
    (and (pair? rest) (pair? (cdr rest)) (cadr rest))))

;; /**
;;  * Emits a `letrec` loop inside this procedure rather than as a procedure of
;;  * its own. The lowering marks a group so when its one lambda is only ever
;;  * running as a loop entered from here (`inline-loop?` in `ir.scm`), so its
;;  * parameters become this procedure's locals, entering is their first
;;  * assignment, and its looping calls jump back to its head. Nothing is
;;  * allocated to enter it -- for `assq`, whose loop usually runs twice,
;;  * entering was nearly the whole cost. The head does what a fresh call would:
;;  * boxes boxed parameters and makes the boxes for internal definitions.
;;  *
;;  * A loop whose value is wanted leaves rather than returns: each way out of
;;  * its body puts its value in `result` and breaks out of the loop, in the
;;  * twin jumps to a block after it (`emit-return!`), and the code after the
;;  * loop goes on from there. Such a loop, and any loop inside one, is not run
;;  * on raw doubles or small integers: that copy of the loop comes before the
;;  * labelled one and leaves only by returning (`emit-loop-copy!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `letrec` IR node marked inline.
;;  * @param {symbol|boolean} result - The temporary that takes the loop's
;;  *   value, if it is wanted; #f for a loop in tail position.
;;  * @returns {unspecified}
;;  */
(define (emit-inline-loop! form node result)
  (let* ((lam (car (caddr node)))
         (name (car (cadr node)))
         (params (lambda-params lam))
         (entries (caddr (cadddr node)))
         (entry (emit-operands! form entries)))
    (for-each (lambda (param value)
                (declare! form (js-local form param))
                (emit! form (list 'assign (js (js-local form param)) value)))
              params entry)
    ;; The loop, from its head, is in the scope of its procedure.
    (with-scope-of form lam
      (lambda ()
        ;; A copy on complex numbers as pairs of raw doubles (complex.scm);
        ;; else one that reads elements first, rewritten for it (writes.scm);
        ;; else one of the body as it is.
        (if (and (not (twin? form)) (not result) (not (form-exit form)) (not (in-loop-copy? form)))
            (let* ((body (lambda-body lam))
                   (pure (pure-loop-body? form body name)))
              (or (and pure (emit-complex-loop-copy! form name params entries body))
                  (let-values (((copy tests required) (reads-first-body form name params body)))
                    (and copy (emit-loop-copy-of! form name params entries copy tests required body)))
                  (and pure (emit-loop-copy-of! form name params entries body '() '() body)))))
        (let* ((join (and result (twin? form) (new-block! form)))
               (outer-exit (form-exit form)))
          (let-values (((target leave) (enter-inline-loop! form name params join)))
            (for-each (lambda (param)
                        (if (boxed-local? form param)
                            (emit! form (list 'assign (js (js-local form param)) (js "[" (js-local form param) "]")))))
                      params)
            (emit-define-boxes! form (lambda-body lam))
            (if result (set-form-exit! form (cons result leave)))
            (set-form-loop-targets! form (cons target (form-loop-targets form)))
            (emit-statement! form (lambda-body lam))
            (set-form-loop-targets! form (cdr (form-loop-targets form)))
            (set-form-exit! form outer-exit)
            ;; The fast form's loop is a labelled `for`, closed here; every
            ;; path through its body has returned, left or jumped back by
            ;; then. The twin's head is a block, and its blocks already end in
            ;; jumps; the code after a loop whose value is wanted goes on in
            ;; the block its ways out jump to.
            (if (not (twin? form)) (emit! form (list 'close)))
            (if join (switch-to! form join))))))))

;; /**
;;  * Emits the copy of a loop on raw doubles and small integers
;;  * (`emit-loop-copy!`) of a body, the loop's or one rewritten for the copy,
;;  * if the copy has any value to hold so.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The body.
;;  * @param {list} tests - The tests the copy needs on entry
;;  *   (`reads-first-body` in writes.scm).
;;  * @param {list} required - The locals the copy must hold as small
;;  *   integers, or have no copy.
;;  * @param {list} guarded - The loop's body as written.
;;  * @returns {boolean} Whether there is a copy.
;;  */
(define (emit-loop-copy-of! form name params entries body tests required guarded)
  (let* ((doubles (if (any inexact-constant? (cons body entries))
                      (double-loop-variables form params entries body)
                      '()))
         (smalls (small-loop-variables form params entries body doubles))
         (reals (if (or (pair? doubles) (raw-reads? body))
                    (double-partners form params body doubles smalls)
                    '())))
    (and (or (pair? doubles) (pair? smalls))
         (every (lambda (local) (memq local smalls)) required)
         (begin (emit-loop-copy! form name params doubles smalls reals body '() guarded tests)
                #t))))

;; /**
;;  * Opens an inline loop and returns its target, and the statement that leaves
;;  * it for the code after it. In the fast form it is a labelled `for`, left by
;;  * a `break`; in the twin its head is a block of its own, since block zero is
;;  * the procedure's entry, which a loop inside it must not re-run, and it is
;;  * left by a jump to the block after it, if it has one.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's parameters.
;;  * @param {integer|boolean} join - In the twin, the block after the loop,
;;  *   or #f if a loop in tail position has none.
;;  * @returns {list} Two values: the target, and the statement that leaves
;;  *   the loop, or #f.
;;  */
(define (enter-inline-loop! form name params join)
  (let ((plain (lambda (param value) (list 'assign (js (js-local form param)) value))))
    (if (twin? form)
        (let ((head (new-block! form)))
          (emit! form (list 'goto head))
          (switch-to! form head)
          (values (make-loop-target name params #t #f plain (list 'goto head))
                  (and join (list 'goto join))))
        (let ((label (begin (set-form-labels! form (+ (form-labels form) 1))
                            (string-append "$loop" (number->string (form-labels form))))))
          (emit! form (list 'open-loop label))
          (values (make-loop-target name params #t #f plain (list 'continue label))
                  (list 'break label))))))

;; ---------------------------------------------------------------------------
;; Loops on raw doubles and small integers
;; ---------------------------------------------------------------------------
;;
;; An inexact real whose value is an integer is boxed
;; (src/core/interpreter/number_representation.js), so a loop whose variables
;; are inexact reals -- summing doubles, iterating a fractal -- allocates a box
;; whenever one lands on an integer, and V8, finding a variable sometimes a
;; double and sometimes a box, stops keeping its doubles in registers: a loop
;; over integral doubles ran ten times slower boxed than raw. So the fast form
;; runs such a loop on raw doubles first: those of its variables that provably
;; stay inexact, and the `let`s in its body that hold such values, are held
;; unboxed, and a value is boxed only where it leaves the loop. Only a loop
;; whose body calls nothing but inlined primitives and itself, and makes no
;; procedure, is run so: it has no point where a continuation could be
;; captured, which would save the raw doubles into a frame as though they were
;; Scheme values, and nothing outside it can see them. It is entered when its
;; variables arrive inexact and the operators it uses are still the
;; primitives; were one rebound while it runs, it boxes its variables and goes
;; on as the ordinary loop, which follows it.
;;
;; The same copy holds a loop's small integers, those that fit in 32 bits:
;; its variables that arrive so, and that each looping call passes a sum or
;; difference of such values, and the locals bound outside it that it adds,
;; subtracts or compares with them. Every arithmetic expansion tests that its
;; operands are small integers or else numbers whose result is exact, and
;; calls the general operation if neither holds; with that call in it, or the
;; second test, V8 keeps the loop's integers tagged and rechecks them at
;; every step, though the call is never made: `sum` in benchmarks/r7rs/src
;; took 2.3 times as long so, and with the second test but no call no less
;; (benchmarks/results/slow-paths-2026-11-26/). In the copy the loop's small
;; integers are tested as it is entered and again at the head of every
;; iteration, and `+`, `-` and the comparisons of them are JavaScript's
;; operators alone: the sum or difference of two small integers is exact, and
;; of sums nested no deeper than `small-depth-limit` too. When one is no
;; longer small -- a sum passed 32 bits -- the copy leaves at the head of the
;; iteration, where nothing of it has run, and the ordinary loop goes on from
;; the same values, which are Scheme's already.

;; /**
;;  * The operators a raw double takes, by the Scheme name, and their
;;  * JavaScript operators: arithmetic, then comparisons.
;;  */
(define double-operators
  '((+ . "+") (- . "-") (* . "*") (< . "<") (> . ">") (<= . "<=") (>= . ">=") (= . "===")))

;; /**
;;  * Whether an operator is arithmetic a raw double takes, with an inexact
;;  * result.
;;  * @param {symbol} name - The Scheme name.
;;  * @returns {boolean}
;;  */
(define (double-arithmetic? name)
  (and (memq name '(+ - *)) #t))

;; /**
;;  * The JavaScript operator of one of `double-operators`.
;;  * @param {symbol} name - The Scheme name.
;;  * @returns {string}
;;  */
(define (operator-text name)
  (cdr (assq name double-operators)))

;; /**
;;  * The primitive a call applies, by its name, where the call is inlined: to a
;;  * global whose binding is guarded, with an expansion for these operands; or
;;  * JavaScript's arithmetic on raw doubles, which the copy of a loop on
;;  * complex numbers is written with (`raw-op` in complex.scm); or #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (inlined-operator form node)
  (let ((fn (cadr node))
        (u (form-unit form)))
    (case (car fn)
      ((raw-op) (cadr fn))
      ((global)
       (and (memq (cadr fn) (unit-guarded u))
            (let ((name (global-written-name (unit-library-globals u) (cadr fn))))
              (and (inline-expansion name (caddr node)) name))))
      (else #f))))

;; /**
;;  * Whether a node is an inexact real held as a raw double where `doubles`
;;  * are held so: an inexact constant; such a local; or `+`, `-` or `*` of two
;;  * operands, one such a node and the other one too or an exact integer
;;  * constant, which R7RS makes an inexact result; or a read of an element as
;;  * a raw double (`raw-read` in writes.scm).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @returns {boolean}
;;  */
(define (double-node? form node doubles)
  (case (car node)
    ((const) (let ((v (cadr node))) (and (real? v) (inexact? v))))
    ((local) (and (memq (cadr node) doubles) #t))
    ((call)
     (let ((op (and (not (call-loop node)) (inlined-operator form node)))
           (args (caddr node)))
       (or (raw-read? node)
           (and op (double-arithmetic? op) (= (length args) 2)
            (or (and (double-node? form (car args) doubles) (real-operand? form (cadr args) doubles))
                (and (real-operand? form (car args) doubles) (double-node? form (cadr args) doubles)))))))
    (else #f)))

;; /**
;;  * Whether a node can be an operand of arithmetic on raw doubles: one
;;  * `double-node?` accepts, an exact integer constant, which R7RS converts to
;;  * inexact there, or a local the copy of a loop holds a double of
;;  * (`form-reals`), which arrived a number held as a double, exact or not.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @returns {boolean}
;;  */
(define (real-operand? form node doubles)
  (or (double-node? form node doubles)
      (and (eq? (car node) 'const) (exact-integer? (cadr node)))
      (and (eq? (car node) 'local) (assq (cadr node) (form-reals form)) #t)))

;; /**
;;  * The JavaScript expression of a node's raw double, for a node
;;  * `real-operand?` accepts. Nothing in it has an effect, so it needs no
;;  * temporaries.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-double form node)
  (case (car node)
    ((const) (js "(" (js-number (inexact (cadr node))) ")"))
    ((local) (let ((real (assq (cadr node) (form-reals form))))
               (js (if real (cdr real) (js-local form (cadr node))))))
    (else
     (let ((args (caddr node)))
       (js "(" (emit-double form (car args)) " " (operator-text (inlined-operator form node)) " "
           (emit-double form (cadr args)) ")")))))

;; /**
;;  * Whether a `let` holds a raw double: inside a loop on raw doubles, where
;;  * its initializer is one; and where it reads an element as one, which only
;;  * the copy of a loop does (`raw-read` in writes.scm).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `let` IR node.
;;  * @returns {boolean}
;;  */
(define (double-let? form node)
  (or (raw-read? (caddr node))
      (and (pair? (form-doubles form))
           (double-node? form (caddr node) (form-doubles form)))))

;; /**
;;  * Binds a `let`'s local to its initializer's raw double, in a variable of
;;  * the copy's own (`copy-variable!`), and emits what is in its scope with
;;  * the local held raw.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The local.
;;  * @param {list} init - The initializer's IR node.
;;  * @param {procedure} thunk - Emits the scope, and returns what it returns.
;;  * @returns {*} What `thunk` returns.
;;  */
(define (with-double form name init thunk)
  (let ((own (copy-variable! form name "_double")))
    (if (raw-read? init)
        (emit-raw-read! form init own)
        (emit! form (list 'assign (js own) (emit-double form init))))
    (let ((outer (form-doubles form))
          (outer-own (form-own form)))
      (set-form-doubles! form (cons name outer))
      (set-form-own! form (cons (cons name own) outer-own))
      (let ((result (thunk)))
        (set-form-doubles! form outer)
        (set-form-own! form outer-own)
        result))))

;; /**
;;  * Inside a loop on raw doubles, a call the raw doubles serve: arithmetic of
;;  * them, its raw result boxed for the value wanted; or a comparison of them,
;;  * made on the raw doubles; else #f, for the ordinary expansion.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression, or #f.
;;  */
(define (emit-double-inline form node)
  (let ((doubles (form-doubles form))
        (args (caddr node)))
    (cond ((double-node? form node doubles)
           (js "R.inexactReal(" (emit-double form node) ")"))
          ((let ((op (and (not (call-loop node)) (inlined-operator form node))))
             (and op (assq op double-operators) (not (double-arithmetic? op)) (= (length args) 2)
                  (real-operand? form (car args) doubles) (real-operand? form (cadr args) doubles)
                  (or (double-node? form (car args) doubles) (double-node? form (cadr args) doubles))
                  op))
           => (lambda (op)
                (js "(" (emit-double form (car args)) " " (operator-text op) " "
                    (emit-double form (cadr args)) ")")))
          (else #f))))

;; /**
;;  * How deep sums and differences of small integers may nest in the copy of a
;;  * loop: a small integer is under 2^31 in magnitude, a sum or difference of
;;  * two values under 2^n is under 2^(n+1), and every integer under 2^53 is
;;  * exact as a double.
;;  */
(define small-depth-limit 20)

;; /**
;;  * Whether a value is a small integer, an exact integer in 32 bits, as
;;  * `(x | 0) === x` finds one.
;;  * @param {*} value - The value.
;;  * @returns {boolean}
;;  */
(define (small-integer? value)
  (and (exact-integer? value) (<= -2147483648 value 2147483647)))

;; /**
;;  * How deeply a node nests sums and differences of small integers, where
;;  * `smalls` are held so: 0 for such a local or a small constant, and for `+`
;;  * or `-` of two such nodes one more than the deeper; or #f for any other
;;  * node, and past `small-depth-limit`.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {integer|boolean}
;;  */
(define (small-depth form node smalls)
  (case (car node)
    ((local) (and (memq (cadr node) smalls) 0))
    ((const) (and (small-integer? (cadr node)) 0))
    ((call)
     (let ((args (caddr node))
           (op (and (not (call-loop node)) (inlined-operator form node))))
       (and (memq op '(+ -))
            (= (length args) 2)
            (let ((a (small-depth form (car args) smalls))
                  (b (small-depth form (cadr args) smalls)))
              (and a b (< (max a b) small-depth-limit) (+ (max a b) 1))))))
    (else #f)))

;; /**
;;  * The JavaScript expression of a node `small-depth` accepts. Nothing in it
;;  * has an effect, so it needs no temporaries.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-small form node)
  (case (car node)
    ((const) (js "(" (number->string (cadr node)) ")"))
    ((local) (js (js-local form (cadr node))))
    (else
     (let ((args (caddr node)))
       (js "(" (emit-small form (car args)) " " (operator-text (inlined-operator form node)) " "
           (emit-small form (cadr args)) ")")))))

;; /**
;;  * The operator of a call the copy of a loop does with JavaScript's own, on
;;  * small integers: `+` or `-` of two, within `small-depth-limit`, or a
;;  * comparison of two; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {symbol|boolean} The operator, or #f.
;;  */
(define (small-operation form node smalls)
  (let ((args (caddr node))
        (op (and (not (call-loop node)) (inlined-operator form node))))
    (and op
         (assq op double-operators)
         (not (eq? op '*))
         (= (length args) 2)
         (small-depth form (car args) smalls)
         (small-depth form (cadr args) smalls)
         (or (not (memq op '(+ -))) (small-depth form node smalls))
         op)))

;; /**
;;  * Inside the copy of a loop, a call its small integers serve, as
;;  * JavaScript's operator; else #f, for another expansion.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression, or #f.
;;  */
(define (emit-small-inline form node)
  (let ((op (small-operation form node (form-smalls form))))
    (and op
         (let ((args (caddr node)))
           (js "(" (emit-small form (car args)) " " (operator-text op) " " (emit-small form (cadr args)) ")")))))

;; /**
;;  * The locals the copy of a loop holds as small integers, given those it
;;  * holds as raw doubles: the loop's variables that each arrive as a small
;;  * constant or as a value tested when the loop is entered, and that each
;;  * looping call passes a sum or difference of small integers, where the
;;  * locals under consideration are small; and the locals bound outside the
;;  * loop that its body adds, subtracts or compares, tested on entry too.
;;  * None, unless some variable of the loop is held so; and none in a loop
;;  * not on raw doubles, nor reading elements as raw doubles, whose body does
;;  * arithmetic on anything else. Holding
;;  * only its counter, the copy of the loop on complex numbers in `mbrotZ` in
;;  * benchmarks/r7rs/src gained nothing on the rest, and the second copy of
;;  * that arithmetic took the budget V8 has for inlining into the procedure:
;;  * 12% slower, built ahead of time.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @returns {list} The locals.
;;  */
(define (small-loop-variables form params entries body doubles)
  (let* ((eligible? (lambda (name) (not (or (memq name doubles) (boxed-local? form name)))))
         (candidates (append (filter-map (lambda (param entry)
                                           (and (eligible? param)
                                                (or (not (eq? (car entry) 'const))
                                                    (small-integer? (cadr entry)))
                                                param))
                                         params entries)
                             (filter eligible? (small-operand-locals form body params))))
         (smalls (small-fixed-point form params body candidates)))
    (if (and (any (lambda (param) (memq param smalls)) params)
             (or (pair? doubles) (raw-reads? body) (not (other-arithmetic? form body smalls))))
        smalls
        '())))

;; /**
;;  * Whether a loop's body adds, subtracts, multiplies or compares anything
;;  * but small integers: calls an operator of `double-operators` in a way
;;  * that is no `small-operation`.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {boolean}
;;  */
(define (other-arithmetic? form node smalls)
  (let walk ((node node))
    (case (car node)
      ((if) (any walk (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (any walk (cadr node)))
      ((let) (or (walk (caddr node)) (walk (cadddr node))))
      ((call) (or (let ((op (and (not (call-loop node)) (inlined-operator form node))))
                    (and op (assq op double-operators) (not (small-operation form node smalls)) #t))
                  (any walk (caddr node))))
      (else #f))))

;; /**
;;  * The locals bound outside a loop that its body adds, subtracts or
;;  * compares: those the copy could hold as small integers. A bound it
;;  * multiplies by, which the copy leaves to the expansion, would only be
;;  * tested, and keep the copy from being entered when it is not small.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} bound - The locals bound in the loop where it is.
;;  * @returns {list} The locals, each once.
;;  */
(define (small-operand-locals form node bound)
  (delete-duplicates
    (let walk ((node node) (bound bound))
      (case (car node)
        ((if) (append-map (lambda (n) (walk n bound)) (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map (lambda (n) (walk n bound)) (cadr node)))
        ((let) (append (walk (caddr node) bound) (walk (cadddr node) (cons (cadr node) bound))))
        ((call)
         (let* ((args (caddr node))
                (op (and (not (call-loop node)) (inlined-operator form node))))
           (append (if (and op (assq op double-operators) (not (eq? op '*)))
                       (filter-map (lambda (arg)
                                     (and (eq? (car arg) 'local) (not (memq (cadr arg) bound)) (cadr arg)))
                                   args)
                       '())
                   (append-map (lambda (n) (walk n bound)) args))))
        (else '())))))

;; /**
;;  * The locals that are operands of the calls in a loop's body the copy does
;;  * on small integers (`small-operation`), where `smalls` are held so.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (small-operands form node smalls)
  (let walk ((node node))
    (case (car node)
      ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map walk (cadr node)))
      ((let) (append (walk (caddr node)) (walk (cadddr node))))
      ((call) (append (if (small-operation form node smalls)
                          (filter-map (lambda (arg) (and (eq? (car arg) 'local) (cadr arg))) (caddr node))
                          '())
                      (append-map walk (caddr node))))
      (else '()))))

;; /**
;;  * The greatest fixed point of the locals a loop's copy holds as small
;;  * integers, from the candidates down: those of the loop's variables some
;;  * looping call passes anything but a sum or difference of small integers,
;;  * and those bound outside the loop that no operation on small integers
;;  * uses, are dropped until none is. A local bound outside is only tested,
;;  * as the copy is entered, and one an operation on other values uses -- a
;;  * flonum bound a loop on raw doubles compares its doubles with, say --
;;  * would only keep the copy from being entered.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @param {list} candidates - The locals taken to be small at first.
;;  * @returns {list} Those that are.
;;  */
(define (small-fixed-point form params body candidates)
  (let* ((used (small-operands form body candidates))
         (failing
          (append
           (filter (lambda (name) (not (or (memq name params) (memq name used)))) candidates)
           (let walk ((node body))
             (case (car node)
               ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
               ((seq) (append-map walk (cadr node)))
               ((let) (append (walk (caddr node)) (walk (cadddr node))))
               ((call)
                (let ((args (caddr node)))
                  (append (append-map walk args)
                          (cond ((not (call-loop node)) '())
                                ((not (= (length args) (length params))) params)
                                (else (filter-map (lambda (param arg)
                                                    (and (memq param candidates)
                                                         (not (small-depth form arg candidates))
                                                         param))
                                                  params args))))))
               (else '()))))))
    (if (any (lambda (name) (memq name candidates)) failing)
        (small-fixed-point form params body
                           (filter (lambda (name) (not (memq name failing))) candidates))
        candidates)))

;; /**
;;  * Whether an IR node holds an inexact constant: a loop that does is one
;;  * whose variables may be doubles. Any other -- counting over integers, say,
;;  * whose variables could be inexact only if they arrived so -- is not run on
;;  * raw doubles at all, rather than carry a second copy whose test fails.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (inexact-constant? node)
  (case (car node)
    ((const) (let ((v (cadr node))) (and (real? v) (inexact? v))))
    ((if) (any inexact-constant? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any inexact-constant? (cadr node)))
    ((let) (or (inexact-constant? (caddr node)) (inexact-constant? (cadddr node))))
    ((call) (any inexact-constant? (caddr node)))
    (else #f)))

;; /**
;;  * Whether a loop's body calls nothing but inlined primitives and the loop
;;  * itself, and makes no procedure: one that can run on raw doubles. The
;;  * body of its copy may also leave, and read elements as raw doubles
;;  * (writes.scm).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {symbol} name - The loop's name.
;;  * @returns {boolean}
;;  */
(define (pure-loop-body? form node name)
  (define (pure? n) (pure-loop-body? form n name))
  (case (car node)
    ((const local global leave) #t)
    ((if) (every pure? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (every pure? (cadr node)))
    ((let) (and (pure? (caddr node)) (pure? (cadddr node))))
    ;; A looping call is its own iteration only if it calls this loop, not one
    ;; around it.
    ((call) (and (every pure? (caddr node))
                 (if (call-loop node)
                     (and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                     (or (raw-read? node) (and (inlined-operator form node) #t)))))
    (else #f)))

;; /**
;;  * The locals a loop on raw doubles holds raw: the loop's variables that
;;  * provably stay inexact -- each arrives as an inexact constant or as a value
;;  * tested when the loop is entered, and each looping call passes it a raw
;;  * double where the locals under consideration are raw -- and those locals
;;  * bound outside the loop, tested on entry too, that some of the loop's
;;  * variables need raw to be held raw themselves. None, unless some loop
;;  * variable is held raw.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} The locals.
;;  */
(define (double-loop-variables form params entries body)
  (let* ((outer (filter (lambda (name) (not (boxed-local? form name)))
                        (operand-locals form body params)))
         (raw (double-fixed-point form params body
                                  (append (filter-map (lambda (param entry)
                                                        (and (or (not (eq? (car entry) 'const))
                                                                 (let ((v (cadr entry)))
                                                                   (and (real? v) (inexact? v))))
                                                             param))
                                                      params entries)
                                          outer)))
         (raw-params (lambda (locals) (filter (lambda (param) (memq param locals)) params))))
    (if (null? (raw-params raw))
        '()
        ;; An outer local the loop's variables do not need raw would only be
        ;; tested, and fail the test when it is exact: an exact bound the
        ;; loop counts to, say.
        (fold (lambda (local kept)
                (if (memq local kept)
                    (let ((without (double-fixed-point form params body (delete local kept))))
                      (if (equal? (raw-params without) (raw-params kept)) without kept))
                    kept))
              raw outer))))

;; /**
;;  * The greatest fixed point of the locals a loop holds raw, from the
;;  * candidates down: those the loop's variables no looping call passes a raw
;;  * double are dropped until none is.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @param {list} candidates - The locals taken to be raw at first.
;;  * @returns {list} Those that are.
;;  */
(define (double-fixed-point form params body candidates)
  (let ((failing (loop-back-failures form params candidates body)))
    (if (null? failing)
        candidates
        (double-fixed-point form params body
                            (filter (lambda (name) (not (memq name failing))) candidates)))))

;; /**
;;  * The locals bound outside a loop that its body passes to arithmetic or a
;;  * comparison: the outer locals a loop on raw doubles could hold raw.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} bound - The locals bound in the loop where it is.
;;  * @returns {list} The locals, each once.
;;  */
(define (operand-locals form node bound)
  (delete-duplicates
    (let walk ((node node) (bound bound))
      (case (car node)
        ((if) (append-map (lambda (n) (walk n bound)) (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map (lambda (n) (walk n bound)) (cadr node)))
        ((let) (append (walk (caddr node) bound) (walk (cadddr node) (cons (cadr node) bound))))
        ((call)
         (let* ((args (caddr node))
                (op (and (not (call-loop node)) (inlined-operator form node))))
           (append (if (and op (assq op double-operators))
                       (filter-map (lambda (arg)
                                     (and (eq? (car arg) 'local) (not (memq (cadr arg) bound)) (cadr arg)))
                                   args)
                       '())
                   (append-map (lambda (n) (walk n bound)) args))))
        (else '())))))

;; /**
;;  * The locals bound outside a loop that its copy on raw doubles holds a
;;  * double of, beside the locals it holds raw: those the body takes as an
;;  * operand of arithmetic or a comparison beside an inexact real held raw, and
;;  * that the copy does not hold raw itself -- a bound it compares a double
;;  * with, say, which the loop's variables do not need raw
;;  * (`double-loop-variables`), and which, held raw, would fail the test as
;;  * the copy is entered whenever it is exact, and boxed again after it would
;;  * come back inexact. Its double, in a variable of the copy's own, made as
;;  * the copy is entered if the local is a number held as a double, exact or
;;  * not, makes the operation JavaScript's (`real-operand?`), and the local is
;;  * left as it was. Not one the copy holds as a small integer, nor a boxed
;;  * one.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {list} The locals, each once.
;;  */
(define (double-partners form params body doubles smalls)
  (delete-duplicates
    (let walk ((node body) (bound params) (doubles doubles))
      (case (car node)
        ((if) (append-map (lambda (n) (walk n bound doubles)) (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map (lambda (n) (walk n bound doubles)) (cadr node)))
        ((let) (append (walk (caddr node) bound doubles)
                       (walk (cadddr node) (cons (cadr node) bound)
                             (if (double-node? form (caddr node) doubles) (cons (cadr node) doubles) doubles))))
        ((call)
         (let* ((args (caddr node))
                (op (and (not (call-loop node)) (inlined-operator form node)))
                ;; The local an operand names, if the other operand is a raw
                ;; double and the local is one to hold a double of.
                (partner (lambda (arg other)
                           (and (eq? (car arg) 'local)
                                (let ((name (cadr arg)))
                                  (and (not (memq name bound)) (not (memq name doubles))
                                       (not (memq name smalls)) (not (boxed-local? form name))
                                       (double-node? form other doubles)
                                       name))))))
           (append (if (and op (assq op double-operators) (= (length args) 2))
                       (filter (lambda (name) name)
                               (list (partner (car args) (cadr args)) (partner (cadr args) (car args))))
                       '())
                   (append-map (lambda (n) (walk n bound doubles)) args))))
        (else '())))))

;; /**
;;  * The variables of `candidates` some looping call in a body does not pass a
;;  * raw double, where the candidates, and the `let`s holding raw doubles, are
;;  * raw; all of the loop's variables for a looping call of another arity.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} candidates - Those taken to be raw.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The variables, perhaps repeated.
;;  */
(define (loop-back-failures form params candidates node)
  (let walk ((node node) (doubles candidates))
    (case (car node)
      ((if) (append-map (lambda (n) (walk n doubles)) (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map (lambda (n) (walk n doubles)) (cadr node)))
      ((let) (append (walk (caddr node) doubles)
                     (walk (cadddr node) (if (double-node? form (caddr node) doubles)
                                             (cons (cadr node) doubles)
                                             doubles))))
      ((call)
       (let ((args (caddr node)))
         (append (append-map (lambda (n) (walk n doubles)) args)
                 (cond ((not (call-loop node)) '())
                       ((not (= (length args) (length params))) params)
                       (else (filter-map (lambda (param arg)
                                           (and (memq param candidates)
                                                (not (double-node? form arg doubles))
                                                param))
                                         params args))))))
      (else '()))))

;; /**
;;  * The indices of the globals a loop's body applies as operators of raw
;;  * doubles, whose bindings the loop on raw doubles needs intact: all but
;;  * those nothing can change (`unit-fixed`), which have no cell to test.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The indices, perhaps repeated.
;;  */
(define (operator-indices form node)
  (case (car node)
    ((if) (append-map (lambda (n) (operator-indices form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (operator-indices form n)) (cadr node)))
    ((let) (append (operator-indices form (caddr node)) (operator-indices form (cadddr node))))
    ((call)
     (append (append-map (lambda (n) (operator-indices form n)) (caddr node))
             (let ((op (and (not (call-loop node)) (inlined-operator form node))))
               (if (and op (assq op double-operators)
                        (eq? (car (cadr node)) 'global)
                        (not (memq (cadr (cadr node)) (unit-fixed (form-unit form)))))
                   (list (global-index (form-unit form) (cadr (cadr node))))
                   '()))))
    (else '())))

;; /**
;;  * Emits the copy of a loop on raw doubles and small integers before the
;;  * ordinary loop: entered when the loop's locals in `doubles` arrive
;;  * inexact, those in `smalls` small, and the operators it uses are intact,
;;  * its doubles unboxed; it returns from the procedure as the loop would, and
;;  * at the head of each iteration, were an operator rebound or one of its
;;  * variables in `smalls` no longer small, leaves, boxes its doubles and goes
;;  * on in the ordinary loop.
;;  *
;;  * What it holds raw or small it holds in variables of its own
;;  * (`copy-variable!`), which give the ordinary loop's theirs only as it
;;  * leaves: JavaScriptCore predicts a variable's type from all its uses, and
;;  * took the shared ones for boxes or for any exact integer there.
;;  *
;;  * Each value it holds raw is unboxed as it is entered under a unary `+`,
;;  * which makes it a number to the engine: JavaScriptCore predicts the
;;  * conditional's value from both its arms, one of which has only ever seen a
;;  * box, and so compared the loop's doubles by its generic path, `sumfp` in
;;  * benchmarks/r7rs/src 4.7 times as long in Safari as with the `+`. V8, which
;;  * follows what each operation has seen, is the same either way.
;;  *
;;  * Nothing in the loop boxes a value or calls anything: a way out of it
;;  * breaks out, and what it returns is made after the loop
;;  * (`deferred-exits`), as the boxing for the ordinary loop is; and the test
;;  * that an operator is intact is JavaScript's rather than a Scheme value's.
;;  * Either, in a branch of the loop, kept V8 from holding the variables raw
;;  * -- once the boxing had been inlined, as it is in a program that has made
;;  * boxes before -- and made `sumfp` in benchmarks/r7rs/src seven times
;;  * slower.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name, which its looping calls call.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @param {list} reals - The locals bound outside the loop it holds a double
;;  *   of, beside them (`double-partners`).
;;  * @param {list} body - The loop's body.
;;  * @param {list} parts - Each local held as the two raw doubles of an
;;  *   inexact complex number, with the locals of its parts, which are among
;;  *   `doubles`; the loop's variables, and its body, have them in its place
;;  *   (`split-complex-loop` in complex.scm).
;;  * @param {list} guarded - The loop's body as written, whose operators the
;;  *   copy needs intact: `body`, or the body `body` was rewritten from.
;;  * @param {list} tests - Those the copy needs on entry besides, for the
;;  *   order its body reads and writes vectors in (`reads-first-body` in
;;  *   writes.scm).
;;  * @returns {unspecified}
;;  */
(define (emit-loop-copy! form name params doubles smalls reals body parts guarded tests)
  (let* ((reads (raw-reads? body))
         ;; On raw doubles: its own, or those it reads elements as.
         (raw (or (pair? doubles) reads))
         (intact (map (lambda (index) (js "W" index ".intact"))
                      (delete-duplicates (append (operator-indices form guarded)
                                                 (read-operator-indices form body)
                                                 (if (pair? parts) (part-operator-indices form guarded) '())))))
         ;; For a local that is a part, its number's entry in `parts`.
         (part-of (lambda (local)
                    (find (lambda (part) (or (eq? (cadr part) local) (eq? (cddr part) local))) parts)))
         (whole (filter (lambda (local) (not (part-of local))) doubles))
         (complex-test (lambda (local)
                         (let ((v (js-local form local)))
                           (js "(" v " instanceof R.Complex && " v ".exact === false)"))))
         (inexact-test (lambda (local)
                         (let ((v (js-local form local)))
                           (js "((typeof " v " === 'number' && !Number.isInteger(" v ")) || " v
                               " instanceof R.Flonum)"))))
         ;; A number held as a double, exact or not, whose double is exactly
         ;; its value: neither a rational nor an integer past 2^53.
         (real-test (lambda (local)
                      (let ((v (js-local form local)))
                        (js "(typeof " v " === 'number' || " v " instanceof R.Flonum)"))))
         (real-doubles (map (lambda (local) (cons local (symbol->string (unshared-temp! form)))) reals))
         (small-test (lambda (v) (js "(typeof " v " === 'number' && (" v " | 0) === " v ")")))
         (small-params (filter (lambda (param) (memq param smalls)) params))
         ;; Each local the copy holds raw, and each of the loop's variables it
         ;; holds small, in a variable of its own: the ordinary loop's are
         ;; left as they were, and given the copy's values only if it leaves.
         ;; A local bound outside the loop and held small is only read.
         (own (append (map (lambda (local) (cons local (copy-variable! form local "_double"))) doubles)
                      (map (lambda (param) (cons param (copy-variable! form param "_small"))) small-params)))
         (own-name (lambda (local) (cdr (assq local own))))
         ;; At the head of an iteration: the operators intact, and the loop's
         ;; variables still small. Locals bound outside it cannot change.
         (staying (append intact (map (lambda (param) (small-test (own-name param))) small-params)))
         (number (begin (set-form-labels! form (+ (form-labels form) 1))
                        (number->string (form-labels form))))
         (label (string-append (if raw "$doubles" "$smalls") number))
         (leave (string-append "$leave" number))
         ;; Whether the copy can leave for the ordinary loop: at the head of
         ;; an iteration, or partway through one, before it has done
         ;; anything (writes.scm).
         (leaving (or (pair? staying) reads (leave-in? body)))
         (body-statements
          (collect-statements form
            (lambda ()
              (set-form-doubles! form doubles)
              (set-form-smalls! form smalls)
              (set-form-reals! form real-doubles)
              (set-form-own! form own)
              (set-form-leave! form leave)
              (set-form-loop-targets!
                form
                (cons (make-loop-target name params #t #f
                                        (lambda (param value) (list 'assign (js (js-local form param)) value))
                                        (list 'continue label))
                      (form-loop-targets form)))
              (emit-statement! form body)
              (set-form-loop-targets! form (cdr (form-loop-targets form)))
              (set-form-doubles! form '())
              (set-form-smalls! form '())
              (set-form-reals! form '())
              (set-form-own! form '())
              (set-form-leave! form #f))))
         ;; A copy on raw doubles makes what it returns after the loop, so as
         ;; to box nothing in it; one on small integers alone boxes nothing,
         ;; and returns where the ordinary loop does.
         (note (and raw (> (return-count body-statements) 1) (symbol->string (unshared-temp! form)))))
    (let-values (((loop-statements returns) (if raw
                                                (deferred-exits body-statements label note)
                                                (values body-statements '()))))
      (let ((statements
             (append
              (map (lambda (local)
                     (let ((part (part-of local)))
                       (list 'assign (js (own-name local))
                             (if part
                                 (js "+" (js-local form (car part)) (if (eq? (cadr part) local) ".real" ".imag"))
                                 (let ((v (js-local form local)))
                                   (js "+(typeof " v " === 'number' ? " v " : " v ".value)"))))))
                   doubles)
              ;; The double of a local the copy holds one of, in a variable of
              ;; its own: the local, exact or not, is left as it was.
              (map (lambda (real)
                     (let ((v (js-local form (car real))))
                       (list 'assign (js (cdr real)) (js "+(typeof " v " === 'number' ? " v " : " v ".value)"))))
                   real-doubles)
              ;; The same value, as the entry test found, but V8 then knows
              ;; the variable for a 32-bit integer at the head of the loop
              ;; and drops the guard's test of it there. Not knowing what
              ;; the procedure was given, it kept the test, which cost `sum`
              ;; in benchmarks/r7rs/src half its speed wherever its loop was
              ;; not inlined into the caller.
              (map (lambda (param)
                     (list 'assign (js (own-name param)) (js (js-local form param) " | 0")))
                   small-params)
              (if leaving (list (list 'open-block leave)) '())
              (list (list 'open-loop label))
              ;; Placed where the body's first statement is, so that a
              ;; debugger stepping round the loop goes from the last step to
              ;; the test, as in the ordinary loop, and not back to the head.
              (if (pair? staying)
                  (let ((guard (list 'guarded (js "!(" (all-of staying) ")")
                                     (list (list 'break leave)))))
                    (list (if (pair? loop-statements) (with-span-of (car loop-statements) guard) guard)))
                  '())
              loop-statements
              (list (list 'close))
              (exit-statements note returns)
              ;; Reached only by the break out of the block: every way out of
              ;; the loop returns, and every other path through it goes round
              ;; again. The ordinary loop goes on from the copy's values, a
              ;; raw double boxed; a local bound outside the loop is as it was.
              (if leaving
                  (cons (list 'close)
                        (filter-map (lambda (param)
                                      (cond ((part-of param)
                                             => (lambda (part)
                                                  (and (eq? (cadr part) param)
                                                       (list 'assign (js (js-local form (car part)))
                                                             (js "new R.Complex(" (own-name param) ", "
                                                                 (own-name (cddr part)) ", false)")))))
                                            ((memq param doubles)
                                             (list 'assign (js (js-local form param))
                                                   (js "R.inexactReal(" (own-name param) ")")))
                                            ((memq param smalls)
                                             (list 'assign (js (js-local form param)) (js (own-name param))))
                                            (else #f)))
                                    params))
                  '()))))
        (emit! form (list 'if (all-of (append (map inexact-test whole)
                                              (map (lambda (part) (complex-test (car part))) parts)
                                              (map (lambda (local) (small-test (js-local form local))) smalls)
                                              (map real-test reals) intact
                                              (map (lambda (test) (entry-test-js form test)) tests)))
                          statements '()))))))

;; /**
;;  * How many `return` statements there are among statements, in their
;;  * branches too.
;;  * @param {list} statements - The statements.
;;  * @returns {integer}
;;  */
(define (return-count statements)
  (fold (lambda (st n)
          (+ n (case (car st)
                 ((return) 1)
                 ((if) (+ (return-count (caddr st)) (return-count (cadddr st))))
                 ((switch) (+ (fold (lambda (c m) (+ m (return-count (cdr c)))) 0 (caddr st))
                              (return-count (cadddr st))))
                 ((guarded) (return-count (caddr st)))
                 (else 0))))
        0
        statements))

;; /**
;;  * A loop's statements with each `return` among them replaced by a break out
;;  * of the loop, which first notes which way out it is, in `note`, if there
;;  * is more than one; and the returns, in the order the notes number them,
;;  * for `exit-statements` to make after the loop. What a return reads -- the
;;  * loop's variables and temporaries -- holds the same after the break.
;;  * @param {list} statements - The loop's statements.
;;  * @param {string} label - The loop's label.
;;  * @param {string|boolean} note - The variable that notes the way out, or
;;  *   #f if there is only one.
;;  * @returns {list} Two values: the statements, and the returns.
;;  */
(define (deferred-exits statements label note)
  (let-values (((statements found) (deferred-exits-in statements label note '())))
    (values statements (reverse found))))

;; /**
;;  * `deferred-exits` from the returns found so far, which come back in
;;  * reverse, the latest first.
;;  * @param {list} statements - The statements.
;;  * @param {string} label - The loop's label.
;;  * @param {string|boolean} note - The variable that notes the way out.
;;  * @param {list} found - The returns found so far, the latest first.
;;  * @returns {list} Two values: the statements, and the returns found.
;;  */
(define (deferred-exits-in statements label note found)
  (let walk ((sts statements) (out '()) (found found))
    (if (null? sts)
        (values (reverse out) found)
        (let ((st (car sts)))
          (case (car st)
            ((return)
             (walk (cdr sts)
                   (cons (if note
                             (list 'break label (string-append note " = " (number->string (length found)) "; "))
                             (list 'break label))
                         out)
                   (cons st found)))
            ((if)
             (let*-values (((then-statements found) (deferred-exits-in (caddr st) label note found))
                           ((else-statements found) (deferred-exits-in (cadddr st) label note found)))
               (walk (cdr sts)
                     (cons (with-span-of st (cons* 'if (cadr st) then-statements else-statements (cddddr st)))
                           out)
                     found)))
            ((switch)
             (let loop-cases ((cases (caddr st)) (acc '()) (found found))
               (if (null? cases)
                   (let-values (((def-stmts found) (deferred-exits-in (cadddr st) label note found)))
                     (walk (cdr sts)
                           (cons (with-span-of st (cons* 'switch (cadr st) (reverse acc) def-stmts (cddddr st)))
                                 out)
                           found))
                   (let-values (((arm-stmts found) (deferred-exits-in (cdar cases) label note found)))
                     (loop-cases (cdr cases) (cons (cons (caar cases) arm-stmts) acc) found)))))
            ((guarded)
             (let-values (((inner found) (deferred-exits-in (caddr st) label note found)))
               (walk (cdr sts)
                     (cons (with-span-of st (cons* 'guarded (cadr st) inner (cdddr st))) out)
                     found)))
            (else (walk (cdr sts) (cons st out) found)))))))

;; /**
;;  * The returns a loop's ways out make after it, each but the last on the
;;  * note of which way out was taken.
;;  * @param {string|boolean} note - The variable that holds the note, or #f
;;  *   if there is only one way out.
;;  * @param {list} returns - The returns, in the order the notes number them.
;;  * @returns {list} The statements.
;;  */
(define (exit-statements note returns)
  (let loop ((k 0) (returns returns))
    (cond ((null? returns) '())
          ((null? (cdr returns)) returns)
          (else (cons (list 'guarded (js note " === " (number->string k)) (list (car returns)))
                      (loop (+ k 1) (cdr returns)))))))

;; /**
;;  * A statement made from another, given the other's span and scope.
;;  * @param {list} old - The statement it is made from.
;;  * @param {list} new - The statement.
;;  * @returns {list} `new`.
;;  */
(define (with-span-of old new)
  (let ((span (statement-span old))
        (scope (statement-scope old)))
    (if span (weak-table-set! statement-spans new span) #f)
    (if scope (weak-table-set! statement-scopes new scope) #f)
    new))

;; ---------------------------------------------------------------------------
;; The twin's blocks
;; ---------------------------------------------------------------------------

;; /**
;;  * Allocates a block of the twin, returning its number, which is its `$pc`.
;;  * @param {form} form - The emission.
;;  * @returns {integer} The block number.
;;  */
(define (new-block! form)
  (let ((n (form-block-count form)))
    (set-form-block-count! form (+ n 1))
    n))

;; /**
;;  * Finishes the current block and directs further statements into another.
;;  * A block is never returned to once left, so finishing it is final.
;;  * @param {form} form - The emission.
;;  * @param {integer} n - The block to continue in.
;;  * @returns {unspecified}
;;  */
(define (switch-to! form n)
  (set-form-blocks! form (cons (cons (form-current form) (reverse (form-out form)))
                               (form-blocks form)))
  (set-form-current! form n)
  (set-form-out! form '()))

;; /**
;;  * Records a suspension point and the block it resumes at, where the fast
;;  * form of this procedure will find it.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The call or capture IR node.
;;  * @param {integer} block - The resume block.
;;  * @returns {unspecified}
;;  */
(define (note-resume-site! form node block)
  (set-form-sites! form (cons (cons node block) (form-sites form))))

;; /**
;;  * The twin's block a suspension point resumes at: the number the fast form
;;  * gave the point, so that a frame either form saves there resumes at the
;;  * same block, whichever form was generated first. The twin's other blocks
;;  * are numbered after the fast form's points (`twin-form`). A point the fast
;;  * form has none of -- there is none -- would take a block of its own.
;;  * @param {form} form - The twin's emission.
;;  * @param {list} node - The call or capture IR node.
;;  * @returns {integer} The block.
;;  */
(define (resume-block! form node)
  (or (weak-table-ref (unit-sites (form-unit form)) node)
      (new-block! form)))

;; /**
;;  * Ends a call in the twin: if the callee reported a capture, spill and
;;  * return; otherwise pass the value to the block after the call, which is
;;  * also where a resumed frame receives it.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The call IR node.
;;  * @param {symbol} result - The temporary holding the call's value.
;;  * @param {function(list): list} placed - The statement the spill is made
;;  *   in, given the spill (`settle-call!`).
;;  * @returns {unspecified}
;;  */
(define (resume-after! form node result placed)
  (let ((resume (resume-block! form node)))
    (note-resume-site! form node resume)
    (emit! form (placed (list 'spill (js result) resume)))
    (emit! form (list 'assign (js "$r") (js result)))
    (emit! form (list 'goto resume))
    (switch-to! form resume)
    (emit! form (list 'assign (js result) (js "$r")))))

;; /**
;;  * A tail `if` in the twin: a branch to one block per arm.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-twin-tail-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (then (new-block! form))
              (other (new-block! form)))
         (emit! form (list 'branch test then other))
         (switch-to! form then)
         (emit-statement! form (cadddr plan))
         (switch-to! form other)
         (emit-statement! form (car (cddddr plan)))))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (arm-blocks (map (lambda (c) (cons (car c) (cons (new-block! form) (cdr c)))) (cdr parts)))
              (other (new-block! form)))
         (emit! form (list 'switch-branch (car parts)
                           (map (lambda (a) (cons (car a) (cadr a))) arm-blocks)
                           other))
         (for-each (lambda (a)
                     (switch-to! form (cadr a))
                     (emit-statement! form (cddr a)))
                   arm-blocks)
         (switch-to! form other)
         (emit-statement! form (cadddr plan))))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (then (new-block! form))
              (other (new-block! form)))
         (emit! form (list 'branch test then other))
         (switch-to! form then)
         (emit-statement! form (caddr node))
         (switch-to! form other)
         (emit-statement! form (cadddr node)))))))

;; /**
;;  * An `if` whose value is wanted, in the twin: each arm assigns a temporary
;;  * and jumps to a join block. The assignment is emitted after the arm's
;;  * value, into whatever block is current then -- a call in the arm resumes in
;;  * a block of its own, and the value is only available there.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {list} The expression holding its value.
;;  */
(define (emit-twin-value-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (result (temp! form))
              (then (new-block! form))
              (other (new-block! form))
              (join (new-block! form))
              (arm (lambda (block branch)
                     (switch-to! form block)
                     (let ((value (emit-value! form branch)))
                       (emit! form (list 'assign (js result) value))
                       (emit! form (list 'goto join))))))
         (emit! form (list 'branch test then other))
         (arm then (cadddr plan))
         (arm other (car (cddddr plan)))
         (switch-to! form join)
         (js result)))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (result (temp! form))
              (arm-blocks (map (lambda (c) (cons (car c) (cons (new-block! form) (cdr c)))) (cdr parts)))
              (other (new-block! form))
              (join (new-block! form))
              (arm (lambda (block branch)
                     (switch-to! form block)
                     (let ((value (emit-value! form branch)))
                       (emit! form (list 'assign (js result) value))
                       (emit! form (list 'goto join))))))
         (emit! form (list 'switch-branch (car parts)
                           (map (lambda (a) (cons (car a) (cadr a))) arm-blocks)
                           other))
         (for-each (lambda (a) (arm (cadr a) (cddr a))) arm-blocks)
         (arm other (cadddr plan))
         (switch-to! form join)
         (js result)))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (result (temp! form))
              (then (new-block! form))
              (other (new-block! form))
              (join (new-block! form))
              (arm (lambda (block branch)
                     (switch-to! form block)
                     (let ((value (emit-value! form branch)))
                       (emit! form (list 'assign (js result) value))
                       (emit! form (list 'goto join))))))
         (emit! form (list 'branch test then other))
         (arm then (caddr node))
         (arm other (cadddr node))
         (switch-to! form join)
         (js result))))))

;; ---------------------------------------------------------------------------
;; Whole procedures
;; ---------------------------------------------------------------------------

;; /**
;;  * The line that begins a procedure's fast form by testing how many
;;  * arguments it was called with, and reports a wrong count as the
;;  * interpreter reports one for a closure (`R.wrongArity`). Every call from
;;  * Scheme arrives here, from compiled code directly and from the
;;  * interpreter through the raw entry; a call from JavaScript arrives fitted
;;  * to the parameters (`createCompiledProcedure` in
;;  * `src/core/interpreter/values.js`). A procedure taking any number of
;;  * arguments has no test.
;;  *
;;  * @param {list} ir - The lambda IR node.
;;  * @returns {list} Lines of JavaScript: one, or none.
;;  */
(define (arity-guard ir)
  (let ((required (length (lambda-params ir)))
        (rest (lambda-rest ir)))
    (if (and rest (= required 0))
        '()
        (list (string-append "if (arguments.length " (if rest "< " "!== ") (number->string required)
                             ") R.wrongArity(" (js-string (or (lambda-name ir) "anonymous")) ", "
                             (number->string required) ", " (if rest "true" "false")
                             ", arguments.length);")))))

;; /**
;;  * Binds a function to a JavaScript name, made under the Scheme name it is
;;  * to show.
;;  *
;;  * A JavaScript engine names a stack frame, in a trace or a profile, by its
;;  * function's `name`, which for a function made as a property's value is the
;;  * property's key. So a function made under the Scheme procedure's name shows
;;  * as that procedure, where a declaration would show as its JavaScript name,
;;  * `$proc`, the same for every procedure. Setting `name` after the fact would
;;  * show the same, but reconfigures the function's own property, which leaves
;;  * every property of it slow to read -- and compiled code reads a callee's
;;  * properties on every call.
;;  *
;;  * From its head's `function`, it is a range of the procedure's scope, a
;;  * frame, if the unit has scopes: DevTools names a frame by the scope at its
;;  * function's start, and in a factory the declaration is a statement of the
;;  * factory's, which a pause there is in.
;;  *
;;  * @param {form} form - The emission it is made from.
;;  * @param {string} binding - The JavaScript name it is bound to.
;;  * @param {string} key - The name it shows as, as a JavaScript string
;;  *   literal (`js-string`), made once for both of a procedure's forms.
;;  * @param {string} header - The function's head, `function (...)`.
;;  * @param {list} body - Its body's items.
;;  * @returns {list} The items of a `const` declaration.
;;  */
(define (named-function form binding key header body)
  (let ((declaration (string-append "const " binding " = { " key ": ")))
    (in-procedure-scope form (string-length declaration)
      (list (string-append declaration header " {")
            (vector "  " (with-entry-placed body))
            (string-append "} }[" key "];")))))

;; /**
;;  * The items of a procedure's function as a range of its scope, a frame,
;;  * if the unit has scopes.
;;  * @param {form} form - The emission.
;;  * @param {integer} column - Where in the first line the function begins.
;;  * @param {list} items - The items.
;;  * @returns {list}
;;  */
(define (in-procedure-scope form column items)
  (let ((scope (scope-of-node (unit-source-scopes (form-unit form)) (form-ir form))))
    (if scope
        (list (make-ranged-items (list scope) #t (local-binder (form-unit form) (form-ir form)) column items))
        items)))

;; /**
;;  * The items of a procedure's factory as a range of each scope the
;;  * procedure is in, but the file's, if the unit has scopes: its own
;;  * functions are inside, and what reads a variable of those scopes there
;;  * is the factory's parameter, if the procedure captured it.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @param {list} items - The items.
;;  * @returns {list}
;;  */
(define (in-enclosing-scopes u lam items)
  (let* ((scope (scope-of-node (unit-source-scopes u) lam))
         (enclosing (if scope (enclosing-scopes scope) '())))
    (if (pair? enclosing)
        (list (make-ranged-items enclosing #f (local-binder u lam) 0 items))
        items)))

;; /**
;;  * The JavaScript that reads a Scheme local in a procedure's function and
;;  * its factory: its name there, a boxed one through its box; or #f, where
;;  * the function neither binds nor captures it.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @returns {procedure} From a renamed local to the JavaScript, or #f.
;;  */
(define (local-binder u lam)
  (let ((names (function-names u lam))
        (plan (unit-plan u)))
    (lambda (local)
      (let ((name (weak-table-ref (local-names-by-local names) local)))
        (and name (if (boxed? plan local) (string-append name "[0]") name))))))

;; /**
;;  * A function's body, with the lines before its first placed line -- its
;;  * entry: the declarations, the checks of its arguments and the stack, the
;;  * resumable form's restoring of its frame, a loop's head -- placed where
;;  * that line is. A debugger then stops at a procedure's entry showing its
;;  * first expression, and steps over the two as one, where the entry would
;;  * otherwise be shown as the compiled code, which no Scheme line maps to.
;;  * @param {list} items - The body's items.
;;  * @returns {list} Them, the entry placed.
;;  */
(define (with-entry-placed items)
  (let ((first (first-span items)))
    (if first (car (place-until-span items first)) items)))

;; /**
;;  * The span of the first placed line among items, in order, or #f.
;;  * @param {list} items - Items.
;;  * @returns {object|boolean}
;;  */
(define (first-span items)
  (any (lambda (item)
         (cond ((pair? item) (cdr item))
               ((string? item) #f)
               (else (first-span (group-items item)))))
       items))

;; /**
;;  * Items with every line before the first placed one placed at a span.
;;  * @param {list} items - Items.
;;  * @param {object} span - The span.
;;  * @returns {pair} (items . reached?), whether the first placed line was
;;  *   among them, after which nothing more is placed.
;;  */
(define (place-until-span items span)
  (if (null? items)
      (cons '() #f)
      (let ((item (car items)))
        (cond ((pair? item) (cons items #t))
              ((string? item)
               (let ((rest (place-until-span (cdr items) span)))
                 (cons (cons (cons item span) (car rest)) (cdr rest))))
              (else
               (let ((inner (place-until-span (group-items item) span)))
                 (if (cdr inner)
                     (cons (cons (group-with-items item (car inner)) (cdr items)) #t)
                     (let ((rest (place-until-span (cdr items) span)))
                       (cons (cons (group-with-items item (car inner)) (car rest)) (cdr rest))))))))))

;; /**
;;  * The items of a group of them: an indented group, a scoped or a ranged.
;;  * @param {vector|scoped-items|ranged-items} item - The group.
;;  * @returns {list}
;;  */
(define (group-items item)
  (cond ((vector? item) (vector-ref item 1))
        ((scoped-items? item) (scoped-items-items item))
        (else (ranged-items-items item))))

;; /**
;;  * A group like another, of other items.
;;  * @param {vector|scoped-items|ranged-items} item - The group.
;;  * @param {list} items - The items.
;;  * @returns {vector|scoped-items|ranged-items}
;;  */
(define (group-with-items item items)
  (cond ((vector? item) (vector (vector-ref item 0) items))
        ((scoped-items? item) (make-scoped-items (scoped-items-scope item) items))
        (else (make-ranged-items (ranged-items-scopes item) (ranged-items-frame? item)
                                 (ranged-items-binder item) (ranged-items-column item) items))))

;; ---------------------------------------------------------------------------
;; Procedures on raw doubles: src/compiler/raw.scm
;; ---------------------------------------------------------------------------

;; /**
;;  * The fast form of a procedure, as a JavaScript function bound to a name.
;;  *
;;  * A boxed parameter arrives as a plain value and is boxed on entry, so the
;;  * body, its closures and any frame it spills all reach one binding. A
;;  * rest parameter arrives as JavaScript arguments and is made a Scheme list.
;;  * A procedure with a tail call to itself runs its body in a loop that takes
;;  * in everything a fresh call would redo; only the declarations stay outside.
;;  *
;;  * @param {string} name - The JavaScript name it is bound to.
;;  * @param {string} shown - The name it shows as, as a JavaScript string
;;  *   literal (`named-function`).
;;  * @param {list} ir - The lambda IR node.
;;  * @param {unit} u - The unit.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @returns {list} Its items.
;;  */
(define (fast-form name shown ir u path)
  (let ((form (new-form name ir u 'fast path))
        (lifted? (lifted-loop-lambda? ir)))
    (emit-define-boxes! form (lambda-body ir))
    (emit-statement! form (lambda-body ir))
    (weak-table-set! temporaries-taken ir (form-counter form))
    (note-fast-sites! form)
    (if lifted?
        (weak-table-set! lifted-suspends ir (and (or (> (weak-table-ref site-counts ir) 0)
                                                     (form-depth form))
                                                 #t)))
    (let* ((rest (lambda-rest ir))
           (free (if lifted?
                     (map (lambda (v) (js-name form v)) (plan-free-of (plan-of form) ir))
                     '()))
           (params (map (lambda (p) (js-name form p)) (lambda-params ir)))
           (arguments (append free params
                              (if rest (list (string-append "..." (js-name form rest) "$raw")) '())))
           (signature (string-join arguments ", "))
           (prologue
             (append
               (cond ((not rest) '())
                     ;; Made a list where it is first used as one.
                     ((form-lazy-rest form) (list (string-append "let " (js-name form rest) ";")))
                     (else
                      (let ((list-expr (string-append "R.listFrom(" (js-name form rest) "$raw)")))
                        (list (string-append "let " (js-name form rest) " = "
                                             (if (boxed-local? form rest)
                                                 (string-append "[" list-expr "]")
                                                 list-expr)
                                             ";")))))
               (map (lambda (p) (string-append (js-name form p) " = [" (js-name form p) "];"))
                    (filter (lambda (p) (boxed-local? form p)) (lambda-params ir)))))
           (declared (reverse (form-declared form)))
           (declaration (if (null? declared)
                            '()
                            (list (string-append "let " (string-join (map symbol->string declared) ", ") ";"))))
           (body (append-map (lambda (st) (statement-lines form st)) (reverse (form-out form))))
           (raw (let ((entry (and (not lifted?) (raw-entry form))))
                  (weak-table-set! raw-entries ir entry)
                  entry))
           (entry (if lifted?
                      (depth-entry form arguments)
                      (append (if (entry-way-back-cell form) (way-back form ir name arguments) '())
                              (arity-guard ir)
                              (if raw (raw-entry-head raw) '())
                              (depth-entry form arguments))))
           (items (if (form-loops form)
                      (append declaration entry
                              (list "$loop: for (;;) {" (vector "  " (append prologue body)) "}"))
                      (append declaration entry prologue body))))
      (named-function form name shown (string-append "function (" signature ")") items))))

;; /**
;;  * How many temporaries and nested procedures the fast form of each
;;  * procedure numbered, by its lambda IR node, for the resumable form,
;;  * generated after it, to check its own against (`check-temporaries!`).
;;  */
(define temporaries-taken (make-weak-table))

;; /**
;;  * Notes, once a fast form is whole, what its suspension points are and what
;;  * a frame saved at each holds, for its resumable form, made after it: each
;;  * point's number by its node, how many points there are, and each one's
;;  * frame (`fast-frames` in liveness.scm). Its own frames are what it renders.
;;  * A frame can hold the locals the resumable form restores -- every local
;;  * declared but the temporaries of the copy of a loop, which the resumable
;;  * form has none of and no frame needs -- and the parameters.
;;  * @param {form} form - The fast form's emission, after its body.
;;  * @returns {unspecified}
;;  */
(define (note-fast-sites! form)
  (let* ((ir (form-ir form))
         (sites (unit-sites (form-unit form)))
         (rest (lambda-rest ir))
         (slots (delete-duplicates
                  (append (remove unshared-temporary? (reverse (form-declared form)))
                          (map (lambda (p) (js-local form p)) (lambda-params ir))
                          (if rest (list (js-local form rest)) '())
                          (captured-by-frames form))
                  eq?))
         (aliases (if (form-lazy-rest form)
                      (list (cons (car (rest-list form)) (js-local form (form-lazy-rest form))))
                      '()))
         (frames (fast-frames (reverse (form-out form)) (form-loops form) slots aliases)))
    (for-each (lambda (site) (weak-table-set! sites (car site) (cdr site))) (form-sites form))
    (set-form-frames! form frames)
    (weak-table-set! site-counts ir (length (form-sites form)))
    (weak-table-set! site-frames ir frames)))

;; /**
;;  * How many suspension points each procedure's fast form has, and what a
;;  * frame saved at each holds, by its lambda IR node (`note-fast-sites!`).
;;  */
(define site-counts (make-weak-table))
(define site-frames (make-weak-table))

;; /**
;;  * What a nested procedure's frames save besides its own locals: what its
;;  * factory gives its function -- its free variables and the `letrec` names
;;  * it binds itself by -- and the procedure and its fast form, which a tail
;;  * call through a global to itself is compared with (`self-loop-test`).
;;  * Its resumable form is the unit's, one for every closure of it, so finds
;;  * them in the frame it resumes rather than around it. The unit's own
;;  * procedure has none: its resumable form is beside it.
;;  * @param {form} form - Either form's emission.
;;  * @returns {list} Their JavaScript names, as symbols.
;;  */
(define (captured-by-frames form)
  (cond ((string=? (form-path form) "") '())
        ((lifted-loop-lambda? (form-ir form))
         (map (lambda (v) (js-local form v)) (plan-free-of (plan-of form) (form-ir form))))
        (else
         (let ((plan (plan-of form))
               (lam (form-ir form)))
           (append (map (lambda (v) (js-local form v))
                        (append (plan-free-of plan lam) (plan-self-of plan lam)))
                   (list (string->symbol (procedure-name form))))))))

;; /**
;;  * Whether a local is one of the temporaries only the fast form has, for the
;;  * copy of a loop (`unshared-temp!`).
;;  * @param {symbol} sym - The local.
;;  * @returns {boolean}
;;  */
(define (unshared-temporary? sym)
  (let ((s (symbol->string sym)))
    (and (temporary? sym) (char=? (string-ref s 1) #\u))))

;; /**
;;  * Raises if the resumable form of a procedure numbered as many temporaries
;;  * as the fast form did not; those the fast form took for a loop on raw
;;  * doubles, which the resumable form does not have, are named and numbered
;;  * apart (`unshared-temp!`). The two must give the same value the same
;;  * name, since a frame the fast form saves the resumable form restores by
;;  * name, so they take the same temporaries in the same order -- and a
;;  * difference, which would resume a frame with a value in the wrong place,
;;  * is a fault of the compiler's, which declines the procedure (`unless-
;;  * failing` in driver.scm) and which the test suites report. Equal counts
;;  * do not prove the same order, which a resumed frame tests
;;  * (`tests/tiers/double_loop_tests.scm`).
;;  * @param {form} form - The resumable form's emission, done.
;;  * @returns {unspecified}
;;  */
(define (check-temporaries! form)
  (let ((taken (weak-table-ref temporaries-taken (form-ir form)))
        (shared (form-counter form)))
    (if (and taken (not (= taken shared)))
        (error (string-append "emit: the two forms of " (form-name form) " numbered "
                              (number->string taken) " and " (number->string shared)
                              " temporaries")))))

;; ---------------------------------------------------------------------------
;; A way back to the interpreter
;; ---------------------------------------------------------------------------
;;
;; The REPL's debugger pauses only in interpreted code, and runs a procedure
;; the tier compiled as the closure it was compiled over while it needs to
;; (`interpret-compiled-over!` in library_system.scm). A procedure compiled
;; code makes has no closure behind it. While the tier compiles for DevTools,
;; which compiles a page's top-level forms and definitions' values whole, each
;; such procedure is given a way back: its fast form first asks whether the
;; debugger runs it interpreted (`$dbg`, the interpreter's), and if so makes,
;; once, the closure of the lambda it came from, over what it captured, and
;; runs the call as that (`wayBack` and `closureOver` in
;; src/compiler/runtime.js). A variable it captured is passed by value, or,
;; assigned, by the box the compiled code holds it in, which the closure's
;; frame reads and writes, so the two share it.
;;
;; Generated so while the tier compiles for DevTools, and, asking another cell,
;; for code the tier compiles with an imported primitive taken for the
;; primitive (`fixed-primitives` in driver.scm): should the import change, the
;; debugger assigning it or the unit defining the name, every procedure of
;; such code, the one compiled over a closure too, runs as an interpreted
;; closure from then on (`Interpreter.fallbackCell`).

;; /**
;;  * The line that begins a procedure compiled code makes, with a way back to
;;  * an interpreted closure; none if the lambda it came from is not known, or
;;  * a local it reads is not to hand, when it stays compiled. The debugger
;;  * may decline a closure (`wayBack` answers null), and then the procedure
;;  * runs on compiled; falling back never declines, so there the line is only
;;  * a call (`fallback-way-back`).
;;  * @param {form} form - The procedure's fast form's emission.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {string} proc - The name its fast form is bound to.
;;  * @param {list} arguments - Its arguments, as JavaScript text.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (way-back form lam proc arguments)
  (let ((core (lambda-core lam))
        (frame (way-back-frame form lam)))
    (cond ((not core)
           (if (eq? (unit-ways-back? (form-unit form)) 'fallback) (set-unit-unbacked! (form-unit form) #t))
           '())
          ((eq? (unit-ways-back? (form-unit form)) 'fallback)
           (fallback-way-back form lam proc arguments core frame))
          (else
           (let ((dbg (runtime form (entry-way-back-cell form))))
             (list (string-append
                     "if (" dbg ".which !== false) { const $c = R.wayBack(" (procedure-value-name form) ", " dbg
                     ", () => R.closureOver(E, " (constant (form-unit form) core) ", [" frame "])); "
                     "if ($c !== null) return " (runtime form '$tailCall) "($c, [" (string-join arguments ", ")
                     "]); }")))))))

;; /**
;;  * The line that begins a procedure of code that falls back, should an
;;  * import it took for its primitive change: it calls the procedure's way
;;  * back, a function of the unit's, with the procedure, what its closure's
;;  * frame reads, and its arguments, and the function makes the closure, once,
;;  * and calls it with them.
;;  *
;;  * Only a call, because every procedure of such code begins so, and a
;;  * branch never taken still counts toward what V8 will inline: making the
;;  * closure and the call in the procedure itself cost `cpstak` compiled in
;;  * the process 1.29 times its time and `takl` 1.09, where the call alone
;;  * costs what a branch that only throws does
;;  * (`benchmarks/results/fallback-entry-2026-11-28/`).
;;  *
;;  * The function's parameters are named as the procedure names what its
;;  * frame reads -- a variable it captured, the name a `letrec` gave it -- so
;;  * the frame is written in it as in the procedure (`way-back-frame`); a
;;  * constant it reads is the unit's.
;;  * @param {form} form - The procedure's fast form's emission.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {string} proc - The name its fast form is bound to.
;;  * @param {list} arguments - Its arguments, as JavaScript text.
;;  * @param {list} core - The lambda's core form, which the closure is made of.
;;  * @param {string} frame - The closure's frame (`way-back-frame`).
;;  * @returns {list} Lines of JavaScript: one.
;;  */
(define (fallback-way-back form lam proc arguments core frame)
  (let* ((u (form-unit form))
         (plan (plan-of form))
         (held (delete-duplicates
                (map (lambda (v) (js-name form v)) (append (plan-free-of plan lam) (plan-self-of plan lam)))
                string=?))
         (back (string-append proc "$back"))
         (fb (runtime form '$fb)))
    (set-unit-factories!
     u (cons (list (string-append "function " back "(" (string-join (cons "$p" (append held arguments)) ", ")
                                  ") { return " (runtime form '$tailCall) "(R.wayBack($p, " fb
                                  ", () => R.closureOver(E, " (constant u core) ", [" frame "])), ["
                                  (string-join arguments ", ") "]); }"))
             (unit-factories u)))
    (list (string-append "if (" fb ".which !== false) return " back "("
                         (string-join (cons (procedure-value-name form) (append held arguments)) ", ")
                         ");"))))

;; /**
;;  * What the frame of a procedure's interpreted closure binds, as the
;;  * elements of a JavaScript array, three to a variable: its name, its value,
;;  * and whether the value is the variable's box. A variable it captured is
;;  * its factory's parameter; the name a `letrec` gave it, the procedure
;;  * itself; and a local bound to a constant, which the code reads as the
;;  * constant but the lambda by its name, the constant.
;;  * @param {form} form - The procedure's fast form's emission.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {string}
;;  */
(define (way-back-frame form lam)
  (let* ((plan (plan-of form))
         (u (form-unit form))
         (entry (lambda (name value box?)
                  (string-append (js-string (symbol->string name)) ", " value ", " (if box? "true" "false"))))
         (captured (map (lambda (v) (entry v (js-name form v) (boxed? plan v))) (plan-free-of plan lam)))
         (own (map (lambda (v) (entry v (js-name form v) #f)) (plan-self-of plan lam)))
         (constants (map (lambda (c) (entry (constant-origin c) (constant u (cadr c)) #f))
                         (constants-read-within lam))))
    (string-join (append captured own constants) ", ")))

;; /**
;;  * The constants a lambda's code has for locals bound outside it, once each.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} `const` IR nodes.
;;  */
(define (constants-read-within lam)
  (let ((bound (append-map names-bound-by (ir-find binding-node? lam))))
    (let keep ((consts (ir-find (lambda (n) (and (eq? (car n) 'const) (constant-origin n))) lam))
               (seen '()))
      (cond ((null? consts) '())
            ((or (memq (constant-origin (car consts)) seen) (memq (constant-origin (car consts)) bound))
             (keep (cdr consts) seen))
            (else (cons (car consts) (keep (cdr consts) (cons (constant-origin (car consts)) seen))))))))

;; /**
;;  * Whether an IR node binds names.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (binding-node? node) (and (memq (car node) '(lambda let letrec define)) #t))

;; /**
;;  * The names an IR node binds.
;;  * @param {list} node - A `lambda`, `let`, `letrec` or `define` node.
;;  * @returns {list}
;;  */
(define (names-bound-by node)
  (case (car node)
    ((lambda) (parameters-in-order node))
    ((let define) (list (cadr node)))
    ((letrec) (cadr node))
    (else '())))

;; /**
;;  * The resumable form of a procedure, as a JavaScript function bound to a
;;  * name.
;;  *
;;  * It takes no argument list: everything, a rest parameter included, arrives
;;  * in the frame `$f`, and for a nested procedure, whose resumable form is
;;  * the unit's, made once for all its closures, so do its free variables and
;;  * itself (`captured-by-frames`). Generated after the fast form, it resumes
;;  * each of the fast form's suspension points at the block of the number the
;;  * fast form gave it (`resume-block!`), its other blocks numbered after
;;  * those, and saves at each the frame the fast form saves there, which holds
;;  * at least what it reads where it resumes: made later, it checks that
;;  * (`check-frames!`), and made with its fast form, it checks only where the
;;  * frames are to be checked (`check-resumable-frames!`), since the check is
;;  * a liveness of its own, which made builds 2.5% longer. Restoring names
;;  * every local; one that was not saved comes back undefined, which is safe
;;  * because it is dead there.
;;  *
;;  * @param {string} name - The JavaScript name it is bound to.
;;  * @param {string} shown - The name it shows as, as a JavaScript string
;;  *   literal (`named-function`): the procedure's, as the fast form's, since
;;  *   a frame resumed is the same procedure's frame.
;;  * @param {list} ir - The lambda IR node.
;;  * @param {unit} u - The unit.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} [late] - Made when first needed: the names it is given
;;  *   after its own three, what it would otherwise find around it
;;  * (`late-twin-code`); it is then bound to `$late`.
;;  * @returns {list} Its items.
;;  */
(define (twin-form name shown ir u path . late)
  (let ((form (new-form name ir u 'twin path)))
    (set-form-block-count! form (+ (or (weak-table-ref site-counts ir)
                                       (error "emit: a resumable form made before its fast form" name))
                                   1))
    ;; In block zero, so a fresh entry makes the boxes and a resume, which
    ;; always enters later, takes them from the frame.
    (emit-define-boxes! form (lambda-body ir))
    (emit-statement! form (lambda-body ir))
    (check-temporaries! form)
    (switch-to! form -1)
    (let* ((blocks (map cdr (sort-blocks name (filter (lambda (b) (>= (car b) 0)) (form-blocks form)))))
           (rest (lambda-rest ir))
           (slots (delete-duplicates (append (reverse (form-declared form))
                                             (map (lambda (p) (js-local form p)) (lambda-params ir))
                                             (if rest (list (js-local form rest)) '())
                                             (captured-by-frames form))
                                     eq?)))
      (set-form-frames! form (or (weak-table-ref site-frames ir) '()))
      (if (or (pair? late) frames-checked?)
          (check-frames! form blocks slots))
      (let ((names (string-join (map symbol->string slots) ", "))
            (cases (let number ((blocks blocks) (i 0))
                     (if (null? blocks)
                         '()
                         (cons (string-append "    case " (number->string i) ":")
                               (cons (vector "      " (append-map (lambda (st) (statement-lines form st))
                                                                  (car blocks)))
                                     (number (cdr blocks) (+ i 1))))))))
        (named-function form (if (pair? late) "$late" name) shown
          (string-append "function ($pc, $f, $r"
                         (if (pair? late) (string-append ", " (string-join (car late) ", ")) "")
                         ")")
          (append (if (null? slots)
                      '()
                      (list (string-append "let " names ";")
                            (string-append "({ " names " } = $f);")))
                  (depth-entry form '())
                  (list "for (;;) switch ($pc) {")
                  cases
                  (list (string-append "    default: throw new Error('" name ": bad resume point ' + $pc);")
                        "}")))))))

;; /**
;;  * The locals a frame suspended at a resume block saves.
;;  * @param {form} form - An emission, its frames found.
;;  * @param {integer} block - The resume block, the suspension point's number.
;;  * @returns {list} The locals.
;;  */
(define (form-frame form block)
  (cond ((assv block (form-frames form)) => cdr) (else '())))

;; /**
;;  * Raises unless each frame the fast form saves holds every local the
;;  * resumable form reads where it resumes that frame, by a liveness over the
;;  * resumable form's own blocks: the frames are found over the fast form's
;;  * statements, and a local they missed would come back undefined where it is
;;  * read. Saving more is only larger. Like `check-temporaries!`, a failure is
;;  * the compiler's.
;;  * @param {form} form - The resumable form's emission, its frames the fast
;;  *   form's.
;;  * @param {list} blocks - Its blocks' statements, in order.
;;  * @param {list} slots - The locals it restores.
;;  * @returns {unspecified}
;;  */
(define (check-frames! form blocks slots)
  (let* ((live (live-in blocks))
         (numbered (numbered-locals (liveness-numbering live) slots)))
    (for-each (lambda (site)
                (let* ((block (cdr site))
                       (frame (form-frame form block))
                       (missing (remove (lambda (local) (memq local frame))
                                        (members numbered (vector-ref (liveness-live live) block)))))
                  (if (pair? missing)
                      (error (string-append "emit: a frame the fast form of " (form-name form)
                                            " saves at its suspension point "
                                            (number->string block) " lacks "
                                            (string-join (map symbol->string missing) ", "))))))
              (form-sites form))))

;; /**
;;  * Whether a resumable form made with its fast form checks the frames the
;;  * fast form saves (`check-frames!`). One made later always does: it is
;;  * made seldom, and the check is cheap beside making it.
;;  */
(define frames-checked? #f)

;; /**
;;  * Has every resumable form made from now on check the frames the fast form
;;  * saves: what the build steps that make the prebuilt tables ask, so that the
;;  * libraries' every procedure is checked as the tests run, and the compiler's
;;  * harnesses.
;;  * @returns {unspecified}
;;  */
(define (check-resumable-frames!)
  (set! frames-checked? #t))

;; /**
;;  * Blocks sorted by number, which run from zero with none missing: each of
;;  * the fast form's suspension points must have the block of its number.
;;  * @param {string} name - The resumable form's name, for the error.
;;  * @param {list} blocks - (number . statements) pairs.
;;  * @returns {list} The same pairs, in order.
;;  */
(define (sort-blocks name blocks)
  (let ((table (make-vector (length blocks) #f)))
    (for-each (lambda (b)
                (if (>= (car b) (vector-length table))
                    (error "emit: a resumable form with a block missing" name))
                (vector-set! table (car b) b))
              blocks)
    (let ((sorted (vector->list table)))
      (if (memq #f sorted) (error "emit: a resumable form with a block missing" name))
      sorted)))

;; ---------------------------------------------------------------------------
;; Nested procedures and the unit
;; ---------------------------------------------------------------------------

;; /**
;;  * The factory for a nested procedure, emitting it the first time it is asked
;;  * for. Both forms of a parent ask for the same node and get the same one.
;;  * Recorded before emitting, so anything reached while emitting it finds the
;;  * name instead of starting again.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The nested procedure's name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {string} The factory's name.
;;  */
;; /**
;;  * Lambda IR nodes emitted as lifted direct-parameter loop helpers, and
;;  * whether each can suspend or return a pending tail call (by lambda node).
;;  */
(define lifted-lambdas (make-weak-table))
(define lifted-suspends (make-weak-table))

;; /**
;;  * Whether a lambda IR node is emitted as a lifted loop helper rather than a
;;  * closure factory.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {boolean}
;;  */
(define (lifted-loop-lambda? lam)
  (and (weak-table-ref lifted-lambdas lam) #t))

;; /**
;;  * The unit-level helper function for a lifted value-position loop, emitting
;;  * it the first time it is asked for. Both forms of its parent ask for the
;;  * same node and get the same helper name.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The helper's JavaScript name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {string} The helper's JavaScript name.
;;  */
(define (lifted-loop-for! u proc path lam)
  (or (cond ((assq lam (unit-emitted u)) => cdr) (else #f))
      (begin
        (weak-table-set! lifted-lambdas lam #t)
        (set-unit-emitted! u (cons (cons lam proc) (unit-emitted u)))
        (let ((items (render-lifted-loop u proc path lam)))
          (set-unit-factories! u (cons items (unit-factories u))))
        proc)))

;; /**
;;  * Renders a lifted value-position loop as a flat unit-level function taking
;;  * its free variables followed by its loop parameters, with no closure factory
;;  * and no closure context. When the loop can suspend or return a pending tail
;;  * call, emits its descriptor, raw/primitive marks (so stack flushing can
;;  * re-enter it directly), and resumable twin (or late stub); a pure lifted
;;  * loop emits only its fast form.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The helper's JavaScript name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {list} Its items.
;;  */
(define (render-lifted-loop u proc path lam)
  (let* ((shown (js-string (or (lambda-name lam) "loop")))
         ;; The fast form first: it determines suspension sites, depth, and
         ;; whether this lifted loop can suspend or tail-call.
         (fast (fast-form proc shown lam u path))
         (suspends? (weak-table-ref lifted-suspends lam))
         (twin (cond ((zero? (weak-table-ref site-counts lam)) #f)
                     ((unit-late u) (late-stub u proc shown lam path))
                     (else (twin-form (string-append proc "$r") shown lam u path))))
         (descriptor (string-append proc "$i")))
    (if suspends?
        (set-unit-factories! u (cons (append (list (string-append "const " descriptor " = R.compiledLambda("
                                                                  shown ", E);"))
                                             (if twin (in-enclosing-scopes u lam twin) '()))
                                     (unit-factories u))))
    (in-enclosing-scopes u lam
      (append (list (vector "" fast))
              (if suspends?
                  (list (string-append proc "[" (unit-runtime-name u '$RAW) "] = " proc "; "
                                       proc "[" (unit-runtime-name u '$PRIM) "] = " descriptor ";"))
                  '())))))

(define (factory-for! u proc path lam)
  (or (cond ((assq lam (unit-emitted u)) => cdr) (else #f))
      (let ((factory (string-append "$mk" proc)))
        (set-unit-emitted! u (cons (cons lam factory) (unit-emitted u)))
        (let ((items (render-factory u factory proc path lam)))
          (set-unit-factories! u (cons items (unit-factories u))))
        factory)))

;; /**
;;  * A nested procedure as a factory over its free variables, which makes its
;;  * fast form, and the procedure is that: its fast form alone, given its
;;  * lambda's descriptor, the unit's, which marks it a function taking Scheme
;;  * values and says what JavaScript needs of it (`CompiledLambda` in
;;  * src/core/interpreter/values.js), and itself as its raw entry, as a
;;  * primitive is, since a call site looks for the raw entry first and a
;;  * lookup that misses costs every call. A closure is made as often as the
;;  * code making it runs, and a procedure facing JavaScript over the fast
;;  * form, as the unit's own procedure has, was a second function made with
;;  * each and six properties set on it: what faces JavaScript is made the
;;  * first time the procedure crosses into JavaScript (`facingFunction`). A `letrec`
;;  * name the procedure refers to only itself by is declared here and
;;  * assigned before returning, so the recursive call resolves lexically -- a
;;  * named `let` is this shape, and usually a hot loop.
;;  *
;;  * Its resumable form is the unit's, made once rather than with each
;;  * closure, since a closure is made as often as the code making it runs: it
;;  * finds what the factory gives the fast form in the frames the fast form
;;  * saves (`captured-by-frames`). It goes among the unit's items here, before
;;  * the factory, or its stub where it is made later (`late-stub`). One that
;;  * never suspends has none.
;;  * @param {unit} u - The unit.
;;  * @param {string} factory - The factory's name.
;;  * @param {string} proc - The procedure's name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {list} Its items.
;;  */
(define (render-factory u factory proc path lam)
  (let* ((plan (unit-plan u))
         (names (function-names u lam))
         (params (map (lambda (v) (local-name names v)) (plan-free-of plan lam)))
         (own (map (lambda (v) (local-name names v)) (plan-self-of plan lam)))
         ;; A procedure made by a named `let` or an internal definition shows
         ;; as its name; any other, as `anonymous`, as the expander names it.
         (shown (js-string (or (lambda-name lam) "anonymous")))
         ;; The fast form first: it numbers the points it suspends at, which
         ;; the twin resumes at.
         (fast (fast-form proc shown lam u path))
         (twin (cond ((zero? (weak-table-ref site-counts lam)) #f)
                     ((unit-late u) (late-stub u proc shown lam path))
                     (else (twin-form (string-append proc "$r") shown lam u path))))
         (descriptor (string-append proc "$i"))
         (items (append
                  (if (null? own) '() (list (string-append "let " (string-join own ", ") ";")))
                  (list (vector "" fast)
                        (string-append proc "[" (unit-runtime-name u '$RAW) "] = " proc "; "
                                       proc "[" (unit-runtime-name u '$PRIM) "] = " descriptor ";"))
                  (map (lambda (self) (string-append self " = " proc ";")) own)
                  (list (string-append "return " proc ";")))))
    (set-unit-factories! u (cons (append (list (string-append "const " descriptor " = R.compiledLambda("
                                                              shown ", E" (if (lambda-rest lam) ", true" "")
                                                              ");"))
                                         (if twin (in-enclosing-scopes u lam twin) '()))
                                 (unit-factories u)))
    (cons (string-append "function " factory "(" (string-join params ", ") ") {")
          (in-enclosing-scopes u lam (list (vector "  " items) "}")))))

;; /**
;;  * The runtime values call sites and inline expansions use, each with the
;;  * local generated code names it by.
;;  *
;;  * Read from `R` once per procedure rather than at every call site: loading a
;;  * property of the runtime module on every call was worth up to 1.08x on
;;  * call-heavy code.
;;  */
(define runtime-constants
  '(($settle . "R.settleAt")
    ($UNWIND . "R.UNWIND") ($RAW . "R.SCHEME_RAW_CALL")
    ($add . "R.add") ($sub . "R.sub") ($mul . "R.mul") ($div . "R.div")
    ($min2 . "R.min2") ($max2 . "R.max2")
    ($bitAnd . "R.bitAnd") ($bitIor . "R.bitIor") ($bitXor . "R.bitXor") ($bitSet . "R.bitSet")
    ($lt . "R.lt") ($gt . "R.gt") ($le . "R.le") ($ge . "R.ge") ($numEq . "R.numEq")
    ($stack . "R.stack") ($flush . "R.flush") ($tailCall . "R.tailCall") ($PRIM . "R.SCHEME_PRIMITIVE")
    ($notProc . "R.notAProcedure") ($foreign . "R.callForeign")
    ($dbg . "R.debuggingCell(E)") ($fb . "R.fallbackCell(E)")
    ($READS . "R.RECORD_READS") ($WRITES . "R.RECORD_WRITES") ($TESTS . "R.RECORD_TESTS")
    ($MAKES . "R.RECORD_MAKES") ($RTYPE . "R.RECORD_TYPE")
    ($stored . "R.storedToScheme") ($storable . "R.storable")
    ($invoke0 . "R.invoke0") ($invoke1 . "R.invoke1") ($invoke2 . "R.invoke2")
    ($invoke3 . "R.invoke3") ($invoke4 . "R.invoke4") ($invoke5 . "R.invoke5")
    ($construct0 . "R.construct0") ($construct1 . "R.construct1") ($construct2 . "R.construct2")
    ($construct3 . "R.construct3") ($construct4 . "R.construct4") ($construct5 . "R.construct5")
    ($applyList . "R.applyList") ($applyList1 . "R.applyList1") ($applyList2 . "R.applyList2")
    ($applyList3 . "R.applyList3")))

;; /**
;;  * The declaration of the runtime values a unit's code uses, in the order
;;  * `runtime-constants` lists them.
;;  *
;;  * The emitter notes each one as it writes it (`runtime`), rather than
;;  * searching the finished code for them: the code of a large procedure runs
;;  * to hundreds of kilobytes, and reading it back a character at a time was
;;  * about a quarter of what compiling cost the canonical `scheme` program
;;  * under the tier.
;;  *
;;  * @param {list} used - The local names of the runtime values used, as
;;  *   symbols.
;;  * @returns {string} A `const` declaration, or "" if it uses none.
;;  */
(define (runtime-prelude used)
  (let ((declared (filter (lambda (c) (memq (car c) used)) runtime-constants)))
    (if (null? declared)
        ""
        (string-append "const "
                       (string-join (map (lambda (c) (string-append (symbol->string (car c)) " = " (cdr c)))
                                         declared)
                                    ", ")
                       ";"))))

;; /**
;;  * Generates the JavaScript for one lowered top-level procedure.
;;  *
;;  * The result is the body of a function taking the runtime `R`, the
;;  * environment `E` globals resolve in, and the constant pool `K`, and
;;  * returning the procedure. Each global is read through a cell, which its
;;  * resolver `G` finds on the first read, so a forward reference compiles and
;;  * a later redefinition or assignment is seen. A global with an inline
;;  * expansion also gets its primitive's cell and the primitive, for the
;;  * expansion's guard.
;;  *
;;  * @param {list} ir - The procedure's lambda IR node.
;;  * @param {list} globals - The globals it references, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's own binding, read from the library's environment.
;;  * @param {string} name - Its display name.
;;  * @param {list} guarded - The globals with an expansion that are bound to
;;  *   their primitive here, which the caller finds out from the environment.
;;  * @param {boolean|symbol} [ways-back?] - Whether each procedure its code
;;  *   makes can be made an interpreted closure again (`way-back`), when the
;;  *   debugger says (#t), or, `fallback`, each procedure of it when an import
;;  *   taken for its primitive changes; not, by default.
;;  * @param {boolean} [scopes?] - Whether its source map is to have the scopes
;;  *   of its Scheme (scopes.scm); not, by default.
;;  * @param {list} [records] - The globals that hold a record's constructor,
;;  *   predicate, accessor or modifier where it will run, as (global kind .
;;  *   what) (`record-globals` in driver.scm); none, by default.
;;  * @param {list} [fixed] - Those of `guarded` whose binding nothing can
;;  *   change where it will run, so that their expansions test nothing of it
;;  *   (`fixed-primitives` in driver.scm); none, by default.
;;  * @returns {list} (source constants spans scopes unbacked?): the source,
;;  *   its constants, the span of each of its lines, or #f, which its source
;;  *   map is written from, the scopes it gives, or #f (`unit-scopes`), and
;;  *   whether, generated with ways back to fall back by, a procedure was left
;;  *   without one (`unit-unbacked?`).
;;  */
(define (generate-unit ir globals library-globals name guarded . options)
  (let* ((ways-back? (and (pair? options) (car options)))
         (scopes? (and (pair? options) (pair? (cdr options)) (cadr options)))
         (records (if (and (pair? options) (pair? (cdr options)) (pair? (cddr options))) (caddr options) '()))
         (fixed (if (and (pair? options) (pair? (cdr options)) (pair? (cddr options)) (pair? (cdddr options)))
                    (cadddr options)
                    '()))
         (late? (and (pair? options) (pair? (cdr options)) (pair? (cddr options)) (pair? (cdddr options))
                     (pair? (cddddr options)) (car (cddddr options))))
         (late (and late? (make-late-unit #f '() "scheme:///program")))
         (u (make-unit (plan-lifting ir) globals library-globals (global-indices globals) guarded fixed
                       '() '() '() (make-weak-table) '() (make-weak-table) ways-back?
                       (and scopes? (original-scopes ir globals library-globals))
                       records #f '() late (assigned-globals ir)))
         ;; The fast form first: it numbers the points it suspends at and
         ;; finds what a frame saves at each, and the twin resumes them.
         (key (js-string name))
         (fast (fast-form "$proc" key ir u ""))
         (twin (begin (if late (set-late-unit-unit! late u))
                      (if late
                          (late-stub u "$proc" key ir "")
                          (twin-form "$proc$r" key ir u ""))))
         (raw (weak-table-ref raw-entries ir))
         (accessors (global-accessors u))
         (prelude (runtime-prelude (unit-runtime u)))
         (rendered
           ((if (unit-source-scopes u) render-items-with-ranges render-items)
             (in-file-scope u
               (append (if (string=? prelude "") '() (list prelude))
                       accessors
                       (frame-constructors u)
                       (map (lambda (factory) (vector "" factory)) (reverse (unit-factories u)))
                       ;; Placed after factories/lifted helpers so `const $F = { ... }` can
                       ;; reference `const`-bound lifted loop helpers without TDZ errors.
                       (if late (late-declarations u) '())
                       (list (vector "" fast)
                             (vector "" twin))
                       (if raw (list (vector "" (raw-entry-functions raw))) '())
                       (list
                             (string-append "const $proc$js = R.markProcedure($proc, " key ", E"
                                            (if (lambda-rest ir) ", true" "") ");")
                             "$proc$js.$resume = $proc$r;")
                       ;; Kept under its arity for other procedures' entries
                       ;; on raw doubles to call (raw.scm).
                       (if raw
                           (list (string-append "$proc$js.$raw" (number->string (raw-entry-arity raw))
                                                " = $proc$x;"))
                           '())
                       (list "return $proc$js;")))))
         (scopes (unit-source-scopes u)))
    ;; Kept for the twins made later, which need none of the factories' text.
    (set-unit-factories! u '())
    (list (car rendered) (reverse (unit-constants u)) (cadr rendered)
          (and scopes
               (make-unit-scopes (original-scopes-file scopes) (original-scopes-root scopes) (caddr rendered)))
          (unit-unbacked? u))))

;; /**
;;  * The declarations of the cells and accessors of a unit's globals: a
;;  * global's cell, which its resolver `G` finds on the first read; for one
;;  * the unit assigns, its assigner `S`, which `A` makes on the first
;;  * assignment (`R.globalAssigner`); and for one whose primitive an
;;  * expansion guards, the primitive's cell and the primitive
;;  * (`generate-unit`).
;;  *
;;  * What the unit's procedures read on every use -- the cells, the
;;  * assigners, the primitives' cells -- is declared first, and what they
;;  * call only the first time, the resolvers and what makes each assigner,
;;  * after all of it. V8 gives each variable an inner function uses a slot of
;;  * the unit's context, in the order they are declared, and on ARM64 a slot
;;  * more than about 29 in takes an instruction more to read, its offset put
;;  * in a register first. Each global declared whole, its resolver and maker
;;  * beside its cell, put the later cells of a unit that names a dozen
;;  * globals past that: `triangl`'s `attempt`, two slots further on behind
;;  * the assigner of the global it assigns and its maker, ran 1.09-1.12
;;  * times slower in the process, where a unit also begins with the
;;  * runtime's aliases (benchmarks/results/triangl-context-2026-11-29/).
;;  *
;;  * The assigner is kept by a function of the unit's, as the cell is, and
;;  * not by the procedure assigning: written by the procedure itself, on a
;;  * branch taken once an iteration, the unit's variable made the rest of
;;  * the procedure slower on V8 -- `attempt` in
;;  * benchmarks/r7rs/src/triangl.scm, which assigns its answer, built ahead
;;  * of time 96.5 ms an iteration against 88.3 with the write in a function
;;  * (`benchmarks/results/followups-2026-11-29/`).
;;  * @param {unit} u - The unit.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (global-accessors u)
  (define (assigned? g) (memq g (unit-assigned u)))
  (define (literal g)
    (let ((library (assq g (unit-library-globals u))))
      (js-string (symbol->string (if library (cadr library) g)))))
  (define (holder g)
    (let ((library (assq g (unit-library-globals u))))
      (if library (constant u (cddr library)) "E")))
  (define (read-each-use g)
    (let ((i (global-index u g)))
      (cons (string-append "let C" i " = R.UNRESOLVED;"
                           (if (assigned? g) (string-append " let S" i " = null;") ""))
            (if (and (memq g (unit-guarded u)) (not (memq g (unit-fixed u))))
                (list (string-append "const W" i " = R.primitiveCell(" (literal g) "), P" i
                                     " = W" i ".primitive;"))
                '()))))
  (define (called-first-time g)
    (let ((i (global-index u g))
          (in (holder g))
          (name (literal g)))
      (string-append "const G" i " = () => (C" i " === R.UNRESOLVED ? (C" i " = R.globalCell(" in
                                    ", " name ")) : C" i ").v;"
                     (if (assigned? g)
                         (string-append " const A" i " = () => (S" i " = R.globalAssigner(" in ", "
                                        name "));")
                         ""))))
  (append (append-map read-each-use (unit-globals u))
          (map called-first-time (unit-globals u))))

;; ---------------------------------------------------------------------------
;; Resumable forms made when first needed
;; ---------------------------------------------------------------------------
;;
;; A resumable form runs only when a frame of its procedure is resumed, which
;; most procedures' frames never are, and generating it was half of what the
;; tier spent compiling -- the tier compiles as the program runs, so that was
;; up to two fifths of a short program's first run (task 143,
;; benchmarks/results/interpreted-share-2026-10-18/). So code the tier
;; compiles makes each procedure's resumable form the first time one of its
;; frames is resumed. The fast form needs nothing of it: it numbers the points
;; it suspends at and finds what a frame saves at each itself (`suspension`,
;; `note-fast-sites!`). In the resumable form's place is a stub, which faces
;; the runtime as the resumable form did -- a frame saved names it, and the
;; procedure's `$resume` is it -- and, called the first time, has the compiler
;; generate the resumable form from the IR the unit kept, and calls it, then
;; and every time after (`R.lateTwin`, `make-late-twin` in driver.scm).
;;
;; The resumable form made later is a function of its own, outside the unit,
;; so it is given what it would find there: the stub, by which it saves
;; frames, and for the unit's own procedure the procedure and its fast form,
;; to which it loops, as arguments each time -- a nested procedure's
;; resumable form finds its closure's in the frame, as one made with its fast
;; form does (`captured-by-frames`) -- and once, as it is made, the unit's
;; runtime and environment, its nested procedures' factories, and a constant
;; pool of its own. It declares its own cells of the globals it reads, which
;; are the same cells, and the constructors of the frames it saves.
;;
;; Only where the compiler runs beside the code: the prebuilt tables and a
;; program built ahead of time keep every resumable form, made with its fast
;; form, and so does code compiled for DevTools, whose source maps give the
;; scopes of both.


;; /**
;;  * The stub in a procedure's resumable form's place, which makes the
;;  * resumable form the first time it is called and calls it with what it
;;  * needs from around the stub: the stub itself, which the frames it saves
;;  * name, and for the unit's own procedure, the procedure and its fast form.
;;  * A nested procedure's resumable form finds those of its closure in the
;;  * frame (`captured-by-frames`), so its stub is the unit's, one for every
;;  * closure. `$T` and the procedure's number keep the form once made.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The procedure's fast form's name.
;;  * @param {string} shown - The name it shows as, a JavaScript string literal.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {string} path - Its place in the tree of procedures.
;;  * @returns {list} Its items.
;;  */
(define (late-stub u proc shown lam path)
  (let* ((late (unit-late u))
         (index (length (late-unit-procedures late)))
         (cache (string-append "$T" (number->string index)))
         (given (cons (string-append proc "$r")
                      (if (string=? path "") (list (string-append proc "$js") proc) '()))))
    (set-late-unit-procedures! late (cons (list lam proc shown path given) (late-unit-procedures late)))
    (list (string-append "const " proc "$r = { " shown ": function ($pc, $f, $r) { return (" cache " ?? ("
                         cache " = R.lateTwin($L, " (number->string index) ", E, $F)))($pc, $f, $r, "
                         (string-join given ", ") "); } }[" shown "];"))))

;; /**
;;  * The lines a unit whose resumable forms are made later declares for its
;;  * stubs: the unit kept, a place for each made form, and its factories,
;;  * which the made forms call to make the procedures nested in theirs.
;;  * @param {unit} u - The unit, its code generated.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (late-declarations u)
  (let ((count (length (late-unit-procedures (unit-late u)))))
    (list (string-append "const $L = " (constant u (unit-late u)) ";")
          (string-append "let " (string-join (map (lambda (i) (string-append "$T" (number->string i)))
                                                  (iota count))
                                             ", ")
                         ";")
          (string-append "const $F = { " (string-join (map cdr (unit-emitted u)) ", ") " };"))))

;; /**
;;  * The code of a procedure's resumable form, made after its unit's: the body
;;  * of a function of the runtime `R`, the environment `E`, its constant pool
;;  * `K` and the unit's factories `F`, which returns the form, a function
;;  * taking what the stub gives it after its own three (`late-stub`). It is
;;  * generated as the unit would have generated it, in a unit of its own that
;;  * shares the first's names, lifting and globals, so that it names every
;;  * value as the fast form did.
;;  * @param {late-unit} late - The unit's procedures.
;;  * @param {integer} index - The procedure's number.
;;  * @returns {list} (source constants spans).
;;  */
(define (late-twin-code late index)
  (let* ((entries (late-unit-procedures late))
         (entry (list-ref entries (- (length entries) 1 index)))
         (base (late-unit-unit late))
         (u (make-unit (unit-plan base) (unit-globals base) (unit-library-globals base) (unit-global-indices base)
                       (unit-guarded base) (unit-fixed base) '() '() (unit-emitted base) (unit-sites base) '()
                       (unit-names base) (unit-ways-back? base) #f (unit-records base) #f '() #f
                       (unit-assigned base)))
         (lam (car entry))
         (proc (cadr entry))
         (twin (twin-form (string-append proc "$r") (caddr entry) lam u (cadddr entry)
                          (list-ref entry 4))))
    (if (pair? (unit-factories u))
        (error "emit: a resumable form made later met a procedure its unit had not made" proc))
    (let* ((factories (map cdr (unit-emitted u)))
           (prelude (runtime-prelude (unit-runtime u)))
           (rendered (render-items
                       (append (if (string=? prelude "") '() (list prelude))
                               (global-accessors u)
                               (frame-constructors u)
                               (if (null? factories)
                                   '()
                                   (list (string-append "const { " (string-join factories ", ") " } = F;")))
                               (list (vector "" twin) "return $late;")))))
      (list (car rendered) (reverse (unit-constants u)) (cadr rendered)))))

;; /**
;;  * The items of a unit as a range of the file's scope, if it has scopes,
;;  * each global it reads read through its cell.
;;  * @param {unit} u - The unit.
;;  * @param {list} items - The items.
;;  * @returns {list}
;;  */
(define (in-file-scope u items)
  (let ((scopes (unit-source-scopes u)))
    (if scopes
        (list (make-ranged-items (list (original-scopes-root scopes)) #f (lambda (g) (global-read u g)) 0 items))
        items)))

;;; ==========================================================================
;;; src/compiler/complex.scm, but for its record types
;;; ==========================================================================

;;; Loops on complex numbers, held as pairs of raw doubles.
;;;
;;; A loop over an inexact complex number -- `count` in
;;; benchmarks/r7rs/src/mbrotZ.scm, which iterates z := z*z + z0 -- spends its
;;; time making a `Complex` for each product and each sum, through the
;;; runtime's generic arithmetic. The copy of a loop on raw doubles
;;; (`emit-loop-copy!` in emit.scm) can hold such a number as its two parts,
;;; each a raw double, as it holds an inexact real: entered when the number
;;; arrives an inexact complex, its parts read, and made a `Complex` again only
;;; as the copy leaves.
;;;
;;; This file rewrites the loop for that copy rather than teach the copy a
;;; second kind of value. Each local held so becomes two locals, its parts;
;;; `real-part` and `imag-part` of it become the part; and `+`, `-` and `*` of
;;; two such numbers become the arithmetic of their parts, as calls of
;;; JavaScript's operators (`raw-op`), in the order the runtime does them for
;;; two inexact complex numbers (`addComplex`, `subComplex` and `mulComplex` in
;;; runtime.js, `complexAdd` and `complexMul` in
;;; src/core/primitives/math.js), so that the copy computes the same doubles
;;; as the ordinary loop. The copy's own analysis then holds the parts raw.
;;;
;;; A loop's variable, or a local bound outside the loop, is held so only
;;; where each use of it is one of those: a part read, an operand of such
;;; arithmetic beside another such number, or the value passed back to the
;;; loop for a variable held so. Anything else -- the number returned,
;;; compared, bound by a `let`, or combined with a real, which the tower does
;;; differently -- keeps it a Scheme value.

;; /**
;;  * The largest number of nodes the parts of one expression on complex
;;  * numbers may take: each product writes each of its operands' parts twice,
;;  * so a product of products is four times the size, and a long chain of
;;  * them would write out the same arithmetic many times over.
;;  */
(define complex-parts-limit 64)

;; /**
;;  * The operator of a call that is arithmetic on two complex numbers held as
;;  * pairs of raw doubles, inlined where its operands are numbers: `+`, `-` or
;;  * `*` of two operands; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (complex-operator form node)
  (and (eq? (car node) 'call)
       (not (call-loop node))
       (= (length (caddr node)) 2)
       (let ((op (inlined-operator form node)))
         (and (memq op '(+ - *)) op))))

;; /**
;;  * The operator of a call that reads a part of a number, inlined:
;;  * `real-part` or `imag-part` of one operand; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (part-operator form node)
  (and (eq? (car node) 'call)
       (not (call-loop node))
       (= (length (caddr node)) 1)
       (let ((op (inlined-operator form node)))
         (and (memq op '(real-part imag-part)) op))))

;; /**
;;  * Whether a node is an inexact complex number held as two raw doubles,
;;  * where `complexes` are: such a local, or arithmetic of two such nodes.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} complexes - The locals held as pairs of raw doubles.
;;  * @returns {boolean}
;;  */
(define (complex-node? form node complexes)
  (case (car node)
    ((local) (and (memq (cadr node) complexes) #t))
    ((call) (and (complex-operator form node)
                 (every (lambda (arg) (complex-node? form arg complexes)) (caddr node))))
    (else #f)))

;; /**
;;  * The locals of `complexes` a loop's body uses other than as a pair of raw
;;  * doubles serves: as a Scheme value anywhere, and a variable of the loop
;;  * passed anything else by a looping call -- all of them, by a looping call
;;  * of another arity.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} complexes - The locals taken to be held so.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (complex-misuses form name params complexes body)
  (define (held? node) (complex-node? form node complexes))
  (let walk ((node body))
    (case (car node)
      ((local) (if (memq (cadr node) complexes) (list (cadr node)) '()))
      ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map walk (cadr node)))
      ((let) (append (walk (caddr node)) (walk (cadddr node))))
      ((call)
       (let ((args (caddr node)))
         (cond ((and (part-operator form node) (held? (car args))) '())
               ((and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                (if (= (length args) (length params))
                    (append-map (lambda (param arg)
                                  (cond ((not (memq param complexes)) (walk arg))
                                        ((held? arg) '())
                                        (else (cons param (walk arg)))))
                                params args)
                    (append (filter (lambda (param) (memq param complexes)) params)
                            (append-map walk args))))
               (else (append-map walk args)))))
      (else '()))))

;; /**
;;  * The locals a loop's body reads that are bound outside it: neither the
;;  * loop itself, its variables, nor bound by its `let`s.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} bound - The locals bound where it is.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (outer-locals node bound)
  (let walk ((node node) (bound bound))
    (case (car node)
      ((local) (if (memq (cadr node) bound) '() (list (cadr node))))
      ((if) (append-map (lambda (n) (walk n bound)) (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map (lambda (n) (walk n bound)) (cadr node)))
      ((let) (append (walk (caddr node) bound) (walk (cadddr node) (cons (cadr node) bound))))
      ((call) (append-map (lambda (n) (walk n bound)) (cons (cadr node) (caddr node))))
      (else '()))))

;; /**
;;  * The locals a loop's body uses as complex numbers: the operands of its
;;  * part reads and of its `+`, `-` and `*` of two operands that are locals.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (complex-operands form node)
  (case (car node)
    ((if) (append-map (lambda (n) (complex-operands form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (complex-operands form n)) (cadr node)))
    ((let) (append (complex-operands form (caddr node)) (complex-operands form (cadddr node))))
    ((call)
     (append (if (or (part-operator form node) (complex-operator form node))
                 (filter-map (lambda (arg) (and (eq? (car arg) 'local) (cadr arg))) (caddr node))
                 '())
             (append-map (lambda (n) (complex-operands form n)) (caddr node))))
    (else '())))

;; /**
;;  * The locals a loop's copy can hold as pairs of raw doubles: the greatest
;;  * set of the loop's variables and the locals bound outside it that it
;;  * reads, none boxed and each used as a complex number (`complex-operands`),
;;  * such that `complex-misuses` finds none of them misused. A variable whose
;;  * first value is a constant other than an inexact complex number is not
;;  * one: the copy would never be entered. Nor is one only passed back to the
;;  * loop as it is, which the copy keeps as the ordinary loop does, rather
;;  * than enter only when it is complex. None, unless one of the loop's
;;  * variables is held so.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} The locals.
;;  */
(define (complex-loop-locals form name params entries body)
  (let* ((constant-params (filter-map (lambda (param entry)
                                        (and (eq? (car entry) 'const)
                                             (let ((v (cadr entry)))
                                               (not (and (number? v) (not (real? v)) (inexact? v))))
                                             param))
                                      params entries))
         (used (complex-operands form body))
         (candidates (filter (lambda (local)
                               (and (memq local used)
                                    (not (or (memq local constant-params) (boxed-local? form local)))))
                             (delete-duplicates (append params (outer-locals body (cons name params))))))
         (held (let shrink ((complexes candidates))
                 (let ((misused (complex-misuses form name params complexes body)))
                   (if (null? misused)
                       complexes
                       (shrink (filter (lambda (local) (not (memq local misused))) complexes)))))))
    (if (any (lambda (param) (memq param held)) params) held '())))

;; /**
;;  * A call of JavaScript's arithmetic on two raw doubles, which the copy of a
;;  * loop on raw doubles takes as it takes the primitive's (`inlined-operator`
;;  * in emit.scm), but which calls no global.
;;  * @param {symbol} op - `+`, `-` or `*`.
;;  * @param {list} a - The first operand's IR node.
;;  * @param {list} b - The second's.
;;  * @returns {list} A `call` IR node.
;;  */
(define (raw-op op a b)
  (list 'call (list 'raw-op op) (list a b) #f #f))

;; /**
;;  * The parts of a node `complex-node?` accepts, as IR nodes of raw doubles.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The node.
;;  * @param {list} parts - Each local held so, and the locals of its parts.
;;  * @returns {list} Two values: the real part's node and the imaginary part's.
;;  */
(define (complex-parts form node parts)
  (case (car node)
    ((local)
     (let ((part (cdr (assq (cadr node) parts))))
       (values (list 'local (car part) #f #f) (list 'local (cdr part) #f #f))))
    (else
     (let*-values (((ar ai) (complex-parts form (car (caddr node)) parts))
                   ((br bi) (complex-parts form (cadr (caddr node)) parts)))
       (case (complex-operator form node)
         ((+) (values (raw-op '+ ar br) (raw-op '+ ai bi)))
         ((-) (values (raw-op '- ar br) (raw-op '- ai bi)))
         ;; (a+bi)(c+di) = (ac-bd) + (ad+bc)i, as `mulComplex` writes it.
         (else (values (raw-op '- (raw-op '* ar br) (raw-op '* ai bi))
                       (raw-op '+ (raw-op '* ar bi) (raw-op '* ai br)))))))))

;; /**
;;  * How many nodes an IR node of raw doubles has.
;;  * @param {list} node - The node.
;;  * @returns {integer}
;;  */
(define (parts-size node)
  (if (eq? (car node) 'call)
      (fold + 1 (map parts-size (caddr node)))
      1))

;; /**
;;  * A node rebuilt, with the source span of the one it replaces.
;;  * @param {list} old - The node replaced.
;;  * @param {list} new - Its replacement.
;;  * @returns {list} The replacement.
;;  */
(define (rebuilt old new)
  (let ((span (node-span old)))
    (if span (weak-table-set! node-spans new span))
    new))

;; /**
;;  * A part of a number, as a node of raw doubles, put where a call reading
;;  * that part was: in tail position if the call was, so that a loop that
;;  * ends with the part returns it.
;;  * @param {list} old - The call reading the part.
;;  * @param {list} part - The part's node (`complex-parts`).
;;  * @returns {list} The part's node, rebuilt.
;;  */
(define (part-in-place-of old part)
  (rebuilt old
           (if (eq? (car part) 'local)
               (list 'local (cadr part) (node-tail? old) (cadddr part))
               (cons* 'call (cadr part) (caddr part) (node-tail? old) (cddddr part)))))

;; /**
;;  * A local for a part of a number a local holds, named in the generated code
;;  * for it -- `z_re`, `z_im` -- as the expander would name it: its symbol has
;;  * a space, which no name the expander makes or the reader reads has, so it
;;  * is no other local.
;;  * @param {form} form - The emission.
;;  * @param {symbol} local - The local holding the number.
;;  * @param {string} part - "re" or "im".
;;  * @returns {symbol} The part's local.
;;  */
(define (part-local! form local part)
  (let* ((names (function-names (form-unit form) (form-ir form)))
         (symbol (string->symbol (string-append (symbol->string local) " " part))))
    (unless (weak-table-ref (local-names-by-local names) symbol)
      (let ((name (untaken-name names (string-append (local-name names local) "_" part))))
        (weak-table-set! (local-names-by-local names) symbol name)
        (weak-table-set! (local-names-taken names) (string->symbol name) #t)))
    symbol))

;; /**
;;  * A loop rewritten for its copy on raw doubles, each local in `complexes`
;;  * held as two: its parts (`part-local!`).
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} complexes - The locals held so (`complex-loop-locals`).
;;  * @param {list} body - The loop's body.
;;  * @returns {list} Four values: the loop's variables, each held so replaced
;;  *   by its parts; their first values' nodes, a part's its number's; the
;;  *   body; and each local held so with the locals of its parts -- or four
;;  *   #f where some expression's parts would pass `complex-parts-limit`.
;;  */
(define (split-complex-loop form name params entries complexes body)
  (let* ((parts (map (lambda (local) (cons local (cons (part-local! form local "re") (part-local! form local "im"))))
                     complexes))
         (too-large #f)
         ;; The parts of a number held so, checked for size.
         (split (lambda (node)
                  (let-values (((re im) (complex-parts form node parts)))
                    (if (> (+ (parts-size re) (parts-size im)) complex-parts-limit) (set! too-large #t))
                    (values re im))))
         (body
          (let walk ((node body))
            (case (car node)
              ((if) (rebuilt node (cons* 'if (walk (cadr node)) (walk (caddr node)) (walk (cadddr node))
                                         (cddddr node))))
              ((seq) (rebuilt node (cons* 'seq (map walk (cadr node)) (cddr node))))
              ((let) (rebuilt node (cons* 'let (cadr node) (walk (caddr node)) (walk (cadddr node))
                                          (cddddr node))))
              ((call)
               (let ((args (caddr node)))
                 (cond ((and (part-operator form node) (complex-node? form (car args) complexes))
                        (let-values (((re im) (split (car args))))
                          (part-in-place-of node (if (eq? (part-operator form node) 'real-part) re im))))
                       ((and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                        (rebuilt node
                                 (cons* 'call (cadr node)
                                        (append-map (lambda (param arg)
                                                      (if (memq param complexes)
                                                          (let-values (((re im) (split arg))) (list re im))
                                                          (list (walk arg))))
                                                    params args)
                                        (cdddr node))))
                       (else (rebuilt node (cons* 'call (cadr node) (map walk args) (cdddr node)))))))
              (else node)))))
    (if too-large
        (values #f #f #f #f)
        (values (append-map (lambda (param)
                              (let ((part (assq param parts)))
                                (if part (list (cadr part) (cddr part)) (list param))))
                            params)
                (append-map (lambda (param entry) (if (memq param complexes) (list entry entry) (list entry)))
                            params entries)
                body
                parts))))

;; /**
;;  * The indices of the globals a loop's body applies to read a part of a
;;  * number, which its copy with complex numbers held as their parts reads
;;  * as it does a local, and so needs intact as it does the arithmetic it does
;;  * on raw doubles (`operator-indices` in emit.scm): all but those nothing can
;;  * change (`unit-fixed`), which have no cell to test.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The indices, perhaps repeated.
;;  */
(define (part-operator-indices form node)
  (case (car node)
    ((if) (append-map (lambda (n) (part-operator-indices form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (part-operator-indices form n)) (cadr node)))
    ((let) (append (part-operator-indices form (caddr node)) (part-operator-indices form (cadddr node))))
    ((call)
     (append (append-map (lambda (n) (part-operator-indices form n)) (caddr node))
             (if (and (part-operator form node)
                      (not (memq (cadr (cadr node)) (unit-fixed (form-unit form)))))
                 (list (global-index (form-unit form) (cadr (cadr node))))
                 '())))
    (else '())))

;; /**
;;  * Emits the copy of a loop on raw doubles with its complex numbers held as
;;  * their parts (`emit-loop-copy!` in emit.scm), if it has any to hold so and
;;  * the copy's analysis holds every part raw.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @returns {boolean} Whether it emitted the copy.
;;  */
(define (emit-complex-loop-copy! form name params entries body)
  (let ((complexes (complex-loop-locals form name params entries body)))
    (and (pair? complexes)
         (let-values (((split-params split-entries split-body parts)
                       (split-complex-loop form name params entries complexes body)))
           (and split-params
                (let* ((part-locals (append-map (lambda (part) (list (cadr part) (cddr part))) parts))
                       ;; The parts of a number bound outside the loop are raw
                       ;; for as long as the copy runs, whatever the loop's
                       ;; variables need.
                       (outer (filter (lambda (local) (not (memq local split-params))) part-locals))
                       (doubles (double-fixed-point
                                 form split-params split-body
                                 (lset-union eq? (double-loop-variables form split-params split-entries split-body)
                                             outer))))
                  (and (every (lambda (local) (memq local doubles)) part-locals)
                       (let* ((smalls (small-loop-variables form split-params split-entries split-body doubles))
                              (reals (double-partners form split-params split-body doubles smalls)))
                         (emit-loop-copy! form name split-params doubles smalls reals split-body parts body '())
                         #t))))))))

;;; ==========================================================================
;;; src/compiler/writes.scm, but for its record types
;;; ==========================================================================

;;; Loops that write vectors: their copies on raw doubles, reading first.
;;;
;;; The innermost loop of `four1` in benchmarks/r7rs/src/fft.scm reads four
;;; elements of a vector of inexact reals, combines them with two reals bound
;;; outside the loop, and writes four elements back; its elements are boxes
;;; wherever they are integral, `0.0` among them, so its arithmetic went
;;; through the runtime's generic operations. The copy of a loop on raw
;;; doubles (`emit-loop-copy!` in emit.scm) can run it on doubles if it reads
;;; each element it computes with as a double -- leaving to the ordinary loop
;;; if the element is not an inexact real -- and boxes only what it writes.
;;;
;;; Leaving is sound only before the iteration has done anything that can be
;;; seen: the ordinary loop runs the iteration again from its head, with the
;;; copy's values. So this file rewrites the loop for its copy so that every
;;; such read comes before the iteration's first write:
;;;
;;; - A read of an element whose value is an operand of `+`, `-` or `*`
;;;   beside a real -- a local bound outside the loop or by a `let`, or an
;;;   inexact constant -- becomes a `let` binding a read of the element as a
;;;   raw double (`raw-read`), placed before the expression that reads it,
;;;   and before the first write where the loop writes. A local bound outside
;;;   the loop is tested inexact as the copy is entered: an exact one, an
;;;   index or a count beside elements that are exact too, would have the
;;;   copy leave at the read every time.
;;; - A read the loop makes after a write is moved above the writes only
;;;   where its index can never be the written one's: the indices are sums of
;;;   locals and constants, whose difference is a nonzero constant or a sum of
;;;   locals bound outside the loop, tested once as the copy is entered; a
;;;   read of another vector than the one written, where the two vectors are
;;;   not the same object, tested too.
;;; - A `let` bound to a sum of locals and constants is written into its uses,
;;;   so that an index computed from the loop's counter is a small integer as
;;;   the counter is (`small-depth` in emit.scm): `j` in `(let ((j (+ i mmax)))
;;;   ...)`.
;;; - A way out of the iteration through code the copy cannot run -- a call of
;;;   a procedure, a turn of a loop around this one -- becomes a leave, which
;;;   hands the iteration to the ordinary loop.
;;;
;;; The rewritten body is the copy's alone: the ordinary loop is as written.
;;; Its locals are the copy's to hold; each index read or moved, and each
;;; local of a test of indices, must be one the copy holds as a small integer,
;;; so that computing it earlier than the loop does cannot raise an error.

;; /**
;;  * A read of an element as a raw double, which the copy of a loop leaves at
;;  * unless the element is an inexact real (`with-double` in emit.scm).
;;  * @param {list} fn - The `vector-ref` call's operator node.
;;  * @param {list} vector - The vector's node, a local.
;;  * @param {list} index - The index's node.
;;  * @returns {list} A `call` IR node.
;;  */
(define (raw-read fn vector index)
  (list 'call (list 'raw-read fn) (list vector index) #f #f))

;; /**
;;  * Whether a node is a `raw-read`.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (raw-read? node)
  (and (eq? (car node) 'call) (eq? (car (cadr node)) 'raw-read)))

;; /**
;;  * Whether a body has a `raw-read`.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (raw-reads? node)
  (case (car node)
    ((if) (any raw-reads? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any raw-reads? (cadr node)))
    ((let) (or (raw-reads? (caddr node)) (raw-reads? (cadddr node))))
    ((call) (or (raw-read? node) (any raw-reads? (caddr node))))
    (else #f)))

;; /**
;;  * Whether a body has a leave, which hands an iteration to the ordinary
;;  * loop where the copy cannot run it.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (leave-in? node)
  (case (car node)
    ((leave) #t)
    ((if) (any leave-in? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any leave-in? (cadr node)))
    ((let) (or (leave-in? (caddr node)) (leave-in? (cadddr node))))
    ((call) (any leave-in? (caddr node)))
    (else #f)))

;; /**
;;  * The indices of the globals a body's `raw-read`s read vectors through,
;;  * whose bindings the copy needs intact, as it needs its operators'
;;  * (`operator-indices` in emit.scm): all but those nothing can change.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The indices, perhaps repeated.
;;  */
(define (read-operator-indices form node)
  (case (car node)
    ((if) (append-map (lambda (n) (read-operator-indices form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (read-operator-indices form n)) (cadr node)))
    ((let) (append (read-operator-indices form (caddr node)) (read-operator-indices form (cadddr node))))
    ((call)
     (append (append-map (lambda (n) (read-operator-indices form n)) (caddr node))
             (let ((fn (and (raw-read? node) (cadr (cadr node)))))
               (if (and fn (eq? (car fn) 'global) (not (memq (cadr fn) (unit-fixed (form-unit form)))))
                   (list (global-index (form-unit form) (cadr fn)))
                   '()))))
    (else '())))

;; /**
;;  * Emits a `raw-read`, the `let` binding it in the copy of a loop
;;  * (`with-double` in emit.scm): the element's double into the variable of
;;  * the copy's own that holds the local, or a break out of the copy, to the
;;  * ordinary loop, where the vector is not one, the index is not inside it,
;;  * or the element is not an inexact real. An exact element is left to the
;;  * ordinary loop rather than read as a double: arithmetic on it beside
;;  * another exact value is exact.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The `raw-read`.
;;  * @param {string} own - The variable that takes the double.
;;  * @returns {unspecified}
;;  */
(define (emit-raw-read! form node own)
  (let* ((args (caddr node))
         (vector (js (js-local form (cadr (car args)))))
         (index (cadr args))
         ;; An index of the copy's small integers is a JavaScript integer
         ;; (`small-depth` in emit.scm), so only its range is tested.
         (small (small-depth form index (form-smalls form)))
         (at (temp! form))
         (element (temp! form))
         (leave (list (list 'break (form-leave form)))))
    (emit! form (list 'assign (js at) (if small (emit-small form index) (emit-value! form index))))
    (emit! form (list 'guarded
                      (js "!(" (if small
                                   (js "Array.isArray(" vector ") && " at " >= 0 && " at " < "
                                       (property-object vector) ".length")
                                   (vector-index-test (list vector (js at))))
                          ")")
                      leave))
    (emit! form (list 'assign (js element) (js (property-object vector) "[" at "]")))
    (emit! form (list 'guarded
                      (js "typeof " element " === 'number' ? Number.isInteger(" element ") : !(" element
                          " instanceof R.Flonum)")
                      leave))
    ;; Under a unary `+`, a number to the engine, as the copy's doubles are
    ;; unboxed as it is entered (`emit-loop-copy!` in emit.scm).
    (emit! form (list 'assign (js own) (js "+(typeof " element " === 'number' ? " element " : " element ".value)")))))

;; ---------------------------------------------------------------------------
;; Sums of locals and constants
;; ---------------------------------------------------------------------------

;; /**
;;  * A sum of locals and a constant, `(constant . terms)`, each term `(local .
;;  * coefficient)` with a coefficient other than 0: an index, or the
;;  * difference of two.
;;  */

;; /**
;;  * The sum of locals and a constant a node is, where it is an exact integer
;;  * constant, a local, or `+` or `-` of two such nodes; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {pair|boolean}
;;  */
(define (linear-of form node)
  (case (car node)
    ((const) (and (exact-integer? (cadr node)) (cons (cadr node) '())))
    ((local) (cons 0 (list (cons (cadr node) 1))))
    ((call)
     (let ((op (and (not (call-loop node)) (inlined-operator form node)))
           (args (caddr node)))
       (and (memq op '(+ -))
            (= (length args) 2)
            (let ((a (linear-of form (car args)))
                  (b (linear-of form (cadr args))))
              (and a b (linear-plus a b (if (eq? op '+) 1 -1)))))))
    (else #f)))

;; /**
;;  * a + sign * b, of two sums of locals and constants.
;;  * @param {pair} a - A sum.
;;  * @param {pair} b - Another.
;;  * @param {integer} sign - 1 or -1.
;;  * @returns {pair}
;;  */
(define (linear-plus a b sign)
  (cons (+ (car a) (* sign (car b)))
        (fold (lambda (term terms)
                (let* ((old (assq (car term) terms))
                       (coefficient (+ (if old (cdr old) 0) (* sign (cdr term))))
                       (others (remove (lambda (t) (eq? (car t) (car term))) terms)))
                  (if (zero? coefficient) others (append others (list (cons (car term) coefficient))))))
              (cdr a)
              (cdr b))))

;; /**
;;  * Whether two sums are the same sum.
;;  * @param {pair} a - A sum.
;;  * @param {pair} b - Another.
;;  * @returns {boolean}
;;  */
(define (linear=? a b)
  (let ((difference (linear-plus a b -1)))
    (and (zero? (car difference)) (null? (cdr difference)))))

;; /**
;;  * The locals of a sum.
;;  * @param {pair} sum - The sum.
;;  * @returns {list}
;;  */
(define (linear-locals sum)
  (map car (cdr sum)))

;; ---------------------------------------------------------------------------
;; The rewrite
;; ---------------------------------------------------------------------------

;; /**
;;  * A local for an element the copy of a loop reads as a raw double, named
;;  * in the generated code for the vector -- `data_1` -- as the expander would
;;  * name it: its symbol has a space, which no name the expander makes or the
;;  * reader reads has, so it is no other local.
;;  * @param {form} form - The emission.
;;  * @param {symbol} vector - The vector's local.
;;  * @param {integer} n - Which of the loop's reads of the vector it is.
;;  * @returns {symbol} The read's local.
;;  */
(define (element-local! form vector n)
  (let* ((names (function-names (form-unit form) (form-ir form)))
         (suffix (number->string n))
         (symbol (string->symbol (string-append (symbol->string vector) " " suffix))))
    (unless (weak-table-ref (local-names-by-local names) symbol)
      (let ((name (untaken-name names (string-append (local-name names vector) "_" suffix))))
        (weak-table-set! (local-names-by-local names) symbol name)
        (weak-table-set! (local-names-taken names) (string->symbol name) #t)))
    symbol))

;; /**
;;  * Whether a node is a call with an effect: of a primitive the copy inlines
;;  * that does more than compute (`raw-pure-operators` in raw.scm), a
;;  * `vector-set!` among them.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (effect-call? form node)
  (and (eq? (car node) 'call)
       (not (call-loop node))
       (let ((op (inlined-operator form node)))
         (and op (not (memq op raw-pure-operators)) #t))))

;; /**
;;  * Whether a node has an effect anywhere in it (`effect-call?`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (has-effect? form node)
  (case (car node)
    ((if) (any (lambda (n) (has-effect? form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any (lambda (n) (has-effect? form n)) (cadr node)))
    ((let) (or (has-effect? form (caddr node)) (has-effect? form (cadddr node))))
    ((call) (or (effect-call? form node) (any (lambda (n) (has-effect? form n)) (caddr node))))
    (else #f)))

;; /**
;;  * A node in the place of another: in tail position if the other was, so
;;  * that a loop that ends with it still does.
;;  * @param {list} old - The node replaced.
;;  * @param {list} new - Its replacement, a local or a call.
;;  * @returns {list} The replacement.
;;  */
(define (in-place-of old new)
  (rebuilt old
           (case (car new)
             ((local) (list 'local (cadr new) (node-tail? old) (cadddr new)))
             ((call) (cons* 'call (cadr new) (caddr new) (node-tail? old) (cddddr new)))
             (else new))))

;; /**
;;  * The body of a loop with each `let` bound to a sum of locals and
;;  * constants written into its uses.
;;  * @param {form} form - The emission.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} Two values: the body, and the locals the sums written in
;;  *   read, perhaps repeated.
;;  */
(define (sums-written-in form body)
  (let ((read '()))
    (define (walk node sums)
      (case (car node)
        ((local) (let ((sum (assq (cadr node) sums)))
                   (if sum (in-place-of node (cdr sum)) node)))
        ((if) (rebuilt node (cons* 'if (walk (cadr node) sums) (walk (caddr node) sums)
                                   (walk (cadddr node) sums) (cddddr node))))
        ((seq) (rebuilt node (cons* 'seq (map (lambda (n) (walk n sums)) (cadr node)) (cddr node))))
        ((let)
         (let ((init (walk (caddr node) sums)))
           (if (and (memq (car init) '(call local))
                    (not (boxed-local? form (cadr node)))
                    (linear-of form init))
               (begin
                 (set! read (append (linear-locals (linear-of form init)) read))
                 (walk (cadddr node) (cons (cons (cadr node) init) sums)))
               (rebuilt node (cons* 'let (cadr node) init (walk (cadddr node) sums) (cddddr node))))))
        ((call) (rebuilt node (cons* 'call (cadr node) (map (lambda (n) (walk n sums)) (caddr node))
                                     (cdddr node))))
        (else node)))
    (let ((body (walk body '())))
      (values body read))))

;; /**
;;  * The body of a loop rewritten for its copy on raw doubles, reading first
;;  * (see the head of this file): for a loop that reads an element it
;;  * computes with, beside a real. Not for one that does nothing the copy
;;  * cannot whose rewriting would leave somewhere, which runs as it is better
;;  * than not at all.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} Three values: the body; the tests the copy needs on
;;  *   entry, each `(distinct vector vector)`, `(nonzero sum)` or `(inexact
;;  *   local)`; and the locals it must hold as small integers. Three #f
;;  *   where there is no such body.
;;  */
(define (reads-first-body form name params body)
  (let ((outer? (lambda (local)
                  (not (or (memq local params) (boxed-local? form local))))))
    ;; Whether a node does something an iteration cannot be run again after,
    ;; and whether the copy can run it. Named, rather than a closure at each
    ;; use: Kawa 3.1.1, compiling the compiler as the benchmark `sjscompiler`,
    ;; inlines `tail-sequence` into `tail` and emits bytecode the JVM rejects
    ;; for a closure over `form` passed to `list-index` there.
    (define (effect? node) (has-effect? form node))
    (define (copyable? node) (pure-loop-body? form node name))
    ;; Whether a node is an operand beside which an element read is worth
    ;; reading as a double: a real bound outside the loop, tested inexact on
    ;; entry, or by a `let`, or an inexact constant -- not the loop's
    ;; variables, which may be exact counters, nor another element, which
    ;; may be exact too.
    (define (real-beside? node)
      (case (car node)
        ((const) (let ((v (cadr node))) (and (real? v) (inexact? v))))
        ((local) (not (memq (cadr node) params)))
        (else #f)))
    ;; Whether a node reads an element of a vector bound outside the loop at
    ;; an index that is a sum of locals and constants.
    (define (element-read? node)
      (and (eq? (car node) 'call)
           (not (call-loop node))
           (eq? (inlined-operator form node) 'vector-ref)
           (= (length (caddr node)) 2)
           (eq? (car (car (caddr node))) 'local)
           (outer? (cadr (car (caddr node))))
           (linear-of form (cadr (caddr node)))
           #t))
    ;; Whether a body reads an element as a double anywhere.
    (define (double-reads? node)
      (case (car node)
        ((if) (any double-reads? (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (any double-reads? (cadr node)))
        ((let) (or (double-reads? (caddr node)) (double-reads? (cadddr node))))
        ((call)
         (or (pair? (read-operands node))
             (any double-reads? (caddr node))))
        (else #f)))
    ;; The operands of a call that are element reads to read as doubles.
    (define (read-operands node)
      (let ((args (caddr node))
            (op (and (not (call-loop node)) (inlined-operator form node))))
        (if (and op (double-arithmetic? op) (= (length args) 2))
            (filter (lambda (arg) arg)
                    (list (and (element-read? (car args)) (real-beside? (cadr args)) (car args))
                          (and (element-read? (cadr args)) (real-beside? (car args)) (cadr args))))
            '())))
    ;; The reads a node makes as doubles, as `replace-reads` finds them.
    (define (double-reads-in node)
      (case (car node)
        ((call)
         (let ((reading (read-operands node)))
           (append reading
                   (append-map double-reads-in
                               (filter (lambda (arg) (not (memq arg reading))) (caddr node))))))
        ((if) (append-map double-reads-in (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map double-reads-in (cadr node)))
        (else '())))
    (define pure (copyable? body))
    ;; The locals the body binds.
    (define bound
      (let walk ((node body))
        (case (car node)
          ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
          ((seq) (append-map walk (cadr node)))
          ((let) (cons (cadr node) (append (walk (caddr node)) (walk (cadddr node)))))
          ((call) (append-map walk (caddr node)))
          (else '()))))
    (cond
      ((not (double-reads? body))
       (values #f #f #f))
      (else
       (let*-values (((body summed) (sums-written-in form body)))
         (let ((tests '())
               (moved '())
               (count 0))
           ;; Notes a test the copy needs on entry.
           (define (test! test)
             (unless (member test tests) (set! tests (cons test tests))))
           ;; A read's local, new, and its binding.
           (define (new-read node)
             (set! count (+ count 1))
             (let* ((vector (car (caddr node)))
                    (local (element-local! form (cadr vector) count)))
               (cons local (raw-read (cadr node) vector (cadr (caddr node))))))
           ;; Reads in a node that has no effect, as the iteration does before
           ;; its first write, replaced by locals: `known` the reads bound
           ;; already on the way here, `(vector sum local)`. Answers the node,
           ;; the new bindings in order, and the reads now known.
           (define (replace-reads node known)
             (case (car node)
               ((call)
                (let ((reading (read-operands node)))
                  ;; The local bound outside the loop beside a read, tested.
                  (for-each (lambda (other)
                              (if (and (eq? (car other) 'local) (not (memq (cadr other) bound)))
                                  (test! (list 'inexact (cadr other)))))
                            (let ((args (caddr node)))
                              (if (null? reading)
                                  '()
                                  (append (if (memq (car args) reading) (list (cadr args)) '())
                                          (if (memq (cadr args) reading) (list (car args)) '())))))
                  (let loop ((args (caddr node)) (done '()) (bindings '()) (known known))
                    (if (null? args)
                        (values (rebuilt node (cons* 'call (cadr node) (reverse done) (cdddr node)))
                                bindings known)
                        (let ((arg (car args)))
                          (if (memq arg reading)
                              (let* ((vector (cadr (car (caddr arg))))
                                     (sum (linear-of form (cadr (caddr arg))))
                                     (hit (find (lambda (k) (and (eq? (car k) vector) (linear=? (cadr k) sum)))
                                                known)))
                                (set! moved (append (linear-locals sum) moved))
                                (if hit
                                    (loop (cdr args) (cons (list 'local (caddr hit) #f #f) done) bindings known)
                                    (let ((binding (new-read arg)))
                                      (loop (cdr args)
                                            (cons (list 'local (car binding) #f #f) done)
                                            (append bindings (list binding))
                                            (cons (list vector sum (car binding)) known)))))
                              (let*-values (((arg more known) (replace-reads arg known)))
                                (loop (cdr args) (cons arg done) (append bindings more) known))))))))
               ((if)
                (let*-values (((test b1 known) (replace-reads (cadr node) known))
                              ((then b2 known) (replace-reads (caddr node) known))
                              ((other b3 known) (replace-reads (cadddr node) known)))
                  (values (rebuilt node (cons* 'if test then other (cddddr node))) (append b1 b2 b3) known)))
               ((seq)
                (let loop ((exprs (cadr node)) (done '()) (bindings '()) (known known))
                  (if (null? exprs)
                      (values (rebuilt node (cons* 'seq (reverse done) (cddr node))) bindings known)
                      (let*-values (((expr more known) (replace-reads (car exprs) known)))
                        (loop (cdr exprs) (cons expr done) (append bindings more) known)))))
               ;; A read inside a `let` might use what it binds; it stays.
               (else (values node '() known))))
           ;; A node wrapped in `let`s binding reads, in tail position as it is.
           (define (with-reads bindings node)
             (fold-right (lambda (binding inner)
                           (list 'let (car binding) (cdr binding) inner (node-tail? node)
                                 (if (ir-callable? inner) #t #f)))
                         node
                         bindings))
           ;; Each statement of a sequence with its reads replaced, the reads
           ;; known, and the bindings made.
           (define (replace-all nodes known)
             (let loop ((nodes nodes) (done '()) (bindings '()) (known known))
               (if (null? nodes)
                   (values (reverse done) bindings known)
                   (let*-values (((node more known) (replace-reads (car nodes) known)))
                     (loop (cdr nodes) (cons node done) (append bindings more) known)))))
           ;; A node in tail position the iteration reaches before its first
           ;; write, rewritten; a leave where the copy cannot run it.
           (define (tail node known)
             (or (case (car node)
                   ((if)
                    (and (not (effect? (cadr node)))
                         (copyable? (cadr node))
                         (let*-values (((test bindings known) (replace-reads (cadr node) known)))
                           ;; In order: each branch numbers the reads it makes.
                           (let* ((then (tail (caddr node) known))
                                  (other (tail (cadddr node) known)))
                             (with-reads bindings (rebuilt node (cons* 'if test then other (cddddr node))))))))
                   ((let)
                    (and (not (effect? (caddr node)))
                         (copyable? (caddr node))
                         (let*-values (((init bindings known) (replace-reads (caddr node) known)))
                           (with-reads bindings
                                       (rebuilt node (cons* 'let (cadr node) init (tail (cadddr node) known)
                                                            (cddddr node)))))))
                   ((seq) (tail-sequence node known))
                   (else
                    (and (copyable? node)
                         (not (effect? node))
                         (let*-values (((node bindings known) (replace-reads node known)))
                           (with-reads bindings node)))))
                 (list 'leave)))
           ;; A sequence in tail position, before the iteration's first write.
           (define (tail-sequence node known)
             (let* ((exprs (cadr node))
                    (first-write (list-index effect? exprs)))
               (cond
                 ((null? exprs) node)
                 ((not first-write)
                  (and (every copyable? (drop-right exprs 1))
                       (let*-values (((before bindings known) (replace-all (drop-right exprs 1) known)))
                         (with-reads bindings
                                     (rebuilt node (cons* 'seq (append before (list (tail (last exprs) known)))
                                                          (cddr node)))))))
                 (else
                  (and (every copyable? exprs)
                       (let*-values (((before bindings known) (replace-all (take exprs first-write) known))
                                     ((after more) (writes-and-after (drop exprs first-write) known)))
                         (and after
                              (with-reads (append bindings more)
                                          (rebuilt node (cons* 'seq (append before after) (cddr node)))))))))))
           ;; The statements of a sequence from its first write, with the
           ;; reads they make bound before it: each a `vector-set!` of a
           ;; vector bound outside the loop or a statement with no effect, the
           ;; last, in tail position, with none. Each read must not meet a
           ;; write made before it (`test!`). Answers the statements and the
           ;; bindings, or #f and '().
           (define (writes-and-after exprs known)
             (let loop ((exprs exprs) (done '()) (bindings '()) (known known) (writes '()))
               (if (null? exprs)
                   (values (reverse done) bindings)
                   (let* ((expr (car exprs))
                          (write (and (effect-call? form expr) (write-of expr))))
                     (if (or (and (effect? expr)
                                  (not (and write
                                            (not (any effect? (caddr expr)))
                                            (pair? (cdr exprs)))))
                             ;; Each read, made now before every write, a
                             ;; read of an element read before too among
                             ;; them, must not meet the writes before it.
                             (not (every (lambda (read) (unmet? read writes)) (double-reads-in expr))))
                         (values #f '())
                         (let*-values (((expr more known) (replace-reads expr known)))
                           (loop (cdr exprs) (cons expr done) (append bindings more) known
                                 (if write (cons write writes) writes))))))))
           ;; A write's vector and index, `(vector . sum)`, for a `vector-set!`
           ;; of a vector bound outside the loop at a sum of locals; else #f.
           (define (write-of expr)
             (let ((args (caddr expr)))
               (and (eq? (inlined-operator form expr) 'vector-set!)
                    (= (length args) 3)
                    (eq? (car (car args)) 'local)
                    (outer? (cadr (car args)))
                    (let ((sum (linear-of form (cadr args))))
                      (and sum (cons (cadr (car args)) sum))))))
           ;; Whether a read can be moved above each of the writes, noting the
           ;; tests on entry that make it so.
           (define (unmet? read writes)
             (let ((vector (cadr (car (caddr read))))
                   (sum (linear-of form (cadr (caddr read)))))
               (every (lambda (write)
                        (if (eq? (car write) vector)
                            (let ((difference (linear-plus sum (cdr write) -1)))
                              (cond ((null? (cdr difference)) (not (zero? (car difference))))
                                    ((any (lambda (local) (not (outer? local))) (linear-locals difference)) #f)
                                    (else (set! moved (append (linear-locals difference) moved))
                                          (test! (list 'nonzero difference))
                                          #t)))
                            (begin (test! (list 'distinct vector (car write))) #t)))
                      writes)))
           (let ((rewritten (tail body '())))
             (if (and (looping-call-in? rewritten name) (not (and pure (leave-in? rewritten))))
                 (values rewritten (reverse tests) (append summed moved))
                 (values #f #f #f)))))))))

;; /**
;;  * Whether a body has a looping call of a loop, its own iteration.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} name - The loop's name.
;;  * @returns {boolean}
;;  */
(define (looping-call-in? node name)
  (case (car node)
    ((if) (any (lambda (n) (looping-call-in? n name)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any (lambda (n) (looping-call-in? n name)) (cadr node)))
    ((let) (or (looping-call-in? (caddr node) name) (looping-call-in? (cadddr node) name)))
    ((call) (or (and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                (any (lambda (n) (looping-call-in? n name)) (caddr node))))
    (else #f)))

;; /**
;;  * The JavaScript of a test the copy of a loop needs on entry
;;  * (`reads-first-body`).
;;  * @param {form} form - The emission.
;;  * @param {list} test - `(distinct vector vector)`, `(nonzero sum)` or
;;  *   `(inexact local)`.
;;  * @returns {list} The test.
;;  */
(define (entry-test-js form test)
  (case (car test)
    ((distinct) (js "(" (js-local form (cadr test)) " !== " (js-local form (caddr test)) ")"))
    ((inexact)
     (let ((v (js-local form (cadr test))))
       (js "((typeof " v " === 'number' && !Number.isInteger(" v ")) || " v " instanceof R.Flonum)")))
    (else
     ;; The sum with its first coefficient positive: `mmax !== 1` rather
     ;; than `-mmax !== -1`.
     (let* ((sum (cadr test))
            (sum (if (negative? (cdr (car (cdr sum)))) (linear-plus (cons 0 '()) sum -1) sum))
            (term (lambda (t)
                    (case (cdr t)
                      ((1) (js-local form (car t)))
                      ((-1) (js "-" (js-local form (car t))))
                      (else (js "(" (number->string (cdr t)) " * " (js-local form (car t)) ")"))))))
       (js "(" (fold (lambda (t text) (js text " + " (term t))) (term (car (cdr sum))) (cdr (cdr sum)))
           " !== " (number->string (- (car sum))) ")")))))

;;; ==========================================================================
;;; src/compiler/raw.scm, but for its record types
;;; ==========================================================================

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

;;; ==========================================================================
;;; From the rest of the compiler: src/compiler/driver.scm and sourcemap.scm
;;; ==========================================================================

;; /**
;;  * The forms directly inside a form: its subexpressions, never a quoted
;;  * literal's contents.
;;  * @param {list} form - An analyzed form.
;;  * @returns {list}
;;  */
(define (subforms form)
  (case (ast-tag form)
    ((if) (list (ast-1 form) (ast-2 form) (ast-3 form)))
    ((seq) (ast-1 form))
    ((lambda) (list (ast-4 form)))
    ((let) (list (ast-2 form) (ast-3 form)))
    ((letrec) (cons (ast-3 form) (ast-2 form)))
    ((set define) (list (ast-2 form)))
    ((app) (cons (ast-1 form) (ast-2 form)))
    (else '())))

;; /**
;;  * The file a span is from, or #f: the reader records `<unknown>` for
;;  * source it was given no file for.
;;  * @param {object} span - A source span.
;;  * @returns {string|boolean}
;;  */
(define (span-file span)
  (let ((file (js-ref span "filename")))
    (and (string? file) (not (string=? file "<unknown>")) file)))

;; /**
;;  * The `call/cc` applications the procedure being lowered compiles as
;;  * regions (`lower-call-cc` in ir.scm): a table keyed by their core forms,
;;  * or #f. Made for each attempt at lowering a procedure (`lower-and-emit` in
;;  * driver.scm) rather than kept for good: a procedure lowered again as the
;;  * program wrote it, its rewritten form declined, shares forms with that
;;  * form, and a region found in one may rely on a global the other does not
;;  * take.
;;  * @type {parameter}
;;  */
(define escape-regions (make-parameter #f))

;; /**
;;  * Whether a `call/cc` application is to be compiled as a region. Written
;;  * with R7RS-small alone, as the lowering it is called from is, since that
;;  * runs in every Scheme the benchmark suite compares
;;  * (`benchmarks/r7rs/sjscompiler/make.scm`).
;;  * @param {list} form - Its core form.
;;  * @returns {boolean}
;;  */
(define (escape-region? form)
  (let ((regions (escape-regions)))
    (and regions (weak-table-ref regions form))))

;; /**
;;  * Notes a core form the lowering rebuilt from another (`rename-locals` in
;;  * ir.scm) as a region if that one was.
;;  * @param {list} old - The form.
;;  * @param {list} new - Its rebuilt copy.
;;  * @returns {list} The copy.
;;  */
(define (rebuilt-region old new)
  (if (escape-region? old) (weak-table-set! (escape-regions) new #t))
  new)
;;; ==========================================================================
;;; The benchmark (benchmarks/r7rs/sjscompiler/driver.scm)
;;; ==========================================================================

;; /**
;;  * Starts afresh the tables the compiler keeps for the whole run, which in
;;  * Scheme-JS lose a lambda's entries once it is compiled (host.scm).
;;  */
(define (start-tables!)
  (set! node-spans (make-weak-table))
  (set! lambda-cores (make-weak-table))
  (set! constant-origins (make-weak-table))
  (set! rewritten-lambdas (make-weak-table))
  (set! arranged-forms (make-weak-table))
  (set! statement-spans (make-weak-table))
  (set! statement-scopes (make-weak-table))
  (set! temporaries-taken (make-weak-table))
  (set! site-counts (make-weak-table))
  (set! site-frames (make-weak-table))
  (set! lifted-lambdas (make-weak-table))
  (set! lifted-suspends (make-weak-table))
  (set! raw-entries (make-weak-table)))

;; The globals with an inline expansion (inline.scm), as the compiler's driver
;; finds them once (`expandable-globals` in src/compiler/driver.scm).
(define expandable (inline-expansion-names))

;; /**
;;  * The JavaScript the compiler generates for one lambda of the corpus, as its
;;  * driver generates a top-level procedure's (`emit-lowered` in
;;  * src/compiler/driver.scm): lowered, then generated with every global that
;;  * has an inline expansion taken to be bound to its primitive, as in a
;;  * program that redefines none.
;;  * @param {list} entry - (name lambda): the procedure's name, and its lambda
;;  *   as the expander's core form.
;;  * @returns {string} The JavaScript, or why the lowering refused the lambda.
;;  */
(define (compile-entry entry)
  (start-tables!)
  (let ((lowered (lower-lambda (cadr entry))))
    (if (lowering-failure? lowered)
        (lowering-failure-reason lowered)
        (let ((globals (lowered-globals lowered)))
          (car (generate-unit (lowered-ir lowered) globals (lowered-library-globals lowered) (car entry)
                              (filter (lambda (g) (memq g expandable)) globals)))))))

;; /**
;;  * The JavaScript for every lambda of the corpus, in its order.
;;  * @param {list} corpus - Its entries, as `compile-entry` takes them.
;;  * @returns {list} Strings.
;;  */
(define (compile-corpus corpus)
  (let loop ((corpus corpus) (out '()))
    (if (null? corpus)
        (reverse out)
        (loop (cdr corpus) (cons (compile-entry (car corpus)) out)))))

;; /**
;;  * What the compiler generated, in three numbers: how many lambdas, how many
;;  * characters of JavaScript, and a hash of them. Both read the characters as
;;  * R7RS leaves them alike in every Scheme: in lower case, without digits, and
;;  * in any order.
;;  *
;;  * - R7RS leaves the order in which a call's arguments are evaluated to the
;;  *   implementation, and the compiler numbers its temporaries and constants
;;  *   as it makes them, some inside arguments. A Scheme that evaluates right
;;  *   to left -- Chibi does -- generates the same code with them numbered
;;  *   otherwise, and its declarations, which list them by number, in another
;;  *   order. So the digits are left out, and the hash adds a value for each
;;  *   character, whatever its place.
;;  * - R7RS leaves the case of the digits `number->string` writes in base 16 to
;;  *   the implementation, and the compiler writes some in the names it makes
;;  *   of identifiers JavaScript does not allow.
;;  *
;;  * Any other difference -- a character more or less, or another in its place
;;  * -- changes the count or the hash.
;;  * @param {list} sources - The JavaScript, a string for each lambda.
;;  * @returns {list} (lambdas characters hash)
;;  */
(define (digest sources)
  (let loop ((sources sources) (lambdas 0) (characters 0) (hash 0))
    (if (null? sources)
        (list lambdas characters hash)
        (let ((s (car sources)))
          (let scan ((i 0) (characters characters) (hash hash))
            (cond ((= i (string-length s))
                   (loop (cdr sources) (+ lambdas 1) characters hash))
                  ((char-numeric? (string-ref s i))
                   (scan (+ i 1) characters hash))
                  (else
                   (let ((code (char->integer (char-downcase (string-ref s i)))))
                     (scan (+ i 1) (+ characters 1) (modulo (+ hash (* code code code)) 1000003))))))))))

;; /**
;;  * Reads the count, the file of the corpus and its digest, reads the corpus,
;;  * and compiles it count times, timed as the suite times every program.
;;  * Reading the corpus is not timed: the work is the compiler's.
;;  */
(define (run-benchmark)
  (let* ((count (read))
         (input (read))
         (output (read))
         (s2 (number->string count))
         (name "sjscompiler")
         (corpus (call-with-input-file input read)))
    (run-r7rs-benchmark
     (string-append name ":" s2)
     count
     (lambda () (compile-corpus (hide count corpus)))
     (lambda (result) (equal? (digest result) output)))))
