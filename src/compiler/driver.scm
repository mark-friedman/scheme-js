;; The compiler's driver: which procedures are compiled, and each reason one
;; is not.
;;
;; The passes before this file turn a lambda into JavaScript source; this one
;; decides what to hand them and what to do with what comes back. A procedure
;; is compiled when the compiler can express every form in it, and left to the
;; interpreter otherwise, with a reason -- so the tier can grow a form at a
;; time without any point at which the system is half correct, and the
;; interpreter stays the reference semantics and the execution mode where
;; generating code is not allowed.
;;
;; What it works on comes from the interpreter, which is JavaScript: analyzed
;; forms, closures, environments. It reads and changes them only through
;; `(scheme-js compiler host)` (src/compiler/host.js), and reads a form's
;; contents as the tagged lists `ir.scm` lowers. JavaScript reaches the entry
;; points -- `compile-definition`, `compile-expression`, `compile-closure`,
;; `generate-environment`, `compile-environment`, `compile-program` -- through
;; src/compiler/index.js, and reads the records they return as objects, one
;; property per field.

;; ---------------------------------------------------------------------------
;; What compiling one procedure comes to
;; ---------------------------------------------------------------------------

;; /**
;;  * A procedure's JavaScript, generated and not yet made a procedure: what the
;;  * build writes into the bundle, and what `instantiate-generated` turns into
;;  * a procedure where generating code is allowed.
;;  * @property {string} name - The name it was compiled under.
;;  * @property {procedure|boolean} closure - The closure it was compiled from, or
;;  *   #f.
;;  * @property {object} env - The environment its globals resolve in.
;;  * @property {object|boolean} span - Its source span, for the debugger, or #f.
;;  * @property {string} source - The body of a function of the runtime `R`, the
;;  *   environment `E` and the constant pool `K`.
;;  * @property {list} constants - The constant pool.
;;  * @property {list} globals - The globals it references, as symbols.
;;  * @property {list} spans - The span of each of the source's lines, or #f,
;;  *   which its source map is written from (`sourcemap.scm`).
;;  * @property {list} library-globals - Those of its globals that are a
;;  *   library's own bindings, as (key name . env) (`library-global-key` in
;;  *   `ir.scm`): what a build that follows the code's references reads them
;;  *   by.
;;  * @property {unit-scopes|boolean} scopes - The scopes its source map gives,
;;  *   or #f (`scopes.scm`).
;;  */
(define-record-type generated
  (make-generated name closure env span source constants globals spans library-globals scopes)
  generated?
  (name generated-name)
  (closure generated-closure)
  (env generated-env)
  (span generated-span)
  (source generated-source)
  (constants generated-constants)
  (globals generated-globals)
  (spans generated-spans)
  (library-globals generated-library-globals)
  (scopes generated-scopes))

;; /**
;;  * A procedure compiled.
;;  * @property {string} name - The name it was compiled under.
;;  * @property {procedure} procedure - The compiled procedure.
;;  * @property {string} source - Its generated source, for inspection.
;;  */
(define-record-type compiled
  (make-compiled name procedure source)
  compiled?
  (name compiled-name)
  (procedure compiled-procedure)
  (source compiled-source))

;; /**
;;  * A procedure the compiler declined, and why.
;;  * @property {string|boolean} name - Its name, or #f for an expression.
;;  * @property {string} reason - Why.
;;  * @property {string|boolean} source - Its source, when it was generated and
;;  *   JavaScript would not take it; #f otherwise.
;;  */
(define-record-type declined
  (make-declined name reason source)
  declined?
  (name declined-name)
  (reason declined-reason)
  (source declined-source))

;; ---------------------------------------------------------------------------
;; What the lowering reports
;; ---------------------------------------------------------------------------
;;
;; `lower-lambda` answers a `lowering-failure`, or a `lowered-lambda` (both in
;; `ir.scm`).

;; /**
;;  * The first control-transferring global among some globals, or #f: the
;;  * forms there is no IR for, as `control-globals` in `ir.scm` names them.
;;  * A library's binding is that by the name the code writes.
;;  * @param {list} globals - Global names, as symbols.
;;  * @param {list} [library-globals] - (key name . env) for each that is a
;;  *   library's binding (`library-global-key` in ir.scm).
;;  * @returns {symbol|boolean}
;;  */
(define (control-global-in globals . library-globals)
  (control-global-among control-globals globals
                        (if (pair? library-globals) (car library-globals) '())))

;; /**
;;  * The first of some globals, by the name the code writes, that is among
;;  * some control globals, or #f.
;;  * @param {list} controls - The control globals, as symbols.
;;  * @param {list} globals - Global names, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @returns {symbol|boolean}
;;  */
(define (control-global-among controls globals library-globals)
  (find (lambda (name) (memq name controls))
        (map (lambda (global) (global-written-name library-globals global)) globals)))

;; /**
;;  * Why a lowered procedure is not to be compiled, or #f if it is.
;;  *
;;  * A procedure that names `dynamic-wind`, `guard` or the like is declined
;;  * because there is no IR for those forms, not because compiling it would be
;;  * wrong. One that captures a continuation is compiled unless captures are
;;  * declined: nearly every capture is an escape, which compiled code pays for
;;  * easily, and one whose continuations are re-entered over and over is
;;  * switched back to its closure as the program runs (`note-resume` in
;;  * `tier.scm`).
;;  *
;;  * A control global where the code runs may be an ordinary procedure: a
;;  * program built ahead of time has `dynamic-wind` as a procedure of
;;  * (scheme-js winds), which keeps the winds itself, in the primitive's place
;;  * (`library-primitives` in scripts/lib/ahead.scm).
;;  *
;;  * @param {lowered-lambda|lowering-failure} lowered - What `lower-lambda`
;;  *   answered.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @param {list} [ordinary] - The control globals that are ordinary
;;  *   procedures where the code runs.
;;  * @returns {string|boolean} The reason, or #f.
;;  */
(define (lowering-decline lowered decline-captures? . ordinary)
  (cond
    ((lowering-failure? lowered) (lowering-failure-reason lowered))
    ((control-global-among (if (pair? ordinary)
                               (lset-difference eq? control-globals (car ordinary))
                               control-globals)
                           (lowered-globals lowered) (lowered-library-globals lowered))
     => (lambda (g) (string-append "references control global '" (symbol->string g) "'")))
    ((and decline-captures? (lowered-captures? lowered))
     "captures a continuation, and captures are declined")
    (else #f)))

;; ---------------------------------------------------------------------------
;; What a form contains
;; ---------------------------------------------------------------------------
;;
;; Read from the core forms `ir.scm` lowers. A form `ir.scm` does not lower --
;; a reference to a library's own binding, `(other description)` -- is not
;; looked into; the lowering declines such a form anyway, so what it contains
;; cannot change whether it is compiled.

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
;;  * Whether a form, or any form inside it, is one of some kinds.
;;  * @param {list} tags - The kinds, as `ir.scm`'s tags.
;;  * @param {list} form - An analyzed form.
;;  * @returns {boolean}
;;  */
(define (contains-kind? tags form)
  (let search ((form form))
    (or (and (memq (ast-tag form) tags) #t)
        (any search (subforms form)))))

;; /**
;;  * Whether a form makes a procedure or loops -- a named `let`, a `do` and a
;;  * group of local procedures are all a `letrec` by now -- which is what makes
;;  * compiling it worth what compiling costs.
;;  * @param {list} form - An analyzed form.
;;  * @returns {boolean}
;;  */
(define (makes-procedures-or-loops? form) (contains-kind? '(lambda letrec) form))

;; /**
;;  * Whether a form loops, here or in a procedure it makes.
;;  * @param {list} form - An analyzed form.
;;  * @returns {boolean}
;;  */
(define (contains-loop? form) (contains-kind? '(letrec) form))

;; /**
;;  * Whether a form defines at top level: a definition, or a `begin` whose
;;  * definitions splice into the environment it runs in.
;;  * @param {list} form - An analyzed form.
;;  * @returns {boolean}
;;  */
(define (defines-at-top-level? form)
  (case (ast-tag form)
    ((define) #t)
    ((seq) (any defines-at-top-level? (ast-1 form)))
    (else #f)))

;; /**
;;  * Whether a form defines a procedure.
;;  * @param {list} form - An analyzed form.
;;  * @returns {boolean}
;;  */
(define (procedure-definition? form)
  (and (eq? (ast-tag form) 'define) (eq? (ast-tag (ast-2 form)) 'lambda)))

;; ---------------------------------------------------------------------------
;; Generating a procedure
;; ---------------------------------------------------------------------------

;; /**
;;  * The largest generated source, in characters, a procedure may produce.
;;  *
;;  * A procedure is emitted twice, and so is every procedure nested inside it,
;;  * once within each form of its parent, so a nested closure costs a multiple
;;  * per level of nesting, measured at about 4.2x. Deep enough, that exceeds
;;  * JavaScript's own maximum string length. A `let` used to be the worst case,
;;  * since it reaches the compiler as an immediately applied lambda; lowering
;;  * now turns those into bindings that nest nothing, which took the deepest
;;  * procedure in the benchmark corpus from twenty-nine levels to seven. The
;;  * bound stays for closures that really are nested, and costs nothing real:
;;  * a procedure whose body is megabytes of JavaScript would not have been fast.
;;  * @type {integer}
;;  */
(define max-source (* 4 1024 1024))

;; /**
;;  * Why a generated source is too large to keep, or #f if it is not.
;;  * @param {string} source - The source.
;;  * @returns {string|boolean}
;;  */
(define (source-too-large source)
  (let ((size (string-length source)))
    (and (> size max-source)
         (string-append "generated source is " (number->string size) " characters, over the "
                        (number->string max-source)
                        " limit; the procedure nests too deeply to emit twice"))))

;; /**
;;  * The globals with an inline expansion.
;;  * @type {list}
;;  */
(define expandable-globals (inline-expansion-names))

;; /**
;;  * The globals among a procedure's that may be expanded inline where it will
;;  * run: those with an expansion that the environment still binds to the
;;  * primitive the expansion reproduces -- for a library's binding, the
;;  * library's environment. A program that has already redefined `car` must
;;  * not have its `car` compiled as the primitive's.
;;  * @param {list} globals - The procedure's globals, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @param {object} env - The environment it will run in.
;;  * @returns {list} The globals to expand.
;;  */
(define (guarded-globals globals library-globals env)
  (filter (lambda (g)
            (let* ((library (assq g library-globals))
                   (holder (if library (cddr library) env))
                   (name (if library (cadr library) g)))
              (and holder
                   (memq name expandable-globals)
                   (bound-to-primitive? holder (symbol->string name)))))
          globals))

;; /**
;;  * The library procedures with an expansion, each with the procedure it
;;  * reproduces: `equal?`, `memv`, `memq` and `member` of a literal
;;  * (`literal-comparison-expansions` in inline.scm). Each is `(scheme
;;  * base)`'s, which the compiler imports as every library and program does,
;;  * so the compiler's own binding is the procedure itself.
;;  * @type {list} Known procedures (cp0.scm).
;;  */
(define expandable-library-procedures
  (map (lambda (entry) (make-known-procedure (car entry) "scheme.core" (cdr entry)))
       (list (cons 'equal? equal?) (cons 'memv memv) (cons 'memq memq) (cons 'member member))))

;; /**
;;  * Whether a value is a known library procedure: the compiler's own import
;;  * of it, which code the tier compiles holds too; or, where the libraries
;;  * are interpreted -- a build generating the libraries' tables, or building
;;  * a program ahead of time -- the closure its library defines by that name,
;;  * which is another instance of the same procedure.
;;  * @param {*} value - What the global holds.
;;  * @param {known-procedure} known - The procedure (cp0.scm).
;;  * @returns {boolean}
;;  */
(define (library-procedure? value known)
  (or (eq? value (known-procedure-procedure known))
      (and (interpreted-closure? value)
           (let ((env (closure-environment value)))
             (and (string=? (library-key-of env) (known-procedure-key known))
                  (eq? (environment-value env (known-procedure-name known)) value))))))

;; /**
;;  * The globals among a procedure's that hold, where it will run, the library
;;  * procedure an expansion reproduces (`expandable-library-procedures`). No
;;  * test as the code runs can tell that a name still holds a procedure
;;  * written in Scheme, as a primitive's cell tells of a primitive, so these
;;  * are expanded only where they are also taken for good (`fixed-primitives`,
;;  * `emit-lowered`).
;;  * @param {list} globals - The procedure's globals, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @param {object} env - The environment it will run in.
;;  * @returns {list} The globals.
;;  */
(define (library-procedure-globals globals library-globals env)
  (filter (lambda (g)
            (let* ((library (assq g library-globals))
                   (name (if library (cadr library) g))
                   (known (find (lambda (known) (eq? (known-procedure-name known) name))
                                expandable-library-procedures)))
              (and known (library-procedure? (global-value g library-globals env) known))))
          globals))

;; /**
;;  * Whether the code being generated is for a library's prebuilt table or a
;;  * program built ahead of time: run by no REPL, paused in by no debugger,
;;  * and generated once its unit has loaded whole. There, what a closed unit
;;  * imports and does not define itself is assigned by nothing -- R7RS calls
;;  * assigning it an error, which the expander refuses (`expand-set`), and
;;  * only the REPL's debugger may -- so a primitive it imports is the
;;  * primitive for good. The build scripts set it.
;;  * @type {parameter}
;;  */
(define generating-ahead? (make-parameter #f))

;; /**
;;  * The guarded globals among a procedure's that its code takes for their
;;  * primitives, or for the library procedures their expansions reproduce
;;  * (`library-procedure-globals`), with no test that they still are: those
;;  * its environment -- a library's, for a library's binding -- is closed and
;;  * imports, which R7RS calls assigning an error, so that only the REPL's
;;  * debugger may, or the unit define the name itself after the code was
;;  * compiled. Dropping the test was worth 1.16x over fifteen canonical
;;  * programs built ahead of time, 1.78x on `array1`
;;  * (`benchmarks/results/ceiling-2026-10-15/`).
;;  *
;;  * Generating ahead, neither can happen. In the tier either may, so code
;;  * compiled so has every procedure ask, on entry, whether it is to run as an
;;  * interpreted closure (`way-back` in emit.scm), which it is once an import
;;  * it took so has changed (`%environment-forget-import!` and
;;  * `%environment-import-assigned!`); then no more is compiled so. Not while
;;  * the tier compiles for DevTools, whose ways back are the debugger's.
;;  * @param {list} guarded - The globals to expand (`guarded-globals`).
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @param {object} env - The environment it will run in.
;;  * @param {boolean|symbol} for-devtools? - As for `emit-lowered`.
;;  * @returns {list} The globals.
;;  */
(define (fixed-primitives guarded library-globals env for-devtools?)
  (if (or (generating-ahead?) (not for-devtools?))
      (filter (lambda (g)
                (let* ((library (assq g library-globals))
                       (holder (if library (cddr library) env))
                       (name (if library (cadr library) g)))
                  (and holder
                       (%environment-strict? holder)
                       (%environment-imported? holder name)
                       (or (generating-ahead?) (not (%fallen-back? holder))))))
              guarded)
      '()))

;; /**
;;  * Notes the imports a procedure's code was compiled taking for their
;;  * primitives, so that should one change, the code falls back.
;;  * @param {list} fixed - The globals (`fixed-primitives`).
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @param {object} env - The environment it will run in.
;;  */
(define (assume-fixed! fixed library-globals env)
  (for-each (lambda (g)
              (let ((library (assq g library-globals)))
                (%environment-assume-fixed! (if library (cddr library) env)
                                            (list (if library (cadr library) g)))))
            fixed))

;; /**
;;  * Where a reference to a global is held, and by what name: a `var` in the
;;  * environment the procedure runs in, a `library-var` in its library's.
;;  * @param {list} ref - A `var` or `library-var` core form.
;;  * @param {object} env - The environment the procedure runs in.
;;  * @returns {pair} (environment . name).
;;  */
(define (reference-binding ref env)
  (cons (if (eq? (ast-tag ref) 'library-var) (ast-2 ref) env) (ast-1 ref)))

;; /**
;;  * Whether a global a rewrite of cp0.scm names holds, for good, what the
;;  * rewrite takes it for: held where `fixed-primitives` takes an import for
;;  * good -- a closed environment that imports it, whose code has not fallen
;;  * back -- and holding the primitive of its name, or the known library
;;  * procedure (`library-procedure?`).
;;  * @param {list} ref - A `var` or `library-var` core form.
;;  * @param {known-procedure|symbol} kind - The procedure, or `primitive`.
;;  * @param {object} env - The environment the procedure runs in.
;;  * @returns {boolean}
;;  */
(define (usable-reference? ref kind env)
  (let* ((binding (reference-binding ref env))
         (holder (car binding))
         (name (cdr binding)))
    (and holder
         (%environment-strict? holder)
         (%environment-imported? holder name)
         (or (generating-ahead?) (not (%fallen-back? holder)))
         (if (eq? kind 'primitive)
             (bound-to-primitive? holder (symbol->string name))
             (library-procedure? (environment-value holder (symbol->string name)) kind)))))

;; /**
;;  * The procedures that the program being built ahead of time defines for
;;  * good, as `(environment . definitions)`, each definition `(name .
;;  * lambda)` (`unit-procedures`), or #f: what a call of one of them is
;;  * written as, where generating ahead (`inlinable-callee`). The build sets
;;  * it for a program only. A library's own variable may be assigned too by
;;  * the expansion of a macro it exports, in a unit built after it, which its
;;  * own forms do not show.
;;  * @type {parameter}
;;  */
(define ahead-procedures (make-parameter #f))

;; /**
;;  * The names some core forms assign: each a `set` or `library-set` form
;;  * names, wherever it is in them. Every list in the forms is searched but a
;;  * constant's, whatever its shape: a list that only looks like an
;;  * assignment -- a lambda's parameters as written, `(set x)` -- adds a
;;  * name that is not assigned, which can only keep a procedure from being
;;  * copied, while a search by the forms' shapes could miss an assignment in
;;  * a form it does not know.
;;  * @param {list} forms - Core forms.
;;  * @returns {list} Symbols, perhaps more than once.
;;  */
(define (assigned-anywhere forms)
  (let search ((tree forms) (found '()))
    (cond ((not (pair? tree)) found)
          ((eq? (car tree) 'lit) found)
          ((and (memq (car tree) '(set library-set)) (pair? (cdr tree)) (symbol? (cadr tree)))
           (search (cddr tree) (cons (cadr tree) found)))
          (else (search (cdr tree) (search (car tree) found))))))

;; /**
;;  * The procedures a program defines for good, as `(name . lambda)`: each
;;  * name its top level defines once, as a lambda, that nothing in its forms
;;  * assigns. Built ahead of time, a program runs no REPL and no debugger,
;;  * and every assignment of a variable of its own is written in its forms,
;;  * those its macros expand into among them, so such a name holds its lambda's
;;  * procedure from its definition on.
;;  * @param {list} cores - The program's forms, expanded.
;;  * @returns {list}
;;  */
(define (unit-procedures cores)
  (let* ((definitions (filter (lambda (form) (eq? (ast-tag form) 'define))
                              (append-map body-forms cores)))
         (defined (map ast-1 definitions))
         (assigned (assigned-anywhere cores)))
    (filter-map (lambda (definition)
                  (let ((name (ast-1 definition))
                        (value (ast-2 definition)))
                    (and (eq? (ast-tag value) 'lambda)
                         (= (count (cut eq? name <>) defined) 1)
                         (not (memq name assigned))
                         (cons name value))))
                definitions)))

;; /**
;;  * What `copyable-procedure` (cp0.scm) answered of each procedure asked
;;  * about, keyed by its closure, or generating ahead by its lambda: the
;;  * copyable procedure, or `none`. Asked at every call of a global that
;;  * holds a procedure of the unit, the question needs its lambda and walks
;;  * its body, so it is answered once for each.
;;  * @type {WeakMap}
;;  */
(define copyable-procedures (make-weak-table))

;; /**
;;  * Whether calls of a procedure may be written as its body, as far as the
;;  * procedure alone decides (`copyable-procedure` in cp0.scm), answered once
;;  * for each.
;;  * @param {object} key - The procedure's closure, or its lambda.
;;  * @param {procedure} lambda-of - Gives its lambda, as a core form.
;;  * @returns {copyable|boolean} The procedure, or #f.
;;  */
(define (copyable-procedure-of key lambda-of)
  (let ((answer (weak-table-ref copyable-procedures key)))
    (if answer
        (and (copyable? answer) answer)
        (let ((procedure (copyable-procedure (lambda-of))))
          (weak-table-set! copyable-procedures key (or procedure 'none))
          procedure))))

;; /**
;;  * The procedure a global names, if the unit the call is in defines it for
;;  * good: one defined at its top level, a closed environment, assigned by no
;;  * code expanded so far (`%environment-assigned?`). Generating ahead, one
;;  * the program defines for good (`ahead-procedures`). Otherwise the
;;  * procedure the global holds as the call is compiled, a lambda of the
;;  * unit's made, while code here that took a name for good has not fallen
;;  * back: a call relying on it takes its global (`simplified-core`), so that
;;  * the code falls back should code expanded later assign it.
;;  * @param {list} ref - A `var` or `library-var` core form.
;;  * @param {object} env - The environment the procedure runs in.
;;  * @returns {pair|boolean} (key . lambda-of), the key what answers about
;;  *   the procedure are kept by (`copyable-procedure-of`) and `lambda-of`
;;  *   giving its lambda as a core form; or #f.
;;  */
(define (unit-procedure ref env)
  (let* ((binding (reference-binding ref env))
         (holder (car binding))
         (name (cdr binding)))
    (and holder
         (%environment-strict? holder)
         (not (%environment-assigned? holder name))
         (if (generating-ahead?)
             (and-let* ((unit (ahead-procedures))
                        ((eq? (car unit) holder))
                        (definition (assq name (cdr unit))))
               (cons (cdr definition) (lambda () (cdr definition))))
             (and-let* (((not (%fallen-back? holder)))
                        (value (environment-value holder (symbol->string name)))
                        ((procedure? value))
                        ((not (js-undefined? (js-ref value "body"))))
                        ((eq? (closure-environment value) holder)))
               (cons value (lambda () (closure-lambda value (symbol->string name)))))))))

;; /**
;;  * The procedure a global names, if a call of it may be written as its
;;  * body (`inlined-call` in cp0.scm): one the unit defines for good
;;  * (`unit-procedure`) that is copyable (`copyable-procedure`).
;;  * @param {list} ref - A `var` or `library-var` core form.
;;  * @param {object} env - The environment the procedure runs in.
;;  * @returns {copyable|boolean} The procedure, or #f.
;;  */
(define (inlinable-callee ref env)
  (and-let* ((procedure (unit-procedure ref env)))
    (copyable-procedure-of (car procedure) (cdr procedure))))

;; /**
;;  * The globals among a procedure's that an entry on raw doubles may call
;;  * through the callee's own (`raw-callable-globals` in raw.scm): each the
;;  * program defines for good, generating ahead (`ahead-procedures`), or else
;;  * one its environment -- closed, and assigning it nowhere so far -- binds
;;  * to a procedure that is not a primitive, which has no such entry. Only a
;;  * hint: the entry reads the callee's at each call through its global, and a
;;  * callee without one fails the call, its caller's fast form going on.
;;  * @param {list} globals - The procedure's globals, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @param {object|boolean} env - The environment it will run in, or #f.
;;  * @returns {list} The globals.
;;  */
(define (raw-callee-globals globals library-globals env)
  (define (callee? g)
    (if (generating-ahead?)
        (and-let* ((unit (ahead-procedures))
                   ((eq? (car unit) env)))
          (and (assq g (cdr unit)) #t))
        (and (%environment-strict? env)
             (not (%environment-assigned? env g))
             (let ((value (environment-value env (symbol->string g))))
               (and (procedure? value)
                    (not (bound-to-primitive? env (symbol->string g))))))))
  (if env
      (filter (lambda (g) (and (not (assq g library-globals)) (callee? g))) globals)
      '()))

;; /**
;;  * What the search for regions asks of a procedure a continuation is handed
;;  * to (`escape-sites` in escape.scm): given a global, the lambda of the
;;  * procedure it names, if the unit defines it for good (`unit-procedure`),
;;  * the same lambda each time it is asked for the same procedure. Rebuilt
;;  * from a closure, a lambda is a new list each time, and the search knows a
;;  * procedure it is already asking about, as one handing a continuation on to
;;  * itself does, by its lambda (`escape-only-parameter?`): a new one each
;;  * time, it would ask again without end.
;;  * @param {object} env - The environment the procedures run in.
;;  * @returns {procedure} Given a `var` or `library-var` core form, the lambda,
;;  *   or #f.
;;  */
(define (unit-lambdas env)
  (let ((known '()))
    (lambda (ref)
      (and-let* ((procedure (unit-procedure ref env)))
        (cond ((assq (car procedure) known) => cdr)
              (else (let ((lam ((cdr procedure))))
                      (set! known (cons (cons (car procedure) lam) known))
                      lam)))))))

;; /**
;;  * A procedure's core form with the calls cp0.scm rewrites rewritten where
;;  * the globals they name are known for good (`usable-reference?`), and the
;;  * calls of small procedures of its unit written as their bodies
;;  * (`inlinable-callee`); its `call/cc`s used only to escape, to be compiled
;;  * as regions (`escape-sites` in escape.scm); and the globals taken by
;;  * either, each as (environment . name), which its code is to fall back on
;;  * should one change, as on an import `fixed-primitives` takes. Not while
;;  * the tier compiles for DevTools, whose ways back are the debugger's, and
;;  * which steps through the code the program wrote.
;;  * @param {list} node - A lambda's core form.
;;  * @param {object|boolean} env - The environment it will run in, or #f.
;;  * @param {boolean|symbol} for-devtools? - As for `emit-lowered`.
;;  * @returns {values} The core form, the globals, and its regions
;;  *   (`escape-regions`).
;;  */
(define (simplified-core node env for-devtools?)
  (cond (for-devtools? (values node '() #f))
        (env
         (let*-values (((usable?) (cut usable-reference? <> <> env))
                       ((form taken) (simplify-core node usable? (cut inlinable-callee <> env)))
                       ((sites relied) (escape-sites form usable? (unit-lambdas env))))
           (values form
                   (delete-duplicates (map (cut reference-binding <> env) (append taken relied)))
                   (escape-region-table sites))))
        (else (values node '() (plain-regions node #f)))))

;; /**
;;  * The regions of a procedure's core form that rely on no global
;;  * (`escape-sites`): where its continuation is only called, and handed to
;;  * nothing it would have to know. None while the tier compiles for DevTools.
;;  * @param {list} node - A lambda's core form.
;;  * @param {boolean|symbol} for-devtools? - As for `emit-lowered`.
;;  * @returns {WeakMap|boolean} The regions (`escape-regions`), or #f.
;;  */
(define (plain-regions node for-devtools?)
  (and (not for-devtools?)
       (let-values (((sites relied) (escape-sites node (lambda (ref kind) #f) (lambda (ref) #f))))
         (escape-region-table sites))))

;; /**
;;  * Notes the globals a procedure's code was compiled taking for what a
;;  * rewrite of cp0.scm took them for (`simplified-core`), so that should one
;;  * change, the code falls back, as `assume-fixed!` does for an import.
;;  * @param {list} taken - (environment . name) for each.
;;  */
(define (assume-taken! taken)
  (for-each (lambda (binding) (%environment-assume-fixed! (car binding) (list (cdr binding)))) taken))

;; /**
;;  * What a global of a procedure holds where it will run -- for a library's
;;  * binding, in the library's environment -- or #f if nothing there binds
;;  * it, or there is no environment to look in.
;;  * @param {symbol} g - The global.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @param {object|boolean} env - The environment it will run in, or #f.
;;  * @returns {*}
;;  */
(define (global-value g library-globals env)
  (let* ((library (assq g library-globals))
         (holder (if library (cddr library) env)))
    (and holder (environment-value holder (symbol->string (if library (cadr library) g))))))

;; /**
;;  * The first of a procedure's globals that holds, where it will run, a
;;  * procedure that stops the program for the debugger -- the `pause` the CLI
;;  * and the REPL page bind, marked `stopsForDebugger` (`pauseProcedure` in
;;  * src/debug/scheme_debug_runtime.js) -- or #f.
;;  * @param {list} globals - The procedure's globals, as symbols.
;;  * @param {procedure} value-of - What a global holds where it will run, or
;;  *   #f.
;;  * @returns {symbol|boolean}
;;  */
(define (debugger-stop-among globals value-of)
  (find (lambda (g)
          (let ((value (value-of g)))
            (and (procedure? value) (eq? (js-ref value "stopsForDebugger") #t))))
        globals))

;; /**
;;  * Why a procedure is left to the interpreter for calling one that stops the
;;  * program for the debugger, or #f. The program stops at its next step, and
;;  * only an interpreted procedure has a next step of its own: a compiled one
;;  * runs on to its end, and the program would stop, if anywhere, in its
;;  * caller. Asked of what the global holds, not its name, so that a
;;  * program's own `pause` is compiled as any procedure is; a global bound to
;;  * the debugger's after its callers were compiled stops them in their
;;  * callers.
;;  * @param {list} globals - The procedure's globals, as symbols.
;;  * @param {procedure} value-of - What a global holds where it will run, or
;;  *   #f.
;;  * @returns {string|boolean}
;;  */
(define (debugger-stop-decline globals value-of)
  (let ((g (debugger-stop-among globals value-of)))
    (and g (string-append "calls '" (symbol->string g) "', which stops the program for the debugger"))))

;; /**
;;  * The globals among a procedure's that hold a record's constructor,
;;  * predicate, accessor or modifier where it will run -- for a library's
;;  * binding, in the library's environment -- each as (global kind . what)
;;  * (`%record-procedure-kind`): a call of one makes, tests, reads or writes
;;  * the record inline ("Records" in emit.scm), checking as it runs that the
;;  * global still holds one that does the same.
;;  * @param {list} globals - The procedure's globals, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's binding.
;;  * @param {object|boolean} env - The environment it will run in, or #f.
;;  * @returns {list}
;;  */
(define (record-globals globals library-globals env)
  (filter-map (lambda (g)
                (let* ((value (global-value g library-globals env))
                       (kind (and value (%record-procedure-kind value))))
                  (and kind (cons g kind))))
              globals))

;; /**
;;  * Generates a lowered procedure's JavaScript.
;;  * @param {lowered-lambda|lowering-failure} lowered - What `lower-lambda`
;;  *   answered.
;;  * @param {string} name - The name to compile it under.
;;  * @param {procedure|boolean} closure - The closure it comes from, or #f.
;;  * @param {object} env - The environment it will run in.
;;  * @param {object|boolean} span - Its source span, or #f.
;;  * @param {boolean} for-devtools? - Whether it is compiled while DevTools
;;  *   debugs the program (`tier-compile-eagerly!` in tier.scm): then each
;;  *   procedure its code makes can be made an interpreted closure again, for
;;  *   the REPL's debugger (`way-back` in `emit.scm`), and its source map
;;  *   gives the scopes of its Scheme (`scopes.scm`), which cost as much
;;  *   again to make as the rest of the code and its map.
;;  * @param {boolean} late? - Whether each resumable form is to be made when
;;  *   first needed ("Resumable forms made when first needed" in emit.scm):
;;  *   only for code made a procedure beside the program, by
;;  *   `compile-lambda`, never for code compiled for DevTools; code a build
;;  *   writes down keeps them.
;;  * @param {list} taken - The globals a rewrite of cp0.scm took for good, as
;;  *   (environment . name) (`simplified-core`).
;;  * @returns {generated|declined|boolean} The code, or why it is too large to
;;  *   keep; or #f if a rewrite took globals for good that the code cannot
;;  *   fall back from, when the procedure is to be lowered again as the
;;  *   program wrote it.
;;  */
(define (emit-lowered lowered name closure env span for-devtools? late? taken)
  ;; A lambda rebuilt from a closure (`closure-lambda`), or made for a
  ;; top-level expression (`expression-thunk`), has no span of its own: the
  ;; procedure's is its, which the scopes of its source map are placed by
  ;; (`original-scopes` in scopes.scm).
  (if (and span (not (node-span (lowered-ir lowered))))
      (weak-table-set! node-spans (lowered-ir lowered) span))
  (let* ((globals (lowered-globals lowered))
         (library-globals (lowered-library-globals lowered))
         (primitives (guarded-globals globals library-globals env))
         (procedures (library-procedure-globals globals library-globals env))
         (fixed (fixed-primitives (append primitives procedures) library-globals env for-devtools?))
         ;; A library procedure is expanded only where it is taken for good.
         (guarded (append primitives (filter (lambda (g) (memq g fixed)) procedures)))
         (falls-back? (and (or (pair? fixed) (pair? taken)) (not (generating-ahead?))))
         (callees (raw-callee-globals globals library-globals env))
         (generate (lambda (guarded fixed ways-back)
                     (parameterize ((raw-callable-globals callees))
                       (generate-unit (lowered-ir lowered) globals library-globals name guarded
                                      ways-back (eq? for-devtools? #t)
                                      (record-globals globals library-globals env) fixed late?))))
         ;; A procedure left with no way back to fall back by could not stop
         ;; taking an import for its primitive: the unit keeps its tests, and
         ;; expands no library procedure; and its rewrites must be undone.
         (unit (let ((first (generate guarded fixed (if falls-back? 'fallback for-devtools?))))
                 (cond ((not (and falls-back? (list-ref first 4)))
                        (when falls-back?
                          (assume-fixed! fixed library-globals env)
                          (assume-taken! taken))
                        first)
                       ((pair? taken) #f)
                       (else (generate primitives '() for-devtools?))))))
    (cond ((not unit) #f)
          ((source-too-large (car unit)) => (lambda (reason) (make-declined name reason #f)))
          (else (make-generated name closure env span (car unit) (cadr unit) globals (caddr unit)
                                library-globals (cadddr unit))))))

;; ---------------------------------------------------------------------------
;; When the compiler fails
;; ---------------------------------------------------------------------------
;;
;; The compiler is an optimization, so nothing it does may change what a
;; program does. An error raised while it compiles a procedure is a bug of its
;; own: the procedure is declined, and runs interpreted, and the failure is
;; written to the error port -- the console on a page, standard error under the
;; CLI -- and kept, so that the test suites, which run with the compiler on,
;; fail on any. A procedure declined for a reason the compiler gives is no
;; failure.

;; The failures not yet taken, newest first, each as (name . message).
(define compiler-failures '())

;; /**
;;  * The port the compiler warns of its failures on: the error port current
;;  * when the compiler started, the console's. The compiler shares the
;;  * program's libraries, and so its current ports, and a program capturing
;;  * its own errors with `parameterize` would capture the compiler's warnings
;;  * too, which are not the program's. A parameter of the compiler's own, so
;;  * that its tests can.
;;  * @type {parameter}
;;  */
(define compiler-warning-port (make-parameter (current-error-port)))

;; /**
;;  * The message an error raised in the compiler carries.
;;  * @param {*} e - What was raised.
;;  * @returns {string}
;;  */
(define (failure-message e)
  (if (error-object? e) (error-object-message e) "an object that is not an error was raised"))

;; /**
;;  * Declines a procedure the compiler failed on, warning of it and keeping it.
;;  * @param {string|boolean} name - The procedure's name, or #f.
;;  * @param {*} e - What the compiler raised.
;;  * @returns {declined}
;;  */
(define (compiler-failed name e)
  (let ((message (failure-message e))
        (port (compiler-warning-port))
        (named (if (string? name) name "an expression")))
    (set! compiler-failures (cons (cons named message) compiler-failures))
    (write-string (string-append "scheme-js: the compiler failed on " named
                                 ", which runs interpreted instead. This is a bug in the compiler: "
                                 message "\n")
                  port)
    (flush-output-port port)
    (make-declined name (string-append "the compiler failed: " message) #f)))

;; /**
;;  * What a thunk that compiles a procedure answers, or the procedure declined
;;  * if the compiler raises (`compiler-failed`). The one procedure here the
;;  * compiler leaves interpreted when it compiles itself, since `guard` is a
;;  * control form; what it calls is compiled.
;;  * @param {string|boolean} name - The procedure's name, or #f.
;;  * @param {procedure} thunk - The compiling.
;;  * @returns {generated|compiled|declined}
;;  */
(define (unless-failing name thunk)
  (guard (e (#t (compiler-failed name e)))
    (thunk)))

;; /**
;;  * The compiler's failures since they were last taken, oldest first, each as
;;  * (name . message); none are kept after.
;;  * @returns {list}
;;  */
(define (take-compiler-failures!)
  (let ((failures (reverse compiler-failures)))
    (set! compiler-failures '())
    failures))

;; /**
;;  * Lowers a lambda, as the tagged list `ir.scm` reads, with its calls of
;;  * library procedures cp0.scm rewrites rewritten where their globals are
;;  * known (`simplified-core`), and generates its JavaScript, raising if the
;;  * compiler fails.
;;  * @param {list} node - The lambda.
;;  * @param {string} name - The name to compile it under.
;;  * @param {procedure|boolean} closure - The closure it comes from, or #f.
;;  * @param {object} env - The environment its globals resolve in.
;;  * @param {object|boolean} span - Its source span, or #f.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @param {boolean} for-devtools? - As for `emit-lowered`.
;;  * @param {boolean} late? - As for `emit-lowered`.
;;  * @param {list} [ordinary] - The control globals that are ordinary
;;  *   procedures where the code runs (`lowering-decline`).
;;  * @returns {generated|declined}
;;  */
(define (lower-and-emit node name closure env span decline-captures? for-devtools? late? . ordinary)
  (define (attempt node taken regions)
    (let* ((lowered (parameterize ((escape-regions regions)) (lower-lambda node)))
           (reason (or (apply lowering-decline lowered decline-captures? ordinary)
                       (debugger-stop-decline
                        (lowered-globals lowered)
                        (lambda (g) (global-value g (lowered-library-globals lowered) env))))))
      (if reason
          (make-declined name reason #f)
          (emit-lowered lowered name closure env span for-devtools? late? taken))))
  ;; Rewritten (`simplified-core`), or, should the rewritten form be
  ;; declined or need a way back it cannot have, as the program wrote it,
  ;; with only the regions that rely on nothing.
  (let-values (((simplified taken regions) (simplified-core node env for-devtools?)))
    (let ((result (and (pair? taken) (attempt simplified taken regions))))
      (if (generated? result)
          result
          (attempt node '() (plain-regions node for-devtools?))))))

;; /**
;;  * `lower-and-emit`, declining the procedure if the compiler fails.
;;  * @returns {generated|declined}
;;  */
(define (generate-lambda node name closure env span decline-captures? . ordinary)
  (unless-failing name
    (lambda () (apply lower-and-emit node name closure env span decline-captures? #f #f ordinary))))

;; /**
;;  * A file's name as a place in a `scheme:///` URL: a name that is itself a
;;  * URL -- a page's script with a `src` -- by its path, since its scheme and
;;  * host would only be repeated inside another URL; any other as it is.
;;  * @param {string} file - The name.
;;  * @returns {string}
;;  */
(define (file-place file)
  (let ((scheme-end (string-contains file "://")))
    (let ((path (and scheme-end
                     (string-index file (lambda (c) (char=? c #\/)) (+ scheme-end 3)))))
      (if path (substring file (+ path 1) (string-length file)) file))))

;; /**
;;  * Where generated code says it comes from, in a stack trace and in a
;;  * debugger's list of sources: `scheme:///` and the file the procedure was
;;  * read from (`file-place`) -- or else its library, or else the program --
;;  * and the procedure's name. Without it an engine names the code by where
;;  * `new Function` was called, the same for every procedure.
;;  * @param {generated} code - The code.
;;  * @returns {string} The URL.
;;  */
(define (source-url code)
  (let* ((span (generated-span code))
         (file (and span (span-file span)))
         (library (environment-library (generated-env code)))
         (place (cond (file (file-place file))
                      ;; A library's name, which the host keeps as a vector of strings.
                      (library (string-join (vector->list library) "/"))
                      (else "program"))))
    (string-append "scheme:///" (url-path-escape place) "/" (url-path-escape (generated-name code)))))

;; /**
;;  * How many lines the script `instantiate` makes has before the generated
;;  * code: the two of the function `new Function` wraps a body in, `function
;;  * anonymous(R,E,K` and `) {`, and the `'use strict';` before the body
;;  * (`instantiate` in `host.js`).
;;  */
(define lines-before-generated-code 3)

;; /**
;;  * Generated code as the script it runs as: named for a debugger by
;;  * `source-url`, and with its source map where it has one. Only as a program
;;  * runs: the build writes the same code into a module, whose own URL it has.
;;  * @param {generated} code - The code.
;;  * @returns {string}
;;  */
(define (script-of code)
  (let ((map (source-map (generated-spans code) lines-before-generated-code source-text
                         (lambda (file) file) (lambda (file) #f) (generated-scopes code))))
    (string-append (generated-source code)
                   "\n//# sourceURL=" (source-url code)
                   (if map (string-append "\n//# sourceMappingURL=" (source-map-url map)) ""))))

;; /**
;;  * Makes generated code a procedure.
;;  * @param {generated} code - The code.
;;  * @returns {compiled|declined} The procedure, with the script it was made
;;  *   from, or why JavaScript would not take the code.
;;  */
(define (instantiate-generated code)
  (let* ((script (script-of code))
         (late (find late-unit? (generated-constants code)))
         (procedure (instantiate script (generated-env code) (generated-constants code) (generated-span code))))
    (if late (set-late-unit-url! late (source-url code)))
    (if (string? procedure)
        (make-declined (generated-name code) procedure script)
        (make-compiled (generated-name code) procedure script))))

;; /**
;;  * Makes a procedure's resumable form the first time one of its frames is
;;  * resumed, for the stub in its place (`late-stub` in emit.scm, which
;;  * `R.lateTwin` calls this for): its code, named as the unit's is, with a
;;  * source map, as a function.
;;  * @param {late-unit} late - The unit's procedures.
;;  * @param {integer} index - The procedure's number.
;;  * @param {object} env - The environment the unit runs in.
;;  * @param {object} factories - The unit's factories, by name.
;;  * @returns {procedure} The resumable form.
;;  */
(define (make-late-twin late index env factories)
  (let* ((code (late-twin-code late index))
         (map (source-map (caddr code) lines-before-generated-code source-text
                          (lambda (file) file) (lambda (file) #f) #f))
         (script (string-append (car code)
                                "\n//# sourceURL=" (late-unit-url late) "$r" (number->string index)
                                (if map (string-append "\n//# sourceMappingURL=" (source-map-url map)) "")))
         (twin (instantiate-late-twin script env (cadr code) factories)))
    (if (string? twin)
        (error "the compiler could not make a resumable form" twin)
        twin)))

;; /**
;;  * Compiles a lambda: `lower-and-emit`, then `instantiate-generated`,
;;  * declining the procedure if the compiler fails in either. The code is
;;  * made a procedure here, beside the program, with the compiler loaded, so
;;  * it makes each resumable form when first needed, but compiled for DevTools.
;;  * @returns {compiled|declined}
;;  */
(define (compile-lambda node name closure env span decline-captures? for-devtools?)
  (unless-failing name
    (lambda ()
      (let ((result (lower-and-emit node name closure env span decline-captures? for-devtools?
                                    (not (eq? for-devtools? #t)))))
        (if (generated? result) (instantiate-generated result) result)))))

;; ---------------------------------------------------------------------------
;; Definitions, expressions and closures
;; ---------------------------------------------------------------------------

;; /**
;;  * Compiles a top-level procedure definition.
;;  * @param {object} node - The analyzed definition.
;;  * @param {object} env - The environment it belongs to.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @returns {compiled|declined}
;;  */
(define (compile-definition node env decline-captures?)
  (let ((form (ast->scheme node)))
    (cond
      ((not (eq? (ast-tag form) 'define)) (make-declined #f "not a top-level definition" #f))
      ((not (eq? (ast-tag (ast-2 form)) 'lambda))
       (make-declined (symbol->string (ast-1 form)) "definition is not a procedure" #f))
      (else (compile-lambda (ast-2 form) (symbol->string (ast-1 form)) #f env
                            (definition-span node) decline-captures? #f)))))

;; /**
;;  * A top-level expression as a lambda of no arguments, to call once.
;;  * @param {list} form - The expression, as `ir.scm` reads it.
;;  * @returns {list} The lambda.
;;  */
(define (expression-thunk form) (list 'lambda '() #f "top-level" form))

;; /**
;;  * Compiles a top-level expression, or the value of a definition that is not
;;  * a procedure, as a procedure of no arguments to call once.
;;  *
;;  * A program's own procedures are often not top-level definitions at all:
;;  * `benchmarks/r7rs/src/nboyer.scm` defines stubs, then assigns every real
;;  * procedure from inside one top-level `(let () ...)`, so compiling
;;  * definitions alone left the whole program interpreted. A definition whose
;;  * value is made by an expression -- a closure over a table, say -- is the
;;  * same case.
;;  *
;;  * Declined, and so interpreted: a form that defines at top level, since in a
;;  * procedure its definitions would become internal ones, and one that makes no
;;  * procedure and has no loop, since straight-line code runs once and
;;  * compiling it costs more than running it.
;;  *
;;  * @param {object} node - The analyzed expression.
;;  * @param {object} env - The environment its globals resolve in.
;;  * @param {string|boolean} name - The definition it is the value of, or #f.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @returns {compiled|declined} The outcome; a compiled procedure is the thunk.
;;  */
(define (compile-expression node env name decline-captures?)
  (compile-expression-form (ast->scheme node) env (ast-span node) name decline-captures?))

;; /**
;;  * `compile-expression`, for a form already read as `ir.scm` reads it.
;;  * @param {list} form - The expression.
;;  * @param {object} env - The environment its globals resolve in.
;;  * @param {object|boolean} span - Its source span, or #f.
;;  * @param {string|boolean} name - The definition it is the value of, or #f.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @returns {compiled|declined}
;;  */
(define (compile-expression-form form env span name decline-captures?)
  (cond
    ((defines-at-top-level? form) (make-declined name "defines at top level" #f))
    ((not (makes-procedures-or-loops? form))
     (make-declined name "makes no procedure and has no loop, so runs once" #f))
    (else (compile-thunk form env span decline-captures? #f))))

;; /**
;;  * Compiles a top-level form that defines nothing as a thunk, whatever it
;;  * does: one that runs once too, which a debugger stepping only into
;;  * compiled code needs compiled (`tier.scm`).
;;  * @param {list} form - The expression.
;;  * @param {object} env - The environment its globals resolve in.
;;  * @param {object|boolean} span - Its source span, or #f.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @param {boolean} for-devtools? - As for `emit-lowered`.
;;  * @returns {compiled|declined}
;;  */
(define (compile-thunk form env span decline-captures? for-devtools?)
  (compile-lambda (expression-thunk form) "top-level" #f env span decline-captures? for-devtools?))

;; /**
;;  * Compiles an interpreted closure, in its own environment, so its free
;;  * variables resolve as they did when it was interpreted: a library
;;  * procedure's globals live in that library's environment, not the program's.
;;  * @param {procedure} closure - The closure.
;;  * @param {string} name - The name to compile it under.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @param {boolean} for-devtools? - As for `emit-lowered`.
;;  * @returns {compiled|declined}
;;  */
(define (compile-closure closure name decline-captures? for-devtools?)
  (if (interpreted-closure? closure)
      (compile-lambda (closure-lambda closure name) name closure (closure-environment closure)
                      (closure-span closure) decline-captures? for-devtools?)
      (make-declined name "not an interpreted closure" #f)))

;; ---------------------------------------------------------------------------
;; An environment's procedures
;; ---------------------------------------------------------------------------

;; /**
;;  * Whether a closure was made in an environment or a scope inside it. A
;;  * procedure a library imported closes over the library that defined it,
;;  * which is never inside this one.
;;  * @param {procedure} closure - An interpreted closure.
;;  * @param {object} env - The environment.
;;  * @returns {boolean}
;;  */
(define (defined-within? closure env)
  (let walk ((scope (closure-environment closure)))
    (and scope (or (eq? scope env) (walk (environment-parent scope))))))

;; /**
;;  * Whether a closure was made at the top level of a program or a library,
;;  * rather than inside a procedure or a `let`. One made inside closes over
;;  * locals, which generated code reaches by their names, and a local's name
;;  * carries the counter the expander renamed it with in this run: code
;;  * generated for a prebuilt table, in one run, would look for it under a name
;;  * that the run installing the table did not give it.
;;  * @param {procedure} closure - An interpreted closure.
;;  * @returns {boolean}
;;  */
(define (made-at-top-level? closure)
  (let ((scope (closure-environment closure)))
    (if (or (not (environment-parent scope)) (environment-library scope)) #t #f)))

;; /**
;;  * The interpreted closures an environment binds, as (name . closure) with the
;;  * name a symbol, in the environment's order.
;;  * @param {object} env - The environment.
;;  * @param {boolean} own-only? - Only those made in the environment itself,
;;  *   leaving out what it imported: a library's environment holds a copy of
;;  *   everything it imports, and a table built for one library must not carry
;;  *   a second compiled copy of another's procedures.
;;  * @returns {list}
;;  */
(define (environment-closures env own-only?)
  (filter-map (lambda (binding)
                (let ((value (cdr binding)))
                  (and (interpreted-closure? value)
                       (or (not own-only?) (defined-within? value env))
                       (cons (string->symbol (car binding)) value))))
              (environment-bindings env)))

;; /**
;;  * Generates code for every procedure in an environment worth compiling,
;;  * without making procedures of it.
;;  *
;;  * Separate from making them so that one policy serves both callers: the
;;  * build step that writes generated source into the bundle, and
;;  * `compile-environment`, which makes the procedures at once. Two answers to
;;  * "which procedures do we compile" would drift, and the build's has to match
;;  * the running system's or the bundle would hold code for procedures the
;;  * system does not expect.
;;  *
;;  * @param {object} env - The environment.
;;  * @param {boolean} own-only? - As for `environment-closures`.
;;  * @param {boolean} decline-captures? - Decline every procedure a capture
;;  *   could unwind through, and every one that captures (`safety.scm`).
;;  * @param {boolean} strict? - With it, also decline one that calls a callee it
;;  *   cannot name.
;;  * @returns {pair} `(generated . declined)`, each in the environment's order.
;;  */
(define (generate-environment env own-only? decline-captures? strict?)
  (let* ((closures (environment-closures env own-only?))
         (unsafe (if decline-captures? (unsafe-closures closures env strict?) '())))
    (define (attempt entry)
      (let ((name (symbol->string (car entry)))
            (closure (cdr entry)))
        (cond ((assq (car entry) unsafe) => (lambda (u) (make-declined name (cdr u) #f)))
              ((not (made-at-top-level? closure))
               (make-declined name
                              (string-append "made inside a procedure, so it closes over that "
                                             "procedure's locals, which generated code finds by "
                                             "the names this run's renaming gave them")
                              #f))
              (else (generate-lambda (closure-lambda closure name) name closure
                                     (closure-environment closure) (closure-span closure)
                                     decline-captures?)))))
    (call-with-values (lambda () (partition generated? (map attempt closures))) cons)))

;; /**
;;  * Compiles the interpreted procedures already in an environment, replacing
;;  * each in place.
;;  *
;;  * The standard library is loaded and interpreted before anything considers
;;  * compiling it, so it cannot be compiled from source; a closure keeps its
;;  * parameters, body and environment, so it can be compiled afterwards
;;  * instead. `memq`, `assq`, `map` and `assoc` are themselves Scheme, and a
;;  * compiled procedure calling one interpreted crosses into the interpreter on
;;  * what is often its hottest path: on the compiler's own lowering, compiling
;;  * the library too was worth 10.8x. Callers pick up each compiled procedure
;;  * without being compiled again: they hold the closure, which runs compiled.
;;  *
;;  * @param {object} env - The environment.
;;  * @param {boolean} strict? - As for `generate-environment`.
;;  * @returns {pair|boolean} `(compiled . declined)`, or #f if generating code
;;  *   is not permitted here, so everything stays interpreted.
;;  */
(define (compile-environment env strict?)
  (and (code-generation-allowed?)
       (let* ((generation (generate-environment env #f #f strict?))
              (codes (car generation))
              (outcomes (map (lambda (code)
                               (unless-failing (generated-name code)
                                               (lambda () (instantiate-generated code))))
                             codes))
              (replaced (filter-map (lambda (code outcome)
                                      (and (compiled? outcome)
                                           (cons (generated-closure code) (compiled-procedure outcome))))
                                    codes outcomes)))
         ;; Each closure runs compiled, staying the object whatever holds it
         ;; has -- a library that imported it, a value made with it -- and is
         ;; recorded for a debugger to run as itself.
         (for-each (lambda (pair) (run-compiled! (car pair) (cdr pair))) replaced)
         (record-compiled-over! replaced env)
         (cons (filter compiled? outcomes) (append (cdr generation) (remove compiled? outcomes))))))

;; ---------------------------------------------------------------------------
;; A program
;; ---------------------------------------------------------------------------

;; /**
;;  * What running one top-level form of a program came to.
;;  * @property {symbol} kind - `procedure` for a procedure definition,
;;  *   `expression` for a form compiled as a thunk and called, `interpreted`
;;  *   for one the interpreter ran.
;;  * @property {compiled|declined} outcome - What compiling it came to.
;;  * @property {*} value - Its value; undefined for a definition.
;;  */
(define-record-type step
  (make-step kind outcome value)
  step?
  (kind step-kind)
  (outcome step-outcome)
  (value step-value))

;; /**
;;  * What compiling a program came to.
;;  * @property {list} compiled - The procedures compiled, by name.
;;  * @property {list} declined - Each definition declined.
;;  * @property {list} unsafe - What the capture rule declined, as (name .
;;  *   reason) with the name a symbol; empty unless it was asked for.
;;  * @property {integer} expressions - How many forms were compiled as thunks.
;;  * @property {*} value - The last form's value.
;;  */
(define-record-type program-run
  (make-program-run compiled declined unsafe expressions value)
  program-run?
  (compiled program-run-compiled)
  (declined program-run-declined)
  (unsafe program-run-unsafe)
  (expressions program-run-expressions)
  (value program-run-value))

;; /**
;;  * Runs one top-level form, compiling it first where that is worth it.
;;  *
;;  * A procedure definition runs as the interpreter runs it, and is then
;;  * compiled from the closure that made, so that the pair is recorded: a
;;  * debugger runs the closure while the program is debugged, and a procedure
;;  * whose continuations are re-entered is switched back to it for good. Any
;;  * other form is compiled as a thunk and called once where
;;  * `compile-expression` accepts it, and run by the interpreter otherwise.
;;  *
;;  * @param {object} node - The analyzed form.
;;  * @param {object} env - The program's environment.
;;  * @param {object} interpreter - The interpreter.
;;  * @param {list} unsafe - What the capture rule declined.
;;  * @param {boolean} decline-captures? - Whether to decline a capture.
;;  * @returns {step}
;;  */
(define (run-top-level node env interpreter unsafe decline-captures?)
  (let* ((form (ast->scheme node))
         (name (and (eq? (ast-tag form) 'define) (symbol->string (ast-1 form))))
         (ruled-out (and name (assq (ast-1 form) unsafe))))
    (cond
      ((procedure-definition? form)
       (run-form interpreter node env)
       (let* ((closure (environment-value env name))
              (outcome (if ruled-out
                           (make-declined name (cdr ruled-out) #f)
                           (compile-closure closure name decline-captures? #f))))
         (if (compiled? outcome)
             (let ((procedure (compiled-procedure outcome)))
               (run-compiled! closure procedure)
               (record-compiled-over! (list (cons closure procedure)) env)))
         (make-step 'procedure outcome js-undefined)))
      (else
       (let ((outcome (if ruled-out
                          (make-declined name (cdr ruled-out) #f)
                          (compile-expression-form (if name (ast-2 form) form) env
                                                   (if name (definition-span node) (ast-span node))
                                                   name decline-captures?))))
         (cond
           ((not (compiled? outcome)) (make-step 'interpreted outcome (run-form interpreter node env)))
           (name
            (environment-define! env name (run-thunk interpreter env (compiled-procedure outcome)))
            (make-step 'expression outcome js-undefined))
           (else
            (make-step 'expression outcome (run-thunk interpreter env (compiled-procedure outcome))))))))))

;; /**
;;  * Runs a program's top-level forms in order, compiling what is worth it as
;;  * it goes: in one pass, so the forms run in the program's order.
;;  *
;;  * @param {vector} nodes - The analyzed top-level forms, in order.
;;  * @param {object} env - The environment to define into.
;;  * @param {object} interpreter - The interpreter.
;;  * @param {boolean} decline-captures? - As for `generate-environment`,
;;  *   decided over the whole program before anything runs, since the answer
;;  *   for one procedure depends on what its callees do.
;;  * @param {boolean} strict? - As for `generate-environment`.
;;  * @returns {program-run}
;;  */
(define (compile-program nodes env interpreter decline-captures? strict?)
  (let* ((nodes (vector->list nodes))
         (unsafe (if decline-captures? (unsafe-definitions (map ast->scheme nodes) env strict?) '()))
         (steps (let run ((nodes nodes) (steps '()))
                  (if (null? nodes)
                      (reverse steps)
                      (run (cdr nodes)
                           (cons (run-top-level (car nodes) env interpreter unsafe decline-captures?)
                                 steps)))))
         (outcomes (map step-outcome steps)))
    (make-program-run
      (map compiled-name
           (filter compiled? (map step-outcome (filter (lambda (s) (eq? (step-kind s) 'procedure)) steps))))
      (filter (lambda (o) (and (declined? o) (declined-name o))) outcomes)
      unsafe
      (count (lambda (s) (eq? (step-kind s) 'expression)) steps)
      (if (null? steps) js-undefined (step-value (last steps))))))
