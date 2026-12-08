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
;;  * A lambda the lowering cannot express.
;;  * @property {string} reason - Why.
;;  */
(define-record-type lowering-failure
  (make-lowering-failure reason)
  lowering-failure?
  (reason lowering-failure-reason))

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

