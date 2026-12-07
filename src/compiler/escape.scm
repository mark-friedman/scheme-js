;;; escape.scm -- continuations used only to escape.
;;;
;;; `(call/cc (lambda (k) body))` captures a continuation, which compiled code
;;; does by saving every compiled frame beneath it and resuming each later
;;; (`capture` in src/compiler/runtime.js): what a `guard` costs, whether or
;;; not anything is raised, since `guard` is `call/cc` around
;;; `with-exception-handler` (src/core/scheme/control.scm). Most such `k`s are
;;; only ever called, to leave `body` early, and need none of that. This file
;;; finds them; the lowering compiles each such site as a region instead
;;; (`escape` in ir.scm): `k` an escape procedure that answers the unwind
;;; sentinel, which every frame between passes on without saving itself, and
;;; the region -- a frame of the runtime's (`callWithEscape`) -- takes it, with
;;; no frame saved and none resumed. Escape by return, rather than by a
;;; JavaScript `throw`: a throw cost more than the capture it replaced.
;;;
;;; A region is sound where `k` cannot be called once the region has
;;; returned, nor kept: then every call of `k` finds the region's frame
;;; beneath it, on the JavaScript stack or, where a capture or a move to the
;;; heap saved it, among saved frames. So a site is a region only where every
;;; use of `k` in the receiver's body is
;;;
;;;   * a call of it, or
;;;   * an argument for a parameter of a procedure of the unit's that is itself
;;;     used only so (`escape-only-parameter?`): a fixpoint over the unit, as
;;;     fibc's `c` is handed through `addc` and `fibc` itself,
;;;
;;; and reached only through lambdas that run within the region's extent: the
;;; receiver of a `call/cc` inside it, a handler and thunk given to the
;;; library's `with-exception-handler`, the thunks given to its
;;; `dynamic-wind`, and a procedure bound by `let` or `letrec` that is itself
;;; only called so. A lambda that is a value anywhere else may outlive the
;;; region, and `k` must not be in it.
;;;
;;; A site in tail position stays a capture if its receiver's body ends in a
;;; call of a procedure that could loop back to it: R7RS has `call/cc` call
;;; its receiver in tail position, so that call releases the caller's frame,
;;; where a region keeps its own. A body ending in `k`, a loop of its own, or
;;; `with-exception-handler` or `dynamic-wind`, whose thunk is in no tail
;;; position, keeps nothing the capture would not.

;; ---------------------------------------------------------------------------
;; What is known
;; ---------------------------------------------------------------------------

;; /**
;;  * The library procedures that call the procedures they are given only
;;  * within the extent of the call: `with-exception-handler` its thunk, once,
;;  * and its handler for a raise inside the thunk's extent; `dynamic-wind` its
;;  * thunk, once, and its before- and after-thunks on entering and leaving
;;  * that extent.
;;  * @type {list} Known procedures (cp0.scm).
;;  */
(define extent-procedures
  (list (make-known-procedure 'with-exception-handler "scheme.core" with-exception-handler)
        (make-known-procedure 'dynamic-wind "scheme.core" dynamic-wind)))

;; /**
;;  * What the analysis of one procedure knows and has found.
;;  * @property {procedure} usable? - Given a reference and a known
;;  *   procedure, whether it holds that procedure for good (`usable-reference?`
;;  *   in driver.scm).
;;  * @property {procedure} callee - Given a reference, the lambda of the
;;  *   procedure it holds for good, if its unit defines it, or #f.
;;  * @property {list} taken - The references whose procedures' parameters
;;  *   were found escape-only, which the code relies on.
;;  * @property {list} assumed - The parameters, as (lambda . index), being
;;  *   asked about: assumed escape-only while asked, so that a procedure
;;  *   handing its own parameter on to itself is.
;;  * @property {list} answers - The parameters asked about and answered, as
;;  *   ((lambda . index) . answer).
;;  */
(define-record-type escape-knowledge
  (make-escape-knowledge usable? callee taken assumed answers)
  escape-knowledge?
  (usable? escape-knowledge-usable?)
  (callee escape-knowledge-callee)
  (taken escape-knowledge-taken set-escape-knowledge-taken!)
  (assumed escape-knowledge-assumed set-escape-knowledge-assumed!)
  (answers escape-knowledge-answers set-escape-knowledge-answers!))

;; ---------------------------------------------------------------------------
;; Reading core forms
;; ---------------------------------------------------------------------------

;; /**
;;  * Whether a core form is a lambda.
;;  * @param {list} form - The form.
;;  * @returns {boolean}
;;  */
(define (lambda-form? form) (eq? (ast-tag form) 'lambda))

;; /**
;;  * The names a lambda binds: its parameters, and its rest parameter.
;;  * @param {list} form - A lambda's core form,
;;  *   (lambda params rest name body original-params original-rest).
;;  * @returns {list} Symbols.
;;  */
(define (lambda-bound form)
  (if (ast-2 form) (cons (ast-2 form) (ast-1 form)) (ast-1 form)))

;; /**
;;  * Whether a reference names a global, one of some names, that no local of
;;  * the procedure shadows; a library's binding, as a library's macro refers
;;  * to it, never is a local.
;;  * @param {list} ref - A core form.
;;  * @param {list} names - Symbols.
;;  * @param {list} locals - The locals in scope.
;;  * @returns {boolean}
;;  */
(define (global-named? ref names locals)
  (case (ast-tag ref)
    ((var) (and (memq (ast-1 ref) names) (not (memq (ast-1 ref) locals)) #t))
    ((library-var) (and (memq (ast-1 ref) names) #t))
    (else #f)))

;; /**
;;  * Whether an operator is `call/cc`, as the lowering takes it (`lower-call-cc`
;;  * in ir.scm).
;;  * @param {list} fn - The operator's core form.
;;  * @param {list} locals - The locals in scope.
;;  * @returns {boolean}
;;  */
(define (call/cc-operator? fn locals)
  (global-named? fn '(call/cc call-with-current-continuation) locals))

;; /**
;;  * Whether an operator holds, for good, a library procedure that calls what
;;  * it is given only within the extent of the call (`extent-procedures`),
;;  * noting it relied on if it does.
;;  * @param {list} fn - The operator's core form.
;;  * @param {list} locals - The locals in scope.
;;  * @param {escape-knowledge} kn - What is known.
;;  * @returns {boolean}
;;  */
(define (extent-operator? fn locals kn)
  (and (any (lambda (known)
              (and (global-named? fn (list (known-procedure-name known)) locals)
                   ((escape-knowledge-usable? kn) fn known)))
            extent-procedures)
       (begin (set-escape-knowledge-taken! kn (cons fn (escape-knowledge-taken kn)))
              #t)))

;; /**
;;  * Whether a core form mentions a name anywhere -- as a reference, or
;;  * assigned -- whatever binds it there. Errs toward yes: a parameter list
;;  * shaped like a reference counts.
;;  * @param {symbol} name - The name.
;;  * @param {list} form - The form.
;;  * @returns {boolean}
;;  */
(define (mentions-anywhere? name form)
  (let search ((tree form))
    (cond ((not (pair? tree)) #f)
          ((eq? (car tree) 'lit) #f)
          ((and (memq (car tree) '(var set scoped-var)) (pair? (cdr tree)) (eq? (cadr tree) name)) #t)
          (else (or (search (car tree)) (search (cdr tree)))))))

;; ---------------------------------------------------------------------------
;; A variable used only to escape
;; ---------------------------------------------------------------------------

;; /**
;;  * Whether every use of a variable in a body is a call of it, or an argument
;;  * for an escape-only parameter of a procedure of the unit's, each reached
;;  * only through lambdas that run within the extent of the code around them.
;;  * @param {symbol} name - The variable.
;;  * @param {list} body - A body's core form, whose definitions may bind the
;;  *   name again.
;;  * @param {escape-knowledge} kn - What is known.
;;  * @param {list} transparent - Lambdas known to run only within the extent:
;;  *   the members of a `letrec` group being asked about.
;;  * @param {list} locals - The locals in scope.
;;  * @returns {boolean}
;;  */
(define (escape-confined? name body kn transparent locals)
  ;; The form's uses of the name, the form in a body that does not bind it.
  (define (walk form locals transparent)
    (case (ast-tag form)
      ((var scoped-var) (not (eq? (ast-1 form) name)))
      ((lit library-var) #t)
      ((if) (every (cut walk <> locals transparent) (cdr form)))
      ((seq) (every (cut walk <> locals transparent) (ast-1 form)))
      ((set) (and (not (eq? (ast-1 form) name)) (walk (ast-2 form) locals transparent)))
      ((define) (walk (ast-2 form) locals transparent))
      ((library-set) (walk (ast-3 form) locals transparent))
      ((lambda) (walk-lambda form locals transparent))
      ((let) (walk-let form locals transparent))
      ((letrec) (walk-letrec form locals transparent #f))
      ((app) (walk-app form locals transparent))
      (else #f)))
  ;; A body: the name may be defined again in it.
  (define (walk-body body locals transparent)
    (let ((defined (defined-names (body-forms body))))
      (or (memq name defined) (walk body (append defined locals) transparent))))
  ;; A lambda that runs within the extent has its body walked as part of
  ;; it; any other may outlive it, and must not mention the name at all.
  (define (walk-lambda form locals transparent)
    (let ((bound (lambda-bound form)))
      (cond ((memq name bound) #t)
            ((memq form transparent) (walk-body (ast-4 form) (append bound locals) transparent))
            (else (not (mentions-anywhere? name (ast-4 form)))))))
  ;; (let var init body): a lambda bound to a variable used only so is part
  ;; of the extent.
  (define (walk-let form locals transparent)
    (let* ((var (ast-1 form))
           (init (ast-2 form))
           (inner (cons var locals))
           (held (and (lambda-form? init) (not (eq? var name))
                      (escape-confined? var (ast-3 form) kn transparent inner))))
      (and (walk init locals (if held (cons init transparent) transparent))
           (or (eq? var name) (walk-body (ast-3 form) inner transparent)))))
  ;; (letrec names inits body): the group's lambdas are part of the extent
  ;; if each name is used only so, each assumed so while it is asked about.
  ;; A named `let` is a group whose body is one of its names, applied where
  ;; it is made: that name, `called`, is a call there.
  (define (walk-letrec form locals transparent called)
    (let ((names (ast-1 form))
          (inits (ast-2 form))
          (body (ast-3 form)))
      (define (member-of init) (list-ref names (list-index (cut eq? init <>) inits)))
      (define (used-only-so? member within inner)
        (and (every (lambda (init) (escape-walk-confined? member init kn within inner)) inits)
             (or (and (eq? member called) (equal? body (list 'var member)))
                 (escape-confined? member body kn within inner))))
      (or (memq name names)
          (let* ((inner (append names locals))
                 (group (let shrink ((members (filter lambda-form? inits)))
                          (let* ((within (append members transparent))
                                 (kept (filter (lambda (init) (used-only-so? (member-of init) within inner))
                                               members)))
                            (if (= (length kept) (length members)) members (shrink kept)))))
                 (within (append group transparent)))
            (and (every (cut walk <> inner within) inits)
                 (walk-body body inner within))))))
  ;; (app fn args): a call of the name, the name handed on, and the lambdas
  ;; that run within the call's extent: the operator, if it is one -- a
  ;; `let` is a lambda applied where it is written -- with each lambda bound
  ;; to one of its parameters that is used only so; a named `let`'s group;
  ;; and those `call/cc` or an extent procedure is given.
  (define (walk-app form locals transparent)
    (let* ((fn (ast-1 form))
           (args (ast-2 form))
           (within (append (cond ((lambda-form? fn) (cons fn (bound-and-held fn args locals transparent)))
                                 ((and (call/cc-operator? fn locals) (= (length args) 1)) args)
                                 ((extent-operator? fn locals kn) args)
                                 (else '()))
                           transparent)))
      (and (cond ((and (eq? (ast-tag fn) 'var) (eq? (ast-1 fn) name)) #t)
                 ((and (eq? (ast-tag fn) 'letrec) (eq? (ast-tag (ast-3 fn)) 'var))
                  (walk-letrec fn locals within (ast-1 (ast-3 fn))))
                 (else (walk fn locals within)))
           (let each ((args args) (i 0))
             (or (null? args)
                 (and (if (and (eq? (ast-tag (car args)) 'var) (eq? (ast-1 (car args)) name))
                          (escape-only-argument? fn i locals kn)
                          (walk (car args) locals within))
                      (each (cdr args) (+ i 1))))))))
  ;; The lambdas among an applied lambda's arguments bound to parameters used
  ;; only so in its body.
  (define (bound-and-held fn args locals transparent)
    (let ((inner (append (lambda-bound fn) locals)))
      (let pair-up ((params (ast-1 fn)) (args args) (held '()))
        (if (or (null? params) (null? args))
            held
            (pair-up (cdr params) (cdr args)
                     (if (and (lambda-form? (car args))
                              (not (eq? (car params) name))
                              (escape-confined? (car params) (ast-4 fn) kn transparent inner))
                         (cons (car args) held)
                         held))))))
  (walk-body body locals transparent))

;; /**
;;  * `escape-confined?` of a form that is not a body: one of a `letrec`'s
;;  * inits, which is the group's own lambda, walked as part of the extent
;;  * when it is among the lambdas known to be.
;;  * @param {symbol} name - The variable.
;;  * @param {list} form - The form.
;;  * @param {escape-knowledge} kn - What is known.
;;  * @param {list} transparent - Lambdas known to run within the extent.
;;  * @param {list} locals - The locals in scope.
;;  * @returns {boolean}
;;  */
(define (escape-walk-confined? name form kn transparent locals)
  (escape-confined? name (list 'seq (list form)) kn transparent locals))

;; /**
;;  * Whether a variable handed as an argument at an index to an operator is
;;  * used only to escape there: the operator holds, for good, a procedure of
;;  * the unit's, and its parameter at the index is escape-only. The operator
;;  * is then relied on, and noted.
;;  * @param {list} fn - The operator's core form.
;;  * @param {integer} index - The argument's index.
;;  * @param {list} locals - The locals in scope.
;;  * @param {escape-knowledge} kn - What is known.
;;  * @returns {boolean}
;;  */
(define (escape-only-argument? fn index locals kn)
  (and (or (and (eq? (ast-tag fn) 'var) (not (memq (ast-1 fn) locals)))
           (eq? (ast-tag fn) 'library-var))
       (and-let* ((lam ((escape-knowledge-callee kn) fn))
                  ((lambda-form? lam))
                  ((escape-only-parameter? lam index kn)))
         (set-escape-knowledge-taken! kn (cons fn (escape-knowledge-taken kn)))
         #t)))

;; /**
;;  * Whether a procedure's parameter at an index is used only to escape in
;;  * its body: assumed so while asked, so that a procedure handing it on to
;;  * itself, or to another that hands it back, is. A parameter found not to
;;  * be is not, whatever was assumed; one found to be only while something
;;  * else was assumed is answered again when next asked.
;;  * @param {list} lam - The procedure's lambda.
;;  * @param {integer} index - The parameter's index.
;;  * @param {escape-knowledge} kn - What is known.
;;  * @returns {boolean}
;;  */
(define (escape-only-parameter? lam index kn)
  (define (same? entry) (and (eq? (car entry) lam) (= (cdr entry) index)))
  (let ((params (ast-1 lam)))
    (cond ((>= index (length params)) #f)
          ((find (lambda (entry) (same? (car entry))) (escape-knowledge-answers kn)) => cdr)
          ((find same? (escape-knowledge-assumed kn)) #t)
          (else
           (let ((outer (escape-knowledge-assumed kn)))
             (set-escape-knowledge-assumed! kn (cons (cons lam index) outer))
             (let ((answer (escape-confined? (list-ref params index) (ast-4 lam) kn '() (lambda-bound lam))))
               (set-escape-knowledge-assumed! kn outer)
               (if (or (not answer) (null? outer))
                   (set-escape-knowledge-answers! kn (cons (cons (cons lam index) answer)
                                                           (escape-knowledge-answers kn))))
               answer))))))

;; ---------------------------------------------------------------------------
;; Tail position
;; ---------------------------------------------------------------------------

;; /**
;;  * Whether a receiver's body, its `call/cc` in tail position, keeps nothing
;;  * as a region that the capture would release: each call in tail position
;;  * in it is of the continuation, of a loop of the body's own, or of
;;  * `with-exception-handler` or `dynamic-wind`.
;;  * @param {symbol} name - The receiver's parameter.
;;  * @param {list} body - The receiver's body.
;;  * @param {escape-knowledge} kn - What is known.
;;  * @param {list} locals - The locals in scope.
;;  * @returns {boolean}
;;  */
(define (escape-tail-safe? name body kn locals)
  (let safe? ((form body) (loops '()))
    (case (ast-tag form)
      ((if) (and (safe? (ast-2 form) loops) (safe? (ast-3 form) loops)))
      ((seq) (or (null? (ast-1 form)) (safe? (last (ast-1 form)) loops)))
      ((let)
       (let ((init (ast-2 form)))
         (if (lambda-form? init)
             (and (safe? (ast-4 init) loops) (safe? (ast-3 form) (cons (ast-1 form) loops)))
             (safe? (ast-3 form) loops))))
      ((letrec)
       (let* ((group (filter-map (lambda (n init) (and (lambda-form? init) n)) (ast-1 form) (ast-2 form)))
              (loops (append group loops)))
         (and (every (lambda (init) (or (not (lambda-form? init)) (safe? (ast-4 init) loops))) (ast-2 form))
              (safe? (ast-3 form) loops))))
      ((app)
       (let ((fn (ast-1 form)))
         (cond ((and (eq? (ast-tag fn) 'var) (or (eq? (ast-1 fn) name) (memq (ast-1 fn) loops))) #t)
               ;; A named `let`: its group, applied where it is made.
               ((eq? (ast-tag fn) 'letrec) (safe? fn loops))
               ;; A `let`: its body, with the lambdas it binds as loops.
               ((lambda-form? fn)
                (let pair-up ((params (ast-1 fn)) (args (ast-2 form)) (loops loops))
                  (cond ((or (null? params) (null? args)) (safe? (ast-4 fn) loops))
                        ((lambda-form? (car args))
                         (and (safe? (ast-4 (car args)) (cons (car params) loops))
                              (pair-up (cdr params) (cdr args) (cons (car params) loops))))
                        (else (pair-up (cdr params) (cdr args) loops)))))
               (else (extent-operator? fn locals kn)))))
      (else #t))))

;; ---------------------------------------------------------------------------
;; The sites
;; ---------------------------------------------------------------------------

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
;;  * The table of regions for an attempt at lowering a procedure
;;  * (`escape-regions`).
;;  * @param {list} sites - The regions' core forms (`escape-sites`).
;;  * @returns {WeakMap}
;;  */
(define (escape-region-table sites)
  (let ((table (make-weak-table)))
    (for-each (cut weak-table-set! table <> #t) sites)
    table))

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

;; /**
;;  * The `call/cc`s of a procedure to compile as regions, and what they rely
;;  * on: each whose receiver is a lambda of one parameter written in place,
;;  * that parameter used only to escape, kept a capture in tail position
;;  * where a region would keep a frame the capture releases.
;;  * @param {list} node - The procedure's core lambda.
;;  * @param {procedure} usable? - Given a reference and a known procedure,
;;  *   whether it holds that procedure for good.
;;  * @param {procedure} callee - Given a reference, the lambda of the
;;  *   procedure it holds for good, if its unit defines it, or #f: the same
;;  *   lambda each time for the same procedure, since a parameter being asked
;;  *   about is known by its lambda (`escape-only-parameter?`).
;;  * @returns {values} The `call/cc` applications, in the order of the
;;  *   text, and the references relied on, perhaps more than once.
;;  */
(define (escape-sites node usable? callee)
  (let ((kn (make-escape-knowledge usable? callee '() '() '()))
        (sites '()))
    (define (site? form tail? locals)
      (and-let* ((args (ast-2 form))
                 ((call/cc-operator? (ast-1 form) locals))
                 ((= (length args) 1))
                 (receiver (car args))
                 ((lambda-form? receiver))
                 ((not (ast-2 receiver)))
                 ((= (length (ast-1 receiver)) 1)))
        (let ((k (car (ast-1 receiver)))
              (inner (cons (car (ast-1 receiver)) locals)))
          (and (escape-confined? k (ast-4 receiver) kn '() inner)
               (or (not tail?) (escape-tail-safe? k (ast-4 receiver) kn inner))))))
    (define (each forms tail? locals) (for-each (cut search <> #f locals) forms))
    (define (search form tail? locals)
      (case (ast-tag form)
        ((if) (search (ast-1 form) #f locals) (search (ast-2 form) tail? locals) (search (ast-3 form) tail? locals))
        ((seq)
         (let walk ((forms (ast-1 form)))
           (if (pair? forms)
               (begin (search (car forms) (and tail? (null? (cdr forms))) locals)
                      (walk (cdr forms))))))
        ((set define) (search (ast-2 form) #f locals))
        ((library-set) (search (ast-3 form) #f locals))
        ((lambda) (search-body (ast-4 form) (append (lambda-bound form) locals)))
        ((let) (search (ast-2 form) #f locals) (search-body (ast-3 form) (cons (ast-1 form) locals) tail?))
        ((letrec)
         (let ((inner (append (ast-1 form) locals)))
           (each (ast-2 form) #f inner)
           (search-body (ast-3 form) inner tail?)))
        ((app)
         (if (site? form tail? locals) (set! sites (cons form sites)))
         (search (ast-1 form) #f locals)
         (each (ast-2 form) #f locals))
        (else #f)))
    (define (search-body body locals . tail)
      (search body (or (null? tail) (car tail)) (append (defined-names (body-forms body)) locals)))
    (search-body (ast-4 node) (lambda-bound node))
    (values (reverse sites) (escape-knowledge-taken kn))))
