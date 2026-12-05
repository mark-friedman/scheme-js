;; JavaScript Promise Interoperability - Scheme Implementation
;;
;; `async-lambda`, procedures whose bodies wait for promises with `await`, and
;; procedures that compose promises.
;;
;; Every page imports this library as it starts, so it imports only libraries
;; a page has loaded by then; the transformer below walks lists with small
;; loops of its own rather than load SRFI 1 into every page for them.

;; ============================================================================
;; async-lambda
;; ============================================================================
;;
;; An async-lambda is a procedure that returns a promise of its body's value,
;; and whose body can wait for a promise to settle, with `await`, wherever it
;; evaluates an expression: in a binding, a test, an argument, a loop, a
;; `guard`. Its expansion is the body in continuation-passing style over
;; promises: where the body waits, the rest of it becomes a procedure that a
;; reaction to the promise calls with the value waited for (`%async-then`),
;; and what the reaction returns -- a value, or the promise of the rest's next
;; wait -- is what the promise of the wait settles to. An expression in which
;; nothing waits is left as it was written, so the code between two waits is
;; ordinary code, compiled as any other.
;;
;;   (async-lambda (url)
;;     (let ((response (await (fetch url))))
;;       (process (await (parse-json response)))))
;;
;; expands, but for the renaming, into
;;
;;   (lambda (url)
;;     (guard (e (#t (js-promise-reject e)))
;;       (js-promise-resolve
;;        (%async-then (fetch url)
;;          (lambda (v_1)
;;            (let ((response v_1))
;;              (%async-then (parse-json response)
;;                (lambda (v_2) (process v_2)))))))))
;;
;; The `guard` makes a raise before the first wait reject the promise, as one
;; after it does, rather than escape to the caller.
;;
;; The forms the expansion knows are those of (scheme base) that evaluate
;; expressions -- `begin`, `if`, `when`, `unless`, `cond`, `case`, `and`,
;; `or`, `let`, named `let`, `let*`, `letrec`, `letrec*`, `let-values`,
;; `let*-values`, `do`, `set!`, `guard` -- and the definitions at the head of
;; a body. A named `let` whose body waits is an async procedure: a call of it
;; in its body waits for it, unless the call is the body's result. Any other
;; form whose head is not a keyword is taken for a procedure call, and an
;; `await` in the use of some other macro is therefore waited for as one in an
;; argument would be, before the macro's use runs. An `await` inside a
;; `lambda`, a quasiquote, `parameterize` or a definition after an expression
;; cannot wait, and is a syntax error, as is an `await` outside an
;; async-lambda.
;;
;; While expanding, the rest of the body after an expression is a
;; continuation (`<async-k>`). One that builds code may be used once: before
;; it would be used twice -- after each arm of an `if` -- or inside a scope
;; the body binds, where the code it builds could refer to the body's
;; variables in place of the ones it meant, it is made a join, a procedure in
;; the expansion that is called with the value.

;; /**
;;  * The rest of an async-lambda's body after an expression, while expanding
;;  * it. `kind` is `tail`, the end of the body or of a part of it run as a
;;  * procedure of its own, where a value is returned and a promise returned is
;;  * waited for by whoever receives it; `jump`, a call of the join whose
;;  * identifier is `code`; or `once`, code that the procedure `code` builds
;;  * from the expression giving the value, which may be built once only.
;;  */
(define-record-type <async-k>
  (make-async-k kind code)
  async-k?
  (kind async-k-kind)
  (code async-k-code))

;; /**
;;  * The end of a body, or of a part of it run as a procedure of its own.
;;  * @type {async-k}
;;  */
(define async-tail (make-async-k 'tail #f))

;; /**
;;  * The transformer of `async-lambda`, an explicit-renaming procedure.
;;  * @param {pair} form - `(async-lambda formals body ...)`.
;;  * @param {procedure} rename - Renames an identifier to mean what it means
;;  *   in this library.
;;  * @param {procedure} compare - Whether two identifiers mean the same where
;;  *   the async-lambda is.
;;  * @returns {pair} The expansion.
;;  */
(define (expand-async-lambda form rename compare)

  ;; -- What the expansion refers to, renamed so that it means what it means
  ;;    here, whatever the body binds.
  (define %lambda (rename 'lambda))
  (define %let (rename 'let))
  (define %let-values (rename 'let-values))
  (define %letrec (rename 'letrec))
  (define %if (rename 'if))
  (define %begin (rename 'begin))
  (define %set! (rename 'set!))
  (define %case (rename 'case))
  (define %guard (rename 'guard))
  (define %else (rename 'else))
  (define %apply (rename 'apply))
  (define %values (rename 'values))
  (define %then (rename '%async-then))
  (define %catch (rename '%async-catch))
  (define %resolve (rename 'js-promise-resolve))
  (define %reject (rename 'js-promise-reject))

  ;; -- The forms the expansion knows. A form is taken for one if its head
  ;;    has the keyword's name and means the keyword where the async-lambda
  ;;    is: a keyword imported under another name is not seen.
  (define keywords
    (map (lambda (name) (cons name (rename name)))
         '(await quote quasiquote lambda case-lambda async-lambda delay delay-force
           define define-values define-record-type define-syntax let-syntax letrec-syntax
           begin if when unless cond case and or let let* letrec letrec* let-values
           let*-values do set! guard parameterize else =>)))

  (define (identifier? x)
    (or (symbol? x) (syntax-object? x)))

  ;; The name of the keyword heading a form, or #f.
  (define (keyword-of x)
    (and (pair? x)
         (identifier? (car x))
         (let ((entry (assq (syntax->datum (car x)) keywords)))
           (and entry (compare (car x) (cdr entry)) (car entry)))))

  ;; Whether an identifier is the keyword of a name.
  (define (keyword? x name)
    (and (identifier? x)
         (eq? (syntax->datum x) name)
         (compare x (cdr (assq name keywords)))))

  (define (some? ok? xs)
    (and (pair? xs) (or (ok? (car xs)) (some? ok? (cdr xs)))))

  (define (check ok? x)
    (unless ok? (error "async-lambda: malformed form" x)))

  ;; -- Temporaries: identifiers the expansion binds, which nothing in the
  ;;    body can refer to.
  (define temporaries '())
  (define (fresh prefix)
    (let ((t (rename (string->symbol
                      (string-append prefix "_" (number->string (length temporaries)))))))
      (set! temporaries (cons t temporaries))
      t))
  (define (temporary? x)
    (and (memq x temporaries) #t))

  ;; -- Continuations.
  (define (once build)
    (make-async-k 'once build))

  ;; Code that goes on with k, given an expression for the value.
  (define (continue k e)
    (case (async-k-kind k)
      ((tail) e)
      ((jump) `(,(async-k-code k) ,e))
      (else ((async-k-code k) e))))

  ;; Code that `use` builds with k, made a join first if it builds code.
  (define (shared k use)
    (if (eq? (async-k-kind k) 'once)
        (let ((join (fresh "join")) (v (fresh "v")))
          `(,%let ((,join (,%lambda (,v) ,(continue k v))))
             ,(use (make-async-k 'jump join))))
        (use k)))

  ;; Code that waits for what an expression gives and goes on with k. At the
  ;; end of a body the expression is returned: what receives it waits for it.
  (define (wait-for e k)
    (case (async-k-kind k)
      ((tail) e)
      ((jump) `(,%then ,e ,(async-k-code k)))
      (else (let ((v (fresh "v")))
              `(,%then ,e (,%lambda (,v) ,(continue k v)))))))

  ;; -- What waits. `loops` are the names of the named lets around that are
  ;;    async procedures, a call of which waits.
  (define (waits? x loops)
    (and (pair? x)
         (case (keyword-of x)
           ((await) #t)
           ((quote quasiquote lambda case-lambda async-lambda delay delay-force
             define-record-type define-syntax let-syntax letrec-syntax)
            #f)
           ((define)
            (and (pair? (cdr x)) (not (pair? (cadr x))) (any-waits? (cddr x) loops)))
           ((case)
            (and (pair? (cdr x))
                 (or (waits? (cadr x) loops)
                     (some? (lambda (clause) (and (pair? clause) (any-waits? (cdr clause) loops)))
                            (cddr x)))))
           (else (or (and (identifier? (car x)) (loop-name? (car x) loops))
                     (any-waits? x loops))))))

  (define (any-waits? xs loops)
    (and (pair? xs) (or (waits? (car xs) loops) (any-waits? (cdr xs) loops))))

  (define (loop-name? id loops)
    (some? (lambda (name) (compare id name)) loops))

  ;; An expression whose evaluation can be moved past a wait unnoticed.
  (define (pure? x)
    (or (temporary? x)
        (not (or (pair? x) (identifier? x)))
        (and (memq (keyword-of x) '(quote lambda case-lambda async-lambda)) #t)))

  ;; -- Expressions.
  (define (cps x k loops)
    (if (not (waits? x loops))
        (continue k x)
        (case (keyword-of x)
          ((await)
           (check (and (pair? (cdr x)) (null? (cddr x))) x)
           (cps (cadr x) (once (lambda (v) (wait-for v k))) loops))
          ((begin) (cps-sequence (cdr x) k loops))
          ((if) (cps-if x k loops))
          ((when) (cps `(,%if ,(cadr x) (,%begin ,@(cddr x))) k loops))
          ((unless) (cps `(,%if ,(cadr x) (,%if #f #f) (,%begin ,@(cddr x))) k loops))
          ((cond) (cps (cond->if (cdr x)) k loops))
          ((case) (cps-case x k loops))
          ((and) (cps (and->if (cdr x)) k loops))
          ((or) (cps (or->if (cdr x)) k loops))
          ((let)
           (check (pair? (cdr x)) x)
           (if (identifier? (cadr x))
               (cps-named-let x k loops)
               (cps-let (cadr x) (cddr x) k loops)))
          ((let*) (cps (let*->let (cadr x) (cddr x)) k loops))
          ((letrec letrec*) (cps-letrec x k loops))
          ((let-values) (cps-let-values (cadr x) (cddr x) k loops))
          ((let*-values) (cps (let*-values->let-values (cadr x) (cddr x)) k loops))
          ((do) (cps (do->let x) k loops))
          ((set!)
           (check (and (pair? (cdr x)) (pair? (cddr x))) x)
           (cps (caddr x) (once (lambda (v) (continue k `(,%set! ,(cadr x) ,v)))) loops))
          ((guard) (cps-guard x k loops))
          ((define define-values parameterize)
           (error "async-lambda: an await in this form cannot wait" x))
          (else (cps-call x k loops)))))

  (define (cps-sequence xs k loops)
    (check (pair? xs) xs)
    (cond ((null? (cdr xs)) (cps (car xs) k loops))
          ((waits? (car xs) loops)
           (cps (car xs) (once (lambda (v) (sequence v (cps-sequence (cdr xs) k loops)))) loops))
          (else (sequence (car xs) (cps-sequence (cdr xs) k loops)))))

  (define (sequence first rest)
    (if (temporary? first) rest `(,%begin ,first ,rest)))

  (define (cps-if x k loops)
    (check (and (list? x) (<= 3 (length x) 4)) x)
    (let ((test (cadr x))
          (consequent (caddr x))
          (alternative (if (pair? (cdddr x)) (cadddr x) `(,%if #f #f))))
      (cps test
           (once (lambda (t)
                   (if (or (waits? consequent loops) (waits? alternative loops))
                       (shared k (lambda (k)
                                   `(,%if ,t ,(cps consequent k loops) ,(cps alternative k loops))))
                       (continue k `(,%if ,t ,consequent ,alternative)))))
           loops)))

  ;; Code that evaluates expressions, waiting where they wait, and goes on
  ;; with `use` given an expression for each value. The waits are made left
  ;; to right, and an expression before one that waits is evaluated before
  ;; the wait, its value held in a temporary, unless evaluating it later could
  ;; not be told apart.
  (define (cps-values xs loops use)
    (let next ((xs xs) (done '()))
      (cond ((not (any-waits? xs loops)) (use (append (reverse done) xs)))
            ((waits? (car xs) loops)
             (cps (car xs)
                  (once (lambda (v)
                          (if (or (pure? v) (not (any-waits? (cdr xs) loops)))
                              (next (cdr xs) (cons v done))
                              (hold v (lambda (t) (next (cdr xs) (cons t done)))))))
                  loops))
            ((pure? (car xs)) (next (cdr xs) (cons (car xs) done)))
            (else (hold (car xs) (lambda (t) (next (cdr xs) (cons t done))))))))

  (define (hold e use)
    (let ((t (fresh "t")))
      `(,%let ((,t ,e)) ,(use t))))

  ;; A call. An operator that is an identifier is read after the operands, as
  ;; Scheme's unspecified order allows, so that a call of `car` or `+` is
  ;; still one the compiler knows. A call of a named let that waits, other
  ;; than as the result, waits for it.
  (define (cps-call x k loops)
    (define (call operator operands)
      (let ((call `(,operator ,@operands)))
        (if (and (not (eq? (async-k-kind k) 'tail))
                 (identifier? operator)
                 (loop-name? operator loops))
            (wait-for call k)
            (continue k call))))
    (check (list? x) x)
    (if (identifier? (car x))
        (cps-values (cdr x) loops (lambda (operands) (call (car x) operands)))
        (cps-values x loops (lambda (parts) (call (car parts) (cdr parts))))))

  ;; -- Bodies: definitions, then expressions.
  (define (cps-body body k loops)
    (if (not (any-waits? body loops))
        (continue k (if (and (null? (cdr body)) (not (definition? (car body))))
                        (car body)
                        `(,%let () ,@body)))
        (let-values (((definitions expressions) (split-body body)))
          (check (pair? expressions) body)
          (cond ((null? definitions) (cps-sequence expressions k loops))
                ((not (any-waits? definitions loops))
                 (shared k (lambda (k)
                             `(,%let () ,@definitions ,(cps-sequence expressions k loops)))))
                (else (shared k (lambda (k) (cps-defining definitions expressions k loops))))))))

  (define (definition? x)
    (and (memq (keyword-of x) '(define define-values define-record-type define-syntax)) #t))

  ;; A body's definitions and its expressions, a `begin` in it spliced.
  (define (split-body body)
    (let next ((forms (splice-begins body)) (definitions '()))
      (if (and (pair? forms) (definition? (car forms)))
          (next (cdr forms) (cons (car forms) definitions))
          (values (reverse definitions) forms))))

  (define (splice-begins forms)
    (cond ((null? forms) '())
          ((eq? (keyword-of (car forms)) 'begin)
           (append (splice-begins (cdar forms)) (splice-begins (cdr forms))))
          (else (cons (car forms) (splice-begins (cdr forms))))))

  ;; Definitions some of which wait: the variables are bound first, as a
  ;; body's definitions are, and assigned in order, each where it was defined.
  ;; Record types and macros are defined as they were; `define-values` cannot
  ;; be among them.
  (define (cps-defining definitions expressions k loops)
    (let next ((ds definitions) (variables '()) (others '()))
      (cond ((pair? ds)
             (case (keyword-of (car ds))
               ((define) (check (pair? (cdar ds)) (car ds))
                         (next (cdr ds) (cons (car ds) variables) others))
               ((define-values)
                (error "async-lambda: define-values cannot be among definitions that wait" (car ds)))
               (else (next (cdr ds) variables (cons (car ds) others)))))
            (else
             (let ((variables (reverse variables)))
               `(,%let ,(map (lambda (d) `(,(defined-name d) (,%if #f #f))) variables)
                  ,@(reverse others)
                  ,(cps-sequence (append (map definition->assignment variables) expressions)
                                 k loops)))))))

  (define (defined-name definition)
    (let ((target (cadr definition)))
      (if (pair? target) (car target) target)))

  (define (definition->assignment definition)
    (let ((target (cadr definition)))
      (cond ((pair? target) `(,%set! ,(car target) (,%lambda ,(cdr target) ,@(cddr definition))))
            ((pair? (cddr definition)) `(,%set! ,target ,(caddr definition)))
            (else `(,%set! ,target (,%if #f #f))))))

  ;; -- Binding forms.
  (define (cps-let bindings body k loops)
    (check (list? bindings) bindings)
    (let ((names (map car bindings)))
      (cps-values (map cadr bindings) loops
        (lambda (inits)
          (let ((bindings (map list names inits)))
            (cond ((not (any-waits? body loops)) (continue k `(,%let ,bindings ,@body)))
                  ((every-temporary? names) `(,%let ,bindings ,(cps-body body k loops)))
                  (else (shared k (lambda (k) `(,%let ,bindings ,(cps-body body k loops)))))))))))

  (define (every-temporary? names)
    (not (some? (lambda (name) (not (temporary? name))) names)))

  (define (cps-named-let x k loops)
    (check (and (pair? (cddr x)) (list? (caddr x))) x)
    (let* ((name (cadr x))
           (bindings (caddr x))
           (body (cdddr x))
           (outer (remove-name name loops)))
      (cps-values (map cadr bindings) loops
        (lambda (inits)
          (if (any-waits? body outer)
              (wait-for `((,%letrec ((,name (,%lambda ,(map car bindings)
                                              ,(cps-body body async-tail (cons name outer)))))
                            ,name)
                          ,@inits)
                        k)
              (continue k `(,%let ,name ,(map list (map car bindings) inits) ,@body)))))))

  (define (remove-name name loops)
    (cond ((null? loops) '())
          ((compare name (car loops)) (remove-name name (cdr loops)))
          (else (cons (car loops) (remove-name name (cdr loops))))))

  ;; A letrec whose inits wait is a let of its variables, assigned in order.
  (define (cps-letrec x k loops)
    (check (and (pair? (cdr x)) (list? (cadr x))) x)
    (let ((bindings (cadr x)) (body (cddr x)))
      (shared k
        (lambda (k)
          (if (any-waits? (map cadr bindings) loops)
              `(,%let ,(map (lambda (b) `(,(car b) (,%if #f #f))) bindings)
                 ,(cps-sequence (append (map (lambda (b) `(,%set! ,(car b) ,(cadr b))) bindings)
                                        (list `(,%let () ,@body)))
                                k loops))
              `(,(car x) ,bindings ,(cps-body body k loops)))))))

  ;; let-values, its inits evaluated as `cps-values` evaluates expressions,
  ;; an init held before a later one waits held with all its values.
  (define (cps-let-values bindings body k loops)
    (check (list? bindings) bindings)
    (let next ((bs bindings) (done '()))
      (cond ((not (any-waits? (map cadr bs) loops))
             (let ((bindings (append (reverse done) bs)))
               (if (any-waits? body loops)
                   (shared k (lambda (k) `(,%let-values ,bindings ,(cps-body body k loops))))
                   (continue k `(,%let-values ,bindings ,@body)))))
            ((waits? (cadar bs) loops)
             (cps (cadar bs)
                  (once (lambda (v)
                          (if (or (pure? v) (not (any-waits? (map cadr (cdr bs)) loops)))
                              (next (cdr bs) (cons (list (caar bs) v) done))
                              (hold-values (caar bs) v
                                           (lambda (e) (next (cdr bs) (cons (list (caar bs) e) done)))))))
                  loops))
            (else (hold-values (caar bs) (cadar bs)
                               (lambda (e) (next (cdr bs) (cons (list (caar bs) e) done))))))))

  (define (hold-values formals e use)
    (let ((held (formals-temporaries formals)))
      `(,%let-values ((,held ,e)) ,(use (temporaries->values held)))))

  (define (formals-temporaries formals)
    (cond ((pair? formals) (cons (fresh "t") (formals-temporaries (cdr formals))))
          ((null? formals) '())
          (else (fresh "t"))))

  (define (temporaries->values ts)
    (let next ((ts ts) (fixed '()))
      (cond ((pair? ts) (next (cdr ts) (cons (car ts) fixed)))
            ((null? ts) `(,%values ,@(reverse fixed)))
            (else `(,%apply ,%values ,@(reverse fixed) ,ts)))))

  (define (cps-case x k loops)
    (check (and (list? x) (pair? (cdr x))) x)
    (let ((clauses (cddr x)))
      (cps (cadr x)
           (once (lambda (key)
                   (if (some? (lambda (clause) (any-waits? (cdr clause) loops)) clauses)
                       (let ((dispatch
                              (lambda (key)
                                (shared k (lambda (k)
                                            `(,%case ,key
                                               ,@(map (lambda (clause) (case-clause clause key k loops))
                                                      clauses)))))))
                         (if (identifier? key) (dispatch key) (hold key dispatch)))
                       (continue k `(,%case ,key ,@clauses)))))
           loops)))

  (define (case-clause clause key k loops)
    (let ((body (cdr clause)))
      (if (and (pair? body) (keyword? (car body) '=>))
          `(,(car clause) ,(cps `(,(cadr body) ,key) k loops))
          `(,(car clause) ,(cps-sequence body k loops)))))

  ;; A guard whose body or clauses wait. Its body is run as an async part of
  ;; its own, whose promise a raise before its first wait rejects too; its
  ;; clauses are run once that promise is rejected, and what none of them
  ;; takes rejects the guard's promise again, which is waited for.
  (define (cps-guard x k loops)
    (check (and (list? x) (pair? (cdr x)) (pair? (cadr x)) (pair? (cddr x))) x)
    (let* ((variable (car (cadr x)))
           (clauses (cdr (cadr x)))
           (e (fresh "e")))
      (wait-for
       `(,%catch (,%guard (,e (#t (,%reject ,e)))
                   (,%resolve ,(cps-body (cddr x) async-tail loops)))
                 (,%lambda (,variable)
                   ,(cps (cond->if (if (some? (lambda (clause) (keyword? (car clause) 'else)) clauses)
                                       clauses
                                       (append clauses `((,%else (,%reject ,variable))))))
                         async-tail loops)))
       k)))

  ;; -- Forms rewritten into the ones above, in the same renamed keywords.
  (define (cond->if clauses)
    (if (null? clauses)
        `(,%if #f #f)
        (let ((clause (car clauses)) (rest (cdr clauses)))
          (check (pair? clause) clause)
          (cond ((keyword? (car clause) 'else) `(,%begin ,@(cdr clause)))
                ((null? (cdr clause))
                 (let ((t (fresh "t")))
                   `(,%let ((,t ,(car clause))) (,%if ,t ,t ,(cond->if rest)))))
                ((keyword? (cadr clause) '=>)
                 (let ((t (fresh "t")))
                   `(,%let ((,t ,(car clause))) (,%if ,t (,(caddr clause) ,t) ,(cond->if rest)))))
                (else `(,%if ,(car clause) (,%begin ,@(cdr clause)) ,(cond->if rest)))))))

  (define (and->if xs)
    (cond ((null? xs) #t)
          ((null? (cdr xs)) (car xs))
          (else `(,%if ,(car xs) ,(and->if (cdr xs)) #f))))

  (define (or->if xs)
    (cond ((null? xs) #f)
          ((null? (cdr xs)) (car xs))
          (else (let ((t (fresh "t")))
                  `(,%let ((,t ,(car xs))) (,%if ,t ,t ,(or->if (cdr xs))))))))

  (define (let*->let bindings body)
    (if (or (null? bindings) (null? (cdr bindings)))
        `(,%let ,bindings ,@body)
        `(,%let (,(car bindings)) ,(let*->let (cdr bindings) body))))

  (define (let*-values->let-values bindings body)
    (if (or (null? bindings) (null? (cdr bindings)))
        `(,%let-values ,bindings ,@body)
        `(,%let-values (,(car bindings)) ,(let*-values->let-values (cdr bindings) body))))

  (define (do->let x)
    (check (and (list? x) (>= (length x) 3) (list? (cadr x)) (pair? (caddr x))) x)
    (let ((specs (cadr x)) (exit (caddr x)) (commands (cdddr x)) (loop (fresh "loop")))
      `(,%let ,loop ,(map (lambda (spec) (list (car spec) (cadr spec))) specs)
         (,%if ,(car exit)
               ,(if (null? (cdr exit)) `(,%if #f #f) `(,%begin ,@(cdr exit)))
               (,%begin ,@commands
                        (,loop ,@(map (lambda (spec) (if (pair? (cddr spec)) (caddr spec) (car spec)))
                                      specs)))))))

  ;; -- The async-lambda.
  (check (and (pair? (cdr form)) (pair? (cddr form)) (list? (cddr form))) form)
  (let ((e (fresh "e")))
    `(,%lambda ,(cadr form)
       (,%guard (,e (#t (,%reject ,e)))
         (,%resolve ,(cps-body (cddr form) async-tail '()))))))

;; /**
;;  * A procedure that returns a promise of its body's value, and whose body
;;  * can wait for promises with `await`.
;;  *
;;  * @syntax (async-lambda formals body ...)
;;  * @returns {procedure} A procedure that returns a promise.
;;  */
(define-syntax async-lambda (er-macro-transformer expand-async-lambda))

;; /**
;;  * Waits for a promise: in the body of an async-lambda, `(await e)` is the
;;  * value the promise `e` gives fulfils with, or, if `e` is not a promise,
;;  * `e` itself. The expansion of `async-lambda` takes it apart; anywhere
;;  * else it is a syntax error.
;;  *
;;  * @syntax (await e)
;;  */
(define-syntax await
  (syntax-rules ()
    ((_ . arguments)
     (syntax-error "await: not where an async-lambda can wait -- inside a lambda, a quasiquote or parameterize, or outside an async-lambda"))))

;; ============================================================================
;; Promise Composition Utilities
;; ============================================================================

;; /**
;;  * js-promise-map - Apply a function to the resolved value of a promise.
;;  * @param {procedure} f - Function to apply
;;  * @param {promise} p - Promise to map over
;;  * @returns {promise} A new promise with the mapped value
;;  */
(define (js-promise-map f p)
  (js-promise-then p f))

;; /**
;;  * js-promise-chain - Chain multiple promise-returning functions.
;;  * @param {promise} p - Initial promise
;;  * @param {procedure...} fs - Functions to chain (each takes a value, returns a promise)
;;  * @returns {promise} Final promise in the chain
;;  */
(define (js-promise-chain p . fs)
  (if (null? fs)
      p
      (apply js-promise-chain 
             (js-promise-then p (car fs))
             (cdr fs))))


