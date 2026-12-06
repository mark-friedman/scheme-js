;; Core Macros
;; Fundamental macros for bootstrapping

;; /**
;;  * Logical AND macro.
;;  * Short-circuits evaluation: returns #f immediately if any expression evaluates to #f.
;;  * Returns the value of the last expression if all are true.
;;  *
;;  * @param {boolean} ...test - Expressions to evaluate.
;;  * @returns {boolean|*} #f if any test is false, otherwise the value of the last test.
;;  */
(define-syntax and
  (syntax-rules ()
    ((and) #t)
    ((and test) test)
    ((and test1 test2 ...)
     (if test1 (and test2 ...) #f))))

;; /**
;;  * Logical OR macro.
;;  * Short-circuits evaluation: returns the first true value, or #f if all are false.
;;  *
;;  * @param {boolean} ...test - Expressions to evaluate.
;;  * @returns {boolean|*} First true value, or #f.
;;  */
(define-syntax or
  (syntax-rules ()
    ((or) #f)
    ((or test) test)
    ((or test1 test2 ...)
     (let ((x test1))
       (if x x (or test2 ...))))))

;; /**
;;  * Sequential binding macro.
;;  * Binds variables sequentially, allowing later bindings to refer to earlier ones.
;;  *
;;  * @param {list} bindings - List of ((variable init) ...) bindings.
;;  * @param {...expression} body - Body to evaluate.
;;  */
(define-syntax let*
  (syntax-rules ()
    ((let* () body1 body2 ...)
     (let () body1 body2 ...))
    ((let* ((name1 val1) (name2 val2) ...) body1 body2 ...)
     (let ((name1 val1))
       (let* ((name2 val2) ...)
         body1 body2 ...)))))

;; /**
;;  * Binds variables to values within a scope.
;;  * Supports both standard let (parallel binding) and named let (for recursion).
;;  *
;;  * @param {symbol|list} tag_or_bindings - Either a name for the loop (named let) or the list of bindings.
;;  * @param {list} [bindings] - List of ((name val) ...) bindings (if named let).
;;  * @param {...*} body - Body expressions to evaluate.
;;  * @returns {*} Result of the last expression in the body.
;;  */
;; `let` and `letrec` are CORE FORMS, expanded by the expander itself
;; (`src/core/scheme/expander.scm`), not macros.
;;
;; They used to be defined here, `letrec` by a list-based method -- Oleg
;; Kiselyov's `letrec^^`, posted in May 2001 in a comp.lang.scheme thread Al
;; Petrofsky started, and long credited here to Petrofsky:
;;
;;   (let ((var 'undefined) ...)
;;     (let ((temp (list init ...)))
;;       (begin (set! var (car temp)) (set! temp (cdr temp))) ...
;;       (let () . body)))
;;
;; That is a fine *portability* technique -- it gets R7RS `letrec` semantics
;; using only `let`, `set!` and list operations -- but it is the wrong thing
;; inside an implementation. Routing each lambda through `(list ...)` and
;; `(car temp)` means nothing can tell that a loop variable holds the lambda
;; beside it, so the compiler declined every named `let`, every `do` loop and
;; every group of mutually recursive internal definitions.
;;
;; Every serious Scheme keeps `letrec` in its core language for exactly this
;; reason -- Chez, Racket and Guile all do -- and analyzes it to recover the
;; unassigned-lambda bindings a compiler can call directly (Waddell, Sarkar and
;; Dybvig, "Fixing Letrec", 2005; Guile's `<fix>` node).
;;
;; The rule this leaves behind: a macro may expand into core forms, but it must
;; not encode binding structure in runtime data. `cond` to `if` is fine, `let`
;; to a lambda application is fine, `case` to `memv` is fine. This was not.

;; /**
;;  * Sequential recursive binding construct.
;;  * Like letrec but guarantees left-to-right evaluation of inits.
;;  *
;;  * A body's internal definitions mean `letrec*` (R7RS 5.3.2), so it is one:
;;  * each variable bound across all the inits and the body, each init
;;  * evaluated and assigned in turn, the body a body of its own. The compiler
;;  * binds the definitions whose values are lambdas, never assigned, as
;;  * `letrec` groups (`arranged-body` in src/compiler/ir.scm), which assigning
;;  * every variable with `set!` would hide from it.
;;  *
;;  * @param {list} bindings - List of ((var init) ...) bindings.
;;  * @param {...*} body - Body expressions to evaluate.
;;  * @returns {*} Result of the last expression in the body.
;;  */
(define-syntax letrec*
  (syntax-rules ()
    ((letrec* ((var init) ...) body ...)
     (let ()
       (define var init) ...
       (let () body ...)))))

;; /**
;;  * Conditional expression.
;;  * Evaluates clauses sequentially until one's test evaluates to true.
;;  *
;;  * @param {...list} clauses - List of (test expression...) clauses.
;;  * @returns {*} Result of the evaluated clause, or undefined if no else clause matches.
;;  */
(define-syntax cond
  (syntax-rules (else =>)
    ((cond (else result1 result2 ...))
     (begin result1 result2 ...))
    ((cond (test => result))
     (let ((temp test))
       (if temp (result temp))))
    ((cond (test => result) clause1 clause2 ...)
     (let ((temp test))
       (if temp
           (result temp)
           (cond clause1 clause2 ...))))
    ((cond (test)) test)
    ((cond (test) clause1 clause2 ...)
     (let ((temp test))
       (if temp
           temp
           (cond clause1 clause2 ...))))
    ((cond (test result1 result2 ...))
     (if test (begin result1 result2 ...)))
    ((cond (test result1 result2 ...) clause1 clause2 ...)
     (if test
         (begin result1 result2 ...)
         (cond clause1 clause2 ...)))))

;; /**
;;  * syntax-error (R7RS 4.3.3): an error, raised when the form is expanded
;;  * rather than when it is run, so that a macro's template can report a
;;  * misuse of the macro wherever the misuse is, in code that runs or not.
;;  *
;;  * A procedural macro, since a `syntax-rules` macro cannot act as it is
;;  * expanded, only produce a form; its transformer raises a syntax error,
;;  * which reaches whoever analyzed the use as it was raised.
;;  *
;;  * @param {string} message - What is wrong.
;;  * @param {...*} irritants - The forms it is wrong about.
;;  */
(define-macro (syntax-error message . irritants)
  (apply %raise-syntax-error message irritants))

;; /**
;;  * The forms of files, read in order, for `include` and `include-ci`. A
;;  * file is found by the file resolver the libraries are found by -- the
;;  * CLI's looks in the current directory first -- rather than beside the
;;  * file the form is in, which R7RS encourages but which a transformer,
;;  * given only the form's operands, cannot know. As a library's files are,
;;  * a file is read with dot notation off unless it turns it on.
;;  * @param {string} keyword - The form's name, for the error of a file that
;;  *   cannot be read.
;;  * @param {list} files - The files.
;;  * @param {boolean} fold-case? - Whether to read folding case, as
;;  *   `#!fold-case` does.
;;  * @returns {list}
;;  */
(define (included-forms keyword files fold-case?)
  (if (null? files)
      '()
      (let ((source (%include-source (car files))))
        (if (not source) (%raise-syntax-error (string-append keyword ": cannot read " (car files))))
        (append (%read-forms source (car files) fold-case?)
                (included-forms keyword (cdr files) fold-case?)))))

;; /**
;;  * include (R7RS 4.1.7): the forms of files, read and put where the form
;;  * is, as a `begin` of them, in order (`included-forms`).
;;  * @param {...string} files - The files.
;;  */
(define-macro (include . files)
  (cons 'begin (included-forms "include" files #f)))

;; /**
;;  * include-ci (R7RS 4.1.7): as `include`, but read folding case, as
;;  * `#!fold-case` does.
;;  * @param {...string} files - The files.
;;  */
(define-macro (include-ci . files)
  (cons 'begin (included-forms "include-ci" files #t)))

;; /**
;;  * Internal helper for defining record fields.
;;  * Defines accessors and modifiers for a specific field of a record type.
;;  *
;;  * @param {symbol} type - The record type name.
;;  * @param {symbol} field-tag - The field name.
;;  * @param {symbol} accessor - The name of the accessor function.
;;  * @param {symbol} [modifier] - The name of the modifier function (optional).
;;  */
(define-syntax define-record-field
  (syntax-rules ()
    ((define-record-field type field-tag accessor)
     (define accessor (record-accessor type 'field-tag)))
    ((define-record-field type field-tag accessor modifier)
     (begin
       (define accessor (record-accessor type 'field-tag))
       (define modifier (record-modifier type 'field-tag))))))

;; /**
;;  * Defines a new record type.
;;  * Creates a constructor, a type predicate, and accessors/modifiers for fields.
;;  *
;;  * @param {symbol} type - The name of the new record type.
;;  * @param {list} constructor - (constructor tag ...) specification. The
;;  *   constructor takes one argument per tag, in that order, and initialises
;;  *   the named fields; fields it does not name are left unspecified.
;;  * @param {symbol} predicate - Name for the type predicate (e.g. my-type?).
;;  * @param {...list} fields - Field specifications (tag accessor [modifier]).
;;  */
(define-syntax define-record-type
  (syntax-rules ()
    ((define-record-type type
       (constructor constructor-tag ...)
       predicate
       (field-tag accessor . more) ...)
     (begin
       (define type (make-record-type 'type '(field-tag ...)))
       (define constructor
         (record-constructor type '(constructor-tag ...) 'constructor))
       (define predicate (record-predicate type))
       (define-record-field type field-tag accessor . more) ...))))

;; /**
;;  * Internal helper for defining class fields.
;;  */
(define-syntax define-class-field
  (syntax-rules ()
    ((define-class-field type field-tag accessor)
     (define accessor (record-accessor type 'field-tag)))
    ((define-class-field type field-tag accessor modifier)
     (begin
       (define accessor (record-accessor type 'field-tag))
       (define modifier (record-modifier type 'field-tag))))))

;; /**
;;  * Internal helper for defining class methods.
;;  */
(define-syntax define-class-method
  (syntax-rules ()
    ;; The parent is not needed: a super call looks above the class itself.
    ((define-class-method type parent (name (param ...) body ...))
     (define-class-method type (name (param ...) body ...)))
    ;; The method is made where the keyword `%class-home` names its class:
    ;; a super call in its body, `(super.m x)`, is resolved from the class
    ;; whose method it is written in, as JavaScript's `super` is, and the
    ;; expander finds the class by this keyword, by name, as it finds any
    ;; local macro (`expand-application` in expander.scm). A keyword and not
    ;; a variable bound to the class: a constructor body is made before its
    ;; class exists, as an argument of `make-class-with-init`, so the keyword
    ;; expands into the class's name, read when the super call runs, as any
    ;; other reference to the class in the body is.
    ((define-class-method type (name (param ...) body ...))
     (class-method-set! type 'name
                        (let-syntax ((%class-home (syntax-rules () ((_) type))))
                          (lambda (param ...) body ...))))))

;; /**
;;  * Defines a new JS-compatible class.
;;  * Creates a constructor, a type predicate, accessors/modifiers for fields,
;;  * and methods on the class prototype.
;;  *
;;  * Syntax:
;;  * (define-class type [parent]
;;  *   constructor-name
;;  *   predicate
;;  *   (fields (field-tag accessor [modifier]) ...)
;;  *   [(constructor (params ...) body ...)]
;;  *   (methods (method-name (params ...) body ...) ...))
;;  *
;;  * If constructor clause is omitted:
;;  *   - Without parent: fields become constructor params, sets them automatically
;;  *   - With parent: passes all field params to super, then sets own fields
;;  *
;;  * If constructor clause is present:
;;  *   - With parent: a first body form `(super arg ...)` gives the parent's
;;  *     constructor arguments, computed from the parameters before the
;;  *     instance exists; without it, the parent's constructor gets all of
;;  *     the constructor's arguments
;;  *   - The rest of the body runs with `this` the new instance, to
;;  *     initialize fields and perform other setup
;;  *
;;  * In a method or the rest of a constructor body, `(super.m arg ...)`
;;  * calls the method `m` found above the class the call is written in --
;;  * from the prototype its prototype inherits from, as JavaScript's
;;  * `super.m(...)` does -- with `this` as its receiver, whichever subclass
;;  * the instance belongs to.
;;  *
;;  * constructor-name is bound to the class itself, which is also a
;;  * JavaScript constructor. Called from Scheme it receives Scheme values
;;  * unconverted; JavaScript must construct it with `new`, and then its
;;  * integer arguments read as exact in Scheme. Called from JavaScript
;;  * without `new`, it is taken for a Scheme caller.
;;  */
(define-syntax define-class
  (syntax-rules (fields methods constructor super)
    ;; Form with parent + constructor with ONLY (super ...) - no init body
    ((define-class type parent
       constructor-name
       predicate
       (fields (field-tag-spec accessor . more) ...)
       (constructor (param ...) (super super-arg ...))
       (methods (method-name method-params . method-body) ...))
     (begin
       (define type (make-class-with-init 'type parent '(field-tag-spec ...) '(param ...)
                      (lambda (param ...) (vector super-arg ...))  ;; superArgsFn
                      #f))                                         ;; no initFn
       (define constructor-name type)
       (define predicate (record-predicate type))
       (define-class-field type field-tag-spec accessor . more) ...
       (define-class-method type parent (method-name method-params . method-body)) ...))

    ;; Form with parent + constructor with (super ...) AND body. The body, as
    ;; a method's is, is made where `%class-home` names the class, for the
    ;; super calls in it (`define-class-method`).
    ((define-class type parent
       constructor-name
       predicate
       (fields (field-tag-spec accessor . more) ...)
       (constructor (param ...) (super super-arg ...) body0 body ...)
       (methods (method-name method-params . method-body) ...))
     (begin
       (define type (make-class-with-init 'type parent '(field-tag-spec ...) '(param ...)
                      (lambda (param ...) (vector super-arg ...))  ;; superArgsFn
                      (let-syntax ((%class-home (syntax-rules () ((_) type))))  ;; initFn
                        (lambda (param ...) body0 body ...))))
       (define constructor-name type)
       (define predicate (record-predicate type))
       (define-class-field type field-tag-spec accessor . more) ...
       (define-class-method type parent (method-name method-params . method-body)) ...))

    ;; Form with parent + constructor WITHOUT (super ...) - pass all args to super
    ((define-class type parent
       constructor-name
       predicate
       (fields (field-tag-spec accessor . more) ...)
       (constructor (param ...) body ...)
       (methods (method-name method-params . method-body) ...))
     (begin
       (define type (make-class-with-init 'type parent '(field-tag-spec ...) '(param ...)
                      #f                                  ;; superArgsFn = null, use all args
                      (let-syntax ((%class-home (syntax-rules () ((_) type))))  ;; initFn
                        (lambda (param ...) body ...))))
       (define constructor-name type)
       (define predicate (record-predicate type))
       (define-class-field type field-tag-spec accessor . more) ...
       (define-class-method type parent (method-name method-params . method-body)) ...))

    ;; Form without parent + custom constructor clause
    ((define-class type
       constructor-name
       predicate
       (fields (field-tag-spec accessor . more) ...)
       (constructor (param ...) body ...)
       (methods (method-name method-params . method-body) ...))
     (begin
       (define type (make-class-with-init 'type #f '(field-tag-spec ...) '(param ...)
                      #f                                  ;; no super for no-parent
                      (let-syntax ((%class-home (syntax-rules () ((_) type))))  ;; initFn
                        (lambda (param ...) body ...))))
       (define constructor-name type)
       (define predicate (record-predicate type))
       (define-class-field type field-tag-spec accessor . more) ...
       (define-class-method type (method-name method-params . method-body)) ...))

    ;; Form with parent, no constructor clause (default behavior)
    ((define-class type parent
       constructor-name
       predicate
       (fields (field-tag-spec accessor . more) ...)
       (methods (method-name method-params . method-body) ...))
     (begin
       (define type (make-class 'type parent '(field-tag-spec ...) '(field-tag-spec ...)))
       (define constructor-name type)
       (define predicate (record-predicate type))
       (define-class-field type field-tag-spec accessor . more) ...
       (define-class-method type parent (method-name method-params . method-body)) ...))

    ;; Form without parent, no constructor clause (default behavior)
    ((define-class type
       constructor-name
       predicate
       (fields (field-tag-spec accessor . more) ...)
       (methods (method-name method-params . method-body) ...))
     (begin
       (define type (make-class 'type #f '(field-tag-spec ...) '(field-tag-spec ...)))
       (define constructor-name type)
       (define predicate (record-predicate type))
       (define-class-field type field-tag-spec accessor . more) ...
       (define-class-method type (method-name method-params . method-body)) ...))))

