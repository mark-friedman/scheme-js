;; Standard Control Macros
;; (when, unless, do, case, guard, let-values, let*-values, define-values)
;; Note: `or` and `let*` are defined in macros.scm

;; /**
;;  * One-armed conditional.
;;  * Evaluates body if test is true.
;;  *
;;  * @param {expression} test - Conditional test.
;;  * @param {...expression} body - Expressions to evaluate if test is true.
;;  */
(define-syntax when
  (syntax-rules ()
    ((when test result1 result2 ...)
     (if test
         (begin result1 result2 ...)))))

;; /**
;;  * One-armed conditional (negated).
;;  * Evaluates body if test is false.
;;  *
;;  * @param {expression} test - Conditional test.
;;  * @param {...expression} body - Expressions to evaluate if test is false.
;;  */
(define-syntax unless
  (syntax-rules ()
    ((unless test result1 result2 ...)
     (if test
         #f ;; unspecified
         (begin result1 result2 ...)))))

;; /**
;;  * Iteration construct.
;;  *
;;  * @param {list} ((var init [step]) ...) - Variable bindings.
;;  * @param {list} (test expression ...) - Termination condition and return value.
;;  * @param {...expression} commands - Body expressions.
;;  */

(define-syntax do
  (syntax-rules ()
    ;; Normalizer: (var init step) -> keep as is
    ((do "normalize" ((var init step) . rest) (done ...) clause . body)
     (do "normalize" rest (done ... (var init step)) clause . body))
    
    ;; Normalizer: (var init) -> add var as step
    ((do "normalize" ((var init) . rest) (done ...) clause . body)
     (do "normalize" rest (done ... (var init var)) clause . body))

    ;; Base case: all normalized, generate loop
    ((do "normalize" () ((var init step) ...) (test expr ...) . body)
     (letrec
       ((loop
         (lambda (var ...)
           (if test
               (begin
                 (if #f #f)
                 expr ...)
               (begin
                 (begin . body)
                 (loop step ...))))))
       (loop init ...)))

    ;; Entry point: start normalizing bindings
    ((do ((var init . step) ...) (test . exprs) . commands)
     (do "normalize" ((var init . step) ...) () (test . exprs) . commands))))

;; =============================================================================
;; Multiple Value Binding Forms
;; =============================================================================

;; /**
;;  * Let-values binding form.
;;  * Binds each clause's formals to the values its producer returns. Every
;;  * producer is evaluated where the `let-values` is, seeing none of its
;;  * bindings: as R7RS 7.3 expands it, each clause's values are bound to
;;  * temporaries, and the formals to the temporaries once every producer has
;;  * run. One clause needs no temporaries.
;;  *
;;  * @param {list} ((formals producer) ...) - Binding clauses.
;;  * @param {...expression} body - Body expressions.
;;  */
(define-syntax let-values
  (syntax-rules ()
    ((let-values () body ...)
     (let () body ...))
    ((let-values ((formals producer)) body ...)
     (call-with-values
       (lambda () producer)
       (lambda formals body ...)))
    ((let-values (clause ...) body ...)
     (let-values "bind" (clause ...) () (body ...)))
    ;; Every producer has run: the formals are bound to the temporaries.
    ((let-values "bind" () temps (body ...))
     (let temps body ...))
    ((let-values "bind" ((formals producer) clause ...) temps body)
     (let-values "temps" formals producer () (clause ...) temps body))
    ;; A temporary for each of a clause's formals, then its producer called.
    ((let-values "temps" () producer args clauses temps body)
     (call-with-values
       (lambda () producer)
       (lambda args (let-values "bind" clauses temps body))))
    ((let-values "temps" (formal . formals) producer (arg ...) clauses (temp ...) body)
     (let-values "temps" formals producer (arg ... x) clauses (temp ... (formal x)) body))
    ((let-values "temps" rest producer (arg ...) clauses (temp ...) body)
     (call-with-values
       (lambda () producer)
       (lambda (arg ... . x) (let-values "bind" clauses (temp ... (rest x)) body))))))

;; /**
;;  * Sequential let-values binding form.
;;  * Like let-values but each clause sees the bindings of previous clauses.
;;  *
;;  * @param {list} ((formals producer) ...) - Binding clauses.
;;  * @param {...expression} body - Body expressions.
;;  */
(define-syntax let*-values
  (syntax-rules ()
    ;; Empty bindings
    ((let*-values () body ...)
     (let () body ...))
    ;; One or more bindings - expand sequentially
    ((let*-values ((formals producer) rest ...) body ...)
     (call-with-values
       (lambda () producer)
       (lambda formals (let*-values (rest ...) body ...))))))

;; /**
;;  * Define multiple variables from multiple values.
;;  * Uses a recursive pattern to support any number of variables.
;;  * Supports: (define-values () expr), (define-values (a b c ...) expr),
;;  * (define-values (a b . rest) expr), (define-values name expr).
;;  * The values are taken as a list by a lambda written in place rather than
;;  * by `list`, so that compiled code makes the list without making either
;;  * lambda (`lower-values-in-place` in src/compiler/ir.scm).
;;  *
;;  * @param {list|symbol} formals - Variable(s) to define.
;;  * @param {expression} expr - Expression producing multiple values.
;;  */
(define-syntax define-values
  (syntax-rules ()
    ;; Empty formals - just evaluate for side effects
    ((define-values () expr)
     (call-with-values (lambda () expr) (lambda () (if #f #f))))

    ;; Single variable in parens - direct assignment
    ((define-values (var) expr)
     (define var (call-with-values (lambda () expr) (lambda (x) x))))

    ;; Multiple variables without rest - use recursive helper
    ;; First capture all values as a list, then extract each one
    ((define-values (var0 var1 ...) expr)
     (begin
       (define temp-vals (call-with-values (lambda () expr) (lambda vals vals)))
       (define-values "extract" (var0 var1 ...) temp-vals)))

    ;; Rest variable pattern: (a b . rest)
    ((define-values (var0 var1 ... . rest) expr)
     (begin
       (define temp-vals (call-with-values (lambda () expr) (lambda vals vals)))
       (define-values "extract-rest" (var0 var1 ...) rest temp-vals)))

    ;; Single variable without parens (gets all values as list)
    ;; NOTE: This pattern must be LAST as bare `var` matches any expression
    ((define-values var expr)
     (define var (call-with-values (lambda () expr) (lambda vals vals))))

    ;; Recursive extraction helper - base case
    ((define-values "extract" (var) temp-vals)
     (define var (car temp-vals)))

    ;; Recursive extraction helper - multiple remaining
    ((define-values "extract" (var0 var1 ...) temp-vals)
     (begin
       (define var0 (car temp-vals))
       (define-values "extract" (var1 ...) (cdr temp-vals))))

    ;; Rest extraction helper - base case (no more regular vars)
    ((define-values "extract-rest" () rest temp-vals)
     (define rest temp-vals))

    ;; Rest extraction helper - extract one var, continue
    ((define-values "extract-rest" (var0 var1 ...) rest temp-vals)
     (begin
       (define var0 (car temp-vals))
       (define-values "extract-rest" (var1 ...) rest (cdr temp-vals))))))

;; /**
;;  * Case dispatch.
;;  * Dispatches on `eqv?` between the key and each datum, as R7RS defines it.
;;  * Supports => syntax to apply a procedure to the matched key.
;;  *
;;  * Each datum is its own `eqv?` test rather than one `memv` over the clause's
;;  * list. The two mean the same, but `eqv?` is a primitive, and against a
;;  * symbol, a boolean or the empty list -- nearly every `case` -- compiled code
;;  * does it with `===`; `memv` is a Scheme procedure, a full call per clause.
;;  *
;;  * @param {expression} key - Value to match.
;;  * @param {...list} clauses - ((datum ...) result1 result2 ...) or ((datum ...) => proc).
;;  */
(define-syntax case
  (syntax-rules (else =>)
    ;; else with => - apply proc to key (must come before plain else)
    ((case "dispatch" key
       (else => proc))
     (proc key))
    ;; else clause - always matches
    ((case "dispatch" key
       (else result1 result2 ...))
     (begin result1 result2 ...))
    ;; Single clause with => - apply proc to key if match
    ((case "dispatch" key
       ((atoms ...) => proc))
     (if (case "any" key atoms ...)
         (proc key)))
    ;; => clause with more clauses following
    ((case "dispatch" key
       ((atoms ...) => proc)
       clause clauses ...)
     (if (case "any" key atoms ...)
         (proc key)
         (case "dispatch" key clause clauses ...)))
    ;; Single clause with results
    ((case "dispatch" key
       ((atoms ...) result1 result2 ...))
     (if (case "any" key atoms ...)
         (begin result1 result2 ...)))
    ;; Multiple clauses with results
    ((case "dispatch" key
       ((atoms ...) result1 result2 ...)
       clause clauses ...)
     (if (case "any" key atoms ...)
         (begin result1 result2 ...)
         (case "dispatch" key clause clauses ...)))
    ;; No match case
    ((case "dispatch" key)
     (if #f #t))
    ;; Whether the key is eqv? to any of a clause's data. Nested `if`s rather
    ;; than `or`, whose expansion binds a variable per datum, which the
    ;; interpreter pays for as an environment each time.
    ((case "any" key)
     #f)
    ((case "any" key atom)
     (eqv? key 'atom))
    ((case "any" key atom atoms ...)
     (if (eqv? key 'atom) #t (case "any" key atoms ...)))
    ;; Entry point - bind key once
    ((case key
       clauses ...)
     (let ((atom-key key))
       (case "dispatch" atom-key clauses ...)))))

;; =============================================================================
;; Exception Handling
;; =============================================================================

;; /**
;;  * Exception handling construct (R7RS).
;;  * Catches exceptions and dispatches based on condition clauses.
;;  *
;;  * @param {symbol} var - Variable to bind to exception.
;;  * @param {...clause} clauses - Exception handling clauses.
;;  * @param {...expression} body - Body expressions to protect.
;;  */
(define-syntax guard
  (syntax-rules ()
    ((guard (var clause ...) body ...)
     (call/cc
       (lambda (guard-exit)
         (with-exception-handler
           (lambda (condition)
             (let ((var condition))
               (guard-clauses guard-exit var clause ...)))
           (lambda ()
             body ...)))))))

;; /**
;;  * Helper macro to process guard clauses.
;;  * Evaluates clauses in order, re-raising if none match.
;;  */
(define-syntax guard-clauses
  (syntax-rules (else =>)
    ;; else clause - always matches
    ((guard-clauses exit var (else result1 result2 ...))
     (exit (begin result1 result2 ...)))
    ;; => clause with more clauses following (must come before non-=> versions!)
    ((guard-clauses exit var (test => proc) clause ...)
     (let ((temp test))
       (if temp
           (exit (proc temp))
           (guard-clauses exit var clause ...))))
    ;; => clause - apply proc to result if test is true (single clause)
    ((guard-clauses exit var (test => proc))
     (let ((temp test))
       (if temp
           (exit (proc temp))
           (raise var))))
    ;; test with results and more clauses
    ((guard-clauses exit var (test result1 result2 ...) clause ...)
     (if test
         (exit (begin result1 result2 ...))
         (guard-clauses exit var clause ...)))
    ;; test with results - return results if test is true (single clause)
    ((guard-clauses exit var (test result1 result2 ...))
     (if test
         (exit (begin result1 result2 ...))
         (raise var)))
    ;; test only with more clauses
    ((guard-clauses exit var (test) clause ...)
     (let ((temp test))
       (if temp
           (exit temp)
           (guard-clauses exit var clause ...))))
    ;; test only - return result of test if true (single clause)
    ((guard-clauses exit var (test))
     (let ((temp test))
       (if temp
           (exit temp)
           (raise var))))
    ;; no clauses matched - re-raise
    ((guard-clauses exit var)
     (raise var))))
