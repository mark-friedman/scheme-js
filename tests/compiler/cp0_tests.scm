;; Calls of library procedures rewritten as their code (src/compiler/cp0.scm),
;; and when the driver lets them be (`usable-reference?`, `simplified-core` in
;; src/compiler/driver.scm)
;;
;; Runs in the compiler's own environment, from source run through the real
;; expander (`analyze-lambda`, which the test runner provides). These check
;; what is rewritten and what the rewrite takes for good; that the rewritten
;; code does what the library procedures do -- every value, every error, the
;; order of effects, a continuation re-entered -- is checked end to end by
;; programs built ahead of time (tests/functional/ahead_program_tests.js) and
;; run with the tier, the program redefining a procedure after code took it
;; for the library's (tests/functional/cli_program_tests.js).

;; Whether a reference may be taken: always, or never.
(define (always ref kind) #t)
(define (never ref kind) #f)

;; /**
;;  * Names in the order of their text, each once. (Not by SRFI 1's `span`:
;;  * these files share one environment, and sourcemap_tests.scm defines a
;;  * `span` of its own.)
;;  * @param {list} names - Symbols.
;;  * @returns {list}
;;  */
(define (sorted-names names)
  (define (before? a b) (string<? (symbol->string a) (symbol->string b)))
  (define (insert name sorted)
    (cond ((null? sorted) (list name))
          ((eq? name (car sorted)) sorted)
          ((before? name (car sorted)) (cons name sorted))
          (else (cons (car sorted) (insert name (cdr sorted))))))
  (fold insert '() names))

;; /**
;;  * A definition's lambda simplified.
;;  * @param {list} definition - A `define` form, as data.
;;  * @param {procedure} usable? - As `simplify-core` takes it.
;;  * @returns {list} The lambda's core form.
;;  */
(define (simplified-lambda definition usable?)
  (let-values (((form taken) (simplify-core (analyze-lambda definition) usable?)))
    form))

;; /**
;;  * The names of the globals a definition's rewrites took, sorted.
;;  * @param {list} definition - A `define` form, as data.
;;  * @param {procedure} usable? - As `simplify-core` takes it.
;;  * @returns {list} Symbols.
;;  */
(define (taken-names definition usable?)
  (let-values (((form taken) (simplify-core (analyze-lambda definition) usable?)))
    (sorted-names (map ast-1 taken))))

;; /**
;;  * Every form inside a core form, itself first.
;;  * @param {list} form - A core form.
;;  * @returns {list}
;;  */
(define (all-forms form)
  (cons form (append-map all-forms (subforms form))))

;; /**
;;  * The globals a core form names, sorted, each once: each `var` of a name
;;  * the expander did not rename.
;;  * @param {list} form - A core form.
;;  * @returns {list} Symbols.
;;  */
(define (globals-named form)
  (sorted-names
   (filter-map (lambda (f)
                 (and (eq? (ast-tag f) 'var)
                      (not (string-contains (symbol->string (ast-1 f)) "_$"))
                      (ast-1 f)))
               (all-forms form))))

;; /**
;;  * How many procedures a core form makes of lambdas a program wrote of
;;  * these parameters: each such lambda not applied where it is written, as a
;;  * `let` applies one.
;;  * @param {list} form - A core form.
;;  * @param {list} params - The parameters, as written.
;;  * @returns {integer}
;;  */
(define (procedures-made form params)
  (let ((applied (filter-map (lambda (f) (and (eq? (ast-tag f) 'app) (ast-1 f))) (all-forms form))))
    (count (lambda (f) (and (eq? (ast-tag f) 'lambda) (equal? (list-ref f 5) params) (not (memq f applied))))
           (all-forms form))))

(test-group "cp0 - compositions of car and cdr"
  (test "cadr is the car of the cdr" '(app (var car) ((app (var cdr) ((var l)))))
        (let ((body (ast-4 (simplified-lambda '(define (f l) (cadr l)) always))))
          ;; The parameter's name as written, for comparing.
          (list 'app (ast-1 body) (list (list 'app (ast-1 (car (ast-2 body))) '((var l)))))))
  (test "cdaddr applies its letters from the right" '(cdr car cdr cdr)
        (let walk ((form (ast-4 (simplified-lambda '(define (f l) (cdaddr l)) always))))
          (if (eq? (ast-tag form) 'app)
              (cons (ast-1 (ast-1 form)) (walk (car (ast-2 form))))
              '())))
  (test "the composition is taken, with car and cdr" '(cadr car cdr)
        (taken-names '(define (f l) (cadr l)) always))
  (test "a call inside the operand is rewritten too" '(car cdr)
        (globals-named (simplified-lambda '(define (f l) (cadr (cddr l))) always)))
  (test "not where the global is not known" '(cadr)
        (globals-named (simplified-lambda '(define (f l) (cadr l)) never)))
  (test "nor where the body defines the name" '(cadr)
        (globals-named (simplified-lambda '(define (f l) (define (cadr x) x) (cadr l)) always)))
  (test "nor where it defines car, which the composition would call" '(cadr)
        (globals-named (simplified-lambda '(define (f l) (define (car x) x) (cadr l)) always)))
  (test "nor of two operands" '(cadr)
        (globals-named (simplified-lambda '(define (f l) (cadr l l)) always)))
  (test "and nothing is taken where nothing is rewritten" '()
        (taken-names '(define (f l) (cadr l)) never)))

(test-group "cp0 - combinators given a lambda written in place"
  (test "map makes no procedure of the lambda, calling map only to refuse a list"
        '(0 (+ car cdr cons map null? pair? reverse))
        (let ((form (simplified-lambda '(define (f l) (map (lambda (x) (+ x 1)) l)) always)))
          (list (procedures-made form '(x)) (globals-named form))))
  (test "as it made one before" 1
        (procedures-made (analyze-lambda '(define (f l) (map (lambda (x) (+ x 1)) l))) '(x)))
  (test "for-each" '(car cdr for-each null? pair?)
        (globals-named (simplified-lambda '(define (f l) (for-each (lambda (x) x) l)) always)))
  (test "filter" '(car cdr cons pair? reverse)
        (globals-named (simplified-lambda '(define (f l) (filter (lambda (x) x) l)) always)))
  (test "filter-map" '(car cdr cons pair? reverse)
        (globals-named (simplified-lambda '(define (f l) (filter-map (lambda (x) x) l)) always)))
  (test "fold" '(car cdr pair?)
        (globals-named (simplified-lambda '(define (f l) (fold (lambda (x acc) x) 0 l)) always)))
  (test "vector-fold, calling vector-fold only to refuse a vector, with car for the lambda"
        '(+ = car vector-fold vector-length vector-ref vector?)
        (globals-named (simplified-lambda '(define (f v) (vector-fold (lambda (s x) x) 0 v)) always)))
  (test "any and every bind the lambda once, calling it from two places" '((1 2) (1 2))
        (map (lambda (name)
               (let ((form (simplified-lambda `(define (f l) (,name (lambda (x) x) l)) always)))
                 ;; The lambda bound, and its two calls.
                 (list (procedures-made form '(x))
                       (count (lambda (f)
                                (and (eq? (ast-tag f) 'app)
                                     (eq? (ast-tag (ast-1 f)) 'var)
                                     (string-prefix? "pred_$" (symbol->string (ast-1 (ast-1 f))))))
                              (all-forms form)))))
             '(any every)))
  (test "each fusion's loop names no primitive it does not list"
        '()
        (filter-map (lambda (fusion)
                      (let* ((name (known-procedure-name (fusion-known fusion)))
                             (lam (if (= (fusion-arity fusion) 1)
                                      (analyze-lambda '(lambda (x) 0))
                                      (analyze-lambda '(lambda (x y) 0))))
                             (loop (apply (fusion-loop fusion) (lambda (g) (list 'var g)) lam
                                          (make-list (fusion-operands fusion) '(lit ()))))
                             (unlisted (remove (lambda (g) (or (eq? g name) (memq g (fusion-primitives fusion))))
                                               (globals-named loop))))
                        (and (pair? unlisted) (cons name unlisted))))
                    fusions))
  (test "map takes map and the primitives its loop calls" '(car cdr cons map null? pair? reverse)
        (taken-names '(define (f l) (map (lambda (x) x) l)) always))
  (test "a call inside the lambda is rewritten too: filter is named nowhere" '(car cdr cons map null? pair? reverse)
        (globals-named (simplified-lambda '(define (f ls) (map (lambda (l) (filter (lambda (x) x) l)) ls))
                                          always)))
  (test "not given a procedure that is not a lambda written in place" '(map)
        (globals-named (simplified-lambda '(define (f g l) (map g l)) always)))
  (test "nor a lambda of another arity" '(map)
        (globals-named (simplified-lambda '(define (f l) (map (lambda (x y) x) l)) always)))
  (test "nor one with a rest parameter" '(map)
        (globals-named (simplified-lambda '(define (f l) (map (lambda x x) l)) always)))
  (test "nor of more lists" '(map)
        (globals-named (simplified-lambda '(define (f l) (map (lambda (x) x) l l)) always)))
  (test "nor where the body defines the name" '(map)
        (globals-named (simplified-lambda '(define (f l) (define (map g l) l) (map (lambda (x) x) l)) always)))
  (test "nor one the loop calls" '(map)
        (globals-named (simplified-lambda '(define (f l) (define (reverse l) l) (map (lambda (x) x) l)) always)))
  (test "nor where a primitive the loop calls is not known" '(map)
        (globals-named (simplified-lambda '(define (f l) (map (lambda (x) x) l))
                                           (lambda (ref kind) (not (eq? (ast-1 ref) 'reverse))))))
  (test "a lambda the rewrite made from one it changed is noted as made from it" #t
        (let ((node (analyze-lambda '(define (f l) (map (lambda (x) x) l)))))
          (let-values (((form taken) (simplify-core node always)))
            (and (not (eq? form node)) (eq? (original-core form) node)))))
  (test "and a lambda left as it was is itself" #t
        (let ((node (analyze-lambda '(define (f l) (car l)))))
          (let-values (((form taken) (simplify-core node always)))
            (eq? form node)))))

(test-group "cp0 - the driver"
  ;; These run in the compiler's library environment, which is closed and
  ;; imports `map`, `car` and SRFI 1's `filter`: the outermost environment of
  ;; a procedure defined here.
  (define (probe) #f)
  (define here
    (let up ((env (closure-environment probe)))
      (let ((parent (environment-parent env)))
        (if parent (up parent) env))))
  (define (known name) (fusion-known (find (lambda (f) (eq? (known-procedure-name (fusion-known f)) name)) fusions)))
  (test "an imported library procedure is known" '(#t #t)
        (list (usable-reference? '(var map) (known 'map) here)
              (usable-reference? '(var filter) (known 'filter) here)))
  (test "and an imported primitive" #t (usable-reference? '(var car) 'primitive here))
  (test "but not as another procedure" #f (usable-reference? '(var map) (known 'filter) here))
  (test "nor a procedure as a primitive" #f (usable-reference? '(var map) 'primitive here))
  (test "nor a name the environment defines itself" #f (usable-reference? '(var generate-unit) 'primitive here))
  (test "nor in an environment that is not closed" #f (usable-reference? '(var car) 'primitive (js-obj)))
  (test "a library's binding is looked up in the library's environment" #t
        (usable-reference? (list 'library-var 'car here) 'primitive (js-obj)))
  (test "a procedure is rewritten, taking what it took where it runs" #t
        (let-values (((form taken) (simplified-core (analyze-lambda '(define (f l) (cadr l))) here #f)))
          (and (equal? (map cdr taken) '(cadr car cdr))
               (every (lambda (binding) (eq? (car binding) here)) taken))))
  (test "but not while the tier compiles for DevTools" '()
        (let-values (((form taken) (simplified-core (analyze-lambda '(define (f l) (cadr l))) here #t)))
          taken)))
