;; syntax-rules
;;
;; The transformer of a macro `syntax-rules` defines (R7RS 4.3.2): a use is
;; matched against each clause's pattern in turn, and the first that matches
;; gives the template the use is transcribed into.
;;
;; A clause is compiled the first time a use tries it: its pattern into a
;; matcher, its template into a transcriber, each a tree of closures that
;; does only what the use decides. What the macro alone decides is worked out
;; then, once -- which items an ellipsis follows, which identifiers are
;; literals or pattern variables and at what depth, what each part under an
;; ellipsis binds and each template under one repeats, what a template's
;; identifier names where the macro was defined -- where matching and
;; transcribing the pattern and template as data asked it again at every use.
;; Expanding the canonical programs, this and a procedure's locals sharing a
;; frame (`env-extend` in expander.scm) took 1.33x less time. A clause is
;; compiled lazily, not when the macro is defined, since most macros a library
;; defines are never used by a given program, and start-up is unchanged.
;;
;; Hygiene is by marks, as Dybvig's: each expansion makes a fresh scope, and
;; everything the template introduces is marked with it, and so kept apart
;; from the user's identifiers of the same name -- the binding a template
;; introduces captures nothing of the user's, and the user's captures nothing
;; of the template's. What a pattern variable matched is substituted as it was
;; written, its pairs the user's own, which keep the spans the reader gave
;; them. A macro a library
;; defined also marks what its template introduces with the library's scope,
;; which is how a reference it makes finds the library's binding of its name
;; where it is used (`library-binding-env` in expander.scm). A template's free
;; identifier that names a local of where the macro was defined is the local,
;; by its renamed name.

;; ---------------------------------------------------------------------------
;; A macro, and one expansion of it
;; ---------------------------------------------------------------------------

;; /**
;;  * One expansion of a `syntax-rules` macro: what its clauses are matched and
;;  * transcribed with; and of an explicit-renaming macro, which has no
;;  * literals and no ellipsis, what it renames with (explicit_renaming.scm).
;;  * @property {list} literals - The macro's literals.
;;  * @property {symbol} ellipsis - Its ellipsis' name.
;;  * @property {procedure} use-env - Where it is used: a procedure of an
;;  *   identifier giving the local that binds it there, or #f.
;;  * @property {number} scope - The expansion's scope.
;;  * @property {syntactic-env} definition-env - Where the macro was defined.
;;  * @property {number|boolean} library-scope - The scope of the library that
;;  *   defined it, or #f.
;;  * @property {number} defining-scope - Where it was defined, where its
;;  *   literals name the keywords they do.
;;  */
(define-record-type expansion
  (make-expansion literals ellipsis use-env scope definition-env library-scope defining-scope)
  expansion?
  (literals expansion-literals)
  (ellipsis expansion-ellipsis)
  (use-env expansion-use-env)
  (scope expansion-scope)
  (definition-env expansion-definition-env)
  (library-scope expansion-library-scope)
  (defining-scope expansion-defining-scope))

;; /**
;;  * The matches of a pattern followed by an ellipsis, one for each item it
;;  * matched, in order.
;;  * @property {list} items - What a pattern variable matched each time.
;;  */
(define-record-type sequence
  (make-sequence items)
  sequence?
  (items sequence-items))

;; /**
;;  * A clause of a macro, and what it is compiled into the first time a use
;;  * needs it (`clause-procedures`): its matcher and transcriber, as a pair,
;;  * for a use that is a list, whose operands are matched against the
;;  * pattern's, its first item being the macro's keyword; and for any other
;;  * use, which is matched against the whole pattern.
;;  * @property {*} pattern - The pattern.
;;  * @property {*} template - The template.
;;  * @property {pair|boolean} by-operands - Its procedures for a use that is
;;  *   a list, or #f until one needs them.
;;  * @property {pair|boolean} whole - Its procedures for any other use, or
;;  *   #f until one needs them.
;;  */
(define-record-type clause
  (make-clause pattern template by-operands whole)
  clause?
  (pattern clause-pattern)
  (template clause-template)
  (by-operands clause-by-operands set-clause-by-operands!)
  (whole clause-whole set-clause-whole!))

;; /**
;;  * The transformer of a `syntax-rules` macro: a procedure of a use and where
;;  * it is used, that gives what the use expands into.
;;  * @param {list} literals - The literals.
;;  * @param {list} clauses - The clauses, each `(pattern . template)`.
;;  * @param {number} defining-scope - The scope of the library or program the
;;  *   macro is defined in.
;;  * @param {symbol} ellipsis - The ellipsis' name.
;;  * @param {syntactic-env} definition-env - Where the macro is defined.
;;  * @returns {procedure}
;;  */
(define (syntax-rules-transformer literals clauses defining-scope ellipsis definition-env)
  (let* ((library-env (%library-environment defining-scope))
         (library-scope (and library-env defining-scope))
         ;; The libraries the expansions name by scope: the macro's own, and
         ;; those whose macros' expansions defined it, whose scopes its
         ;; identifiers carry. The macro may outlive the registry they were
         ;; loaded in, which takes its libraries' scopes with it, so it
         ;; holds them itself.
         (libraries (libraries-named-in (cons literals clauses)
                                        (if library-env (list library-env) '())))
         (compiled (map (lambda (clause) (make-clause (car clause) (cdr clause) #f #f)) clauses)))
    (lambda (form use-env)
      (for-each %reregister-library! libraries)
      (let ((x (make-expansion literals ellipsis use-env (%fresh-scope) definition-env
                               library-scope defining-scope)))
        (let try ((clauses compiled))
          (if (null? clauses)
              (no-matching-clause form)
              (let* ((by-operands? (and (pair? (clause-pattern (car clauses))) (pair? form)))
                     (procedures (clause-procedures (car clauses) by-operands? literals ellipsis definition-env))
                     (bindings ((car procedures) (if by-operands? (cdr form) form) '() x)))
                (if bindings
                    ((cdr procedures) bindings x)
                    (try (cdr clauses))))))))))

;; /**
;;  * Raises the error of a use no clause matches.
;;  * @param {*} form - The use.
;;  */
(define (no-matching-clause form)
  (let ((name (if (and (pair? form) (identifier? (car form)))
                  (symbol->string (identifier-name (car form)))
                  "unknown")))
    (raise-syntax-error (string-append "No matching clause for macro '" name "'") form name)))

;; /**
;;  * Adds to `libraries` the environment of each library whose scope an
;;  * identifier in a datum carries.
;;  * @param {*} datum - Patterns and templates.
;;  * @param {list} libraries - The environments found so far.
;;  * @returns {list}
;;  */
(define (libraries-named-in datum libraries)
  (let ((seen (%make-hash-store 'eq)))
    (let walk ((x datum) (libraries libraries))
      (cond ((syntax-object? x)
             (let each ((scopes (%identifier-scopes x)) (libraries libraries))
               (if (null? scopes)
                   libraries
                   (let ((env (%library-environment (car scopes))))
                     (each (cdr scopes)
                             (if (and env (not (memq env libraries))) (cons env libraries) libraries))))))
            ((not (or (pair? x) (vector? x))) libraries)
            ((%hash-store-contains? seen x) libraries)
            (else
             (%hash-store-set! seen x #t)
             (if (pair? x)
                 (walk (cdr x) (walk (car x) libraries))
                 (let elements ((i 0) (libraries libraries))
                   (if (< i (vector-length x))
                       (elements (+ i 1) (walk (vector-ref x i) libraries))
                       libraries))))))))

;; /**
;;  * Whether an identifier is one of a macro's literals.
;;  * @param {identifier} id - The identifier.
;;  * @param {list} literals - The literals.
;;  * @returns {boolean}
;;  */
(define (literal? id literals)
  (and (pair? literals)
       (or (bound-identifier=? (car literals) id) (literal? id (cdr literals)))))

;; /**
;;  * Whether an identifier is bound locally where a macro is used.
;;  * @param {procedure} use-env - Where: a procedure of an identifier giving
;;  *   the local that binds it there, or #f.
;;  * @param {identifier} id - The identifier.
;;  * @returns {boolean}
;;  */
(define (bound-at-use? use-env id)
  (and (use-env id) #t))

;; ---------------------------------------------------------------------------
;; Compiling a clause
;; ---------------------------------------------------------------------------
;;
;; A clause's pattern and template are compiled once, the first time a use
;; needs them, into procedures: a matcher of a use's part, which adds what
;; the part's pattern variables matched to the bindings it is given, or
;; answers #f; and a transcriber of the bindings. Which items are followed by
;; the ellipsis, which identifiers are literals and which pattern variables,
;; what a part under an ellipsis binds and what a template under one repeats,
;; and what a template's identifier names where the macro was defined, are
;; all known from the macro alone, and are worked out then; a use is looked
;; at only for what it holds. A macro is compiled at its first use rather
;; than where it is defined, since a library defines many a program never
;; uses.

;; /**
;;  * A clause's matcher and transcriber for a use, compiled the first time a
;;  * use needs them.
;;  * @param {clause} clause - The clause.
;;  * @param {boolean} by-operands? - Whether the use is a list, its operands
;;  *   matched against the pattern's.
;;  * @param {list} literals - The macro's literals.
;;  * @param {symbol} ellipsis - Its ellipsis' name.
;;  * @param {syntactic-env} definition-env - Where it is defined.
;;  * @returns {pair} `(matcher . transcriber)`.
;;  */
(define (clause-procedures clause by-operands? literals ellipsis definition-env)
  (if by-operands?
      (or (clause-by-operands clause)
          (let ((procedures (compile-clause (cdr (clause-pattern clause)) (clause-template clause)
                                            literals ellipsis definition-env)))
            (set-clause-by-operands! clause procedures)
            procedures))
      (or (clause-whole clause)
          (let ((procedures (compile-clause (clause-pattern clause) (clause-template clause)
                                            literals ellipsis definition-env)))
            (set-clause-whole! clause procedures)
            procedures))))

;; /**
;;  * A pattern's matcher and a template's transcriber. A pattern that binds a
;;  * variable twice is an error where a use matches it.
;;  * @param {*} pattern - The pattern.
;;  * @param {*} template - The template.
;;  * @param {list} literals - The macro's literals.
;;  * @param {symbol} ellipsis - Its ellipsis' name.
;;  * @param {syntactic-env} definition-env - Where it is defined.
;;  * @returns {pair} `(matcher . transcriber)`.
;;  */
(define (compile-clause pattern template literals ellipsis definition-env)
  (let* ((depths (pattern-depths pattern literals ellipsis))
         (twice (bound-twice depths))
         (matcher (pattern-matcher pattern literals ellipsis)))
    (cons (if twice
              (lambda (input bindings x)
                (and (matcher input bindings x)
                     (raise-syntax-error (string-append "Duplicate pattern variable '"
                                                        (symbol->string (identifier-name twice)) "'")
                                         '() 'syntax-rules)))
              matcher)
          (template-transcriber template depths literals ellipsis definition-env 0))))

;; ---------------------------------------------------------------------------
;; Matching
;; ---------------------------------------------------------------------------

;; /**
;;  * Whether the item after a pattern's or template's first is its ellipsis.
;;  * @param {pair} pattern - The pattern.
;;  * @param {symbol} ellipsis - The ellipsis' name.
;;  * @returns {boolean}
;;  */
(define (ellipsis-follows? pattern ellipsis)
  (and (pair? (cdr pattern)) (named? (cadr pattern) ellipsis)))

;; /**
;;  * How many pairs a list or improper list has.
;;  */
(define (pair-count x)
  ;; A loop: what an ellipsis matches is the macro's input, as long as a
  ;; program writes it.
  (let count ((x x) (n 0))
    (if (pair? x) (count (cdr x) (+ n 1)) n)))

;; /**
;;  * The pattern variables of a pattern, each with how many ellipses it is
;;  * under: its identifiers but its ellipsis, `_` and its literals, the last
;;  * met first, a variable met twice listed twice.
;;  * @param {*} pattern - The pattern.
;;  * @param {list} literals - The macro's literals.
;;  * @param {symbol} ellipsis - Its ellipsis' name.
;;  * @returns {list} `(variable . depth)` pairs.
;;  */
(define (pattern-depths pattern literals ellipsis)
  (let walk ((p pattern) (depth 0) (found '()))
    (cond ((identifier? p)
           (let ((name (identifier-name p)))
             (if (or (eq? name '_) (eq? name ellipsis) (literal? p literals))
                 found
                 (cons (cons p depth) found))))
          ((pair? p)
           (if (ellipsis-follows? p ellipsis)
               (walk (cddr p) depth (walk (car p) (+ depth 1) found))
               (walk (cdr p) depth (walk (car p) depth found))))
          ((vector? p) (walk (vector->list p) depth found))
          (else found))))

;; /**
;;  * A variable a pattern binds twice, or #f.
;;  * @param {list} depths - The pattern's variables (`pattern-depths`).
;;  * @returns {identifier|boolean}
;;  */
(define (bound-twice depths)
  (and (pair? depths)
       (if (assq (caar depths) (cdr depths)) (caar depths) (bound-twice (cdr depths)))))

;; /**
;;  * A pattern's matcher. A literal matches an identifier naming what it does
;;  * -- the same keyword, though imported under different names where each
;;  * is -- and not bound locally where the macro is used, where it would mean
;;  * that binding instead. `_` matches anything; any other identifier is a
;;  * pattern variable, and binds what it matches. In a list, `p <ellipsis>`
;;  * takes as many items as leave enough for what follows it, and a dotted
;;  * tail matches what is left.
;;  * @param {*} pattern - The pattern.
;;  * @param {list} literals - The macro's literals.
;;  * @param {symbol} ellipsis - Its ellipsis' name.
;;  * @returns {procedure} Of a use's part, the bindings so far, `(variable .
;;  *   match)` pairs, and the expansion: the bindings with the part's added,
;;  *   or #f if it does not match.
;;  */
(define (pattern-matcher pattern literals ellipsis)
  (cond ((identifier? pattern)
         (cond ((literal? pattern literals)
                (lambda (input bindings x)
                  (and (identifier? input)
                       (eq? (keyword-name input #f) (keyword-name pattern (expansion-defining-scope x)))
                       (not (bound-at-use? (expansion-use-env x) input))
                       bindings)))
               ((eq? (identifier-name pattern) '_) (lambda (input bindings x) bindings))
               (else (lambda (input bindings x) (cons (cons pattern input) bindings)))))
        ((null? pattern) (lambda (input bindings x) (and (null? input) bindings)))
        ((%atomic-datum? pattern) (lambda (input bindings x) (and (eq? input pattern) bindings)))
        ((vector? pattern)
         (let ((items (pattern-matcher (vector->list pattern) literals ellipsis)))
           (lambda (input bindings x) (and (vector? input) (items (vector->list input) bindings x)))))
        ((and (pair? pattern) (ellipsis-follows? pattern ellipsis))
         (repeated-matcher (car pattern) (cddr pattern) literals ellipsis))
        ((pair? pattern)
         (let ((first (pattern-matcher (car pattern) literals ellipsis))
               (rest (pattern-matcher (cdr pattern) literals ellipsis)))
           (lambda (input bindings x)
             (and (pair? input)
                  (let ((bindings (first (car input) bindings x)))
                    (and bindings (rest (cdr input) bindings x)))))))
        (else (lambda (input bindings x) #f))))

;; /**
;;  * The matcher of `item <ellipsis> . tail`: the item matched against as
;;  * many of the use's items as leave the tail's pairs, each of its variables
;;  * bound to the sequence of what it matched, and the tail against the rest.
;;  * @param {*} item - The pattern repeated.
;;  * @param {*} tail - The pattern after the ellipsis.
;;  * @param {list} literals - The macro's literals.
;;  * @param {symbol} ellipsis - Its ellipsis' name.
;;  * @returns {procedure} A matcher, as `pattern-matcher` gives.
;;  */
(define (repeated-matcher item tail literals ellipsis)
  (let ((each (pattern-matcher item literals ellipsis))
        (variables (unique-variables (pattern-depths item literals ellipsis)))
        (after (pattern-matcher tail literals ellipsis))
        (tail-pairs (pair-count tail)))
    (lambda (input bindings x)
      (let ((count (- (pair-count input) tail-pairs)))
        (and (>= count 0)
             (let loop ((input input) (count count) (matches '()))
               (if (= count 0)
                   (after input (append (sequences variables (reverse matches)) bindings) x)
                   (let ((matched (each (car input) '() x)))
                     (and matched (loop (cdr input) (- count 1) (cons matched matches)))))))))))

;; /**
;;  * The variables of a pattern's `(variable . depth)` pairs, each once.
;;  * @param {list} depths - The pairs.
;;  * @returns {list}
;;  */
(define (unique-variables depths)
  (let loop ((depths depths) (variables '()))
    (cond ((null? depths) variables)
          ((memq (caar depths) variables) (loop (cdr depths) variables))
          (else (loop (cdr depths) (cons (caar depths) variables))))))

;; /**
;;  * The bindings of a pattern under an ellipsis: each of its variables bound
;;  * to the sequence of what it matched in each match.
;;  * @param {list} variables - The pattern's variables.
;;  * @param {list} matches - Each match's bindings, in order.
;;  * @returns {list}
;;  */
(define (sequences variables matches)
  (map (lambda (variable)
         (cons variable (make-sequence (map (lambda (matched) (cdr (assq variable matched))) matches))))
       variables))

;; ---------------------------------------------------------------------------
;; Transcribing
;; ---------------------------------------------------------------------------

;; /**
;;  * What a pattern variable matched, as data: a sequence, used where the
;;  * template does not repeat it, is a vector of its items.
;;  */
(define (matched-datum value)
  (if (sequence? value)
      (list->vector (map matched-datum (sequence-items value)))
      value))

;; /**
;;  * A template's transcriber. A pattern variable is what it matched, as it
;;  * was written; any other identifier is one the template introduces. In a
;;  * list, `(<ellipsis> template)` is the template transcribed as it is
;;  * written, and `item <ellipsis> . rest` the item once for each match of
;;  * its pattern variables.
;;  * @param {*} template - The template.
;;  * @param {list} depths - The pattern's variables (`pattern-depths`).
;;  * @param {list} literals - The macro's literals.
;;  * @param {symbol} ellipsis - Its ellipsis' name.
;;  * @param {syntactic-env} definition-env - Where the macro is defined.
;;  * @param {integer} level - How many ellipses the template is under.
;;  * @returns {procedure} Of the bindings and the expansion: the template's
;;  *   transcription.
;;  */
(define (template-transcriber template depths literals ellipsis definition-env level)
  (cond ((null? template) (lambda (bindings x) '()))
        ((identifier? template)
         (if (assq template depths)
             (lambda (bindings x) (matched-datum (cdr (assq template bindings))))
             (introduced-transcriber template definition-env)))
        ((vector? template)
         (let ((items (template-transcriber (vector->list template) depths literals ellipsis
                                            definition-env level)))
           (lambda (bindings x) (list->vector (items bindings x)))))
        ((and (pair? template) (named? (car template) ellipsis) (pair? (cdr template))
              (null? (cddr template)))
         (let ((escaped (cadr template)))
           (lambda (bindings x) (transcribe-escaped escaped bindings x))))
        ((and (pair? template) (ellipsis-follows? template ellipsis)
              (not (literal? (cadr template) literals)))
         (repeated-transcriber (car template) (cddr template) depths literals ellipsis
                               definition-env level))
        ((pair? template)
         (let ((first (template-transcriber (car template) depths literals ellipsis definition-env level))
               (rest (template-transcriber (cdr template) depths literals ellipsis definition-env level)))
           (lambda (bindings x) (cons (first bindings x) (rest bindings x)))))
        (else (lambda (bindings x) template))))

;; /**
;;  * The names of special forms, which a template's identifier never takes for
;;  * a local where the macro was defined.
;;  */
(define special-form-names
  '(if let letrec lambda set! define begin quote quasiquote unquote unquote-splicing
    define-syntax let-syntax letrec-syntax define-macro call/cc call-with-current-continuation
    import cond-expand))

;; /**
;;  * The transcriber of an identifier a template introduces: a local of where
;;  * the macro was defined, by its renamed name, unless a macro of the name
;;  * has since been defined for the process; or else the identifier, marked
;;  * as introduced. What it names where the macro was defined is looked up
;;  * once, since that frame never changes.
;;  * @param {identifier} id - The identifier.
;;  * @param {syntactic-env} definition-env - Where the macro is defined.
;;  * @returns {procedure} A transcriber, as `template-transcriber` gives.
;;  */
(define (introduced-transcriber id definition-env)
  (let* ((name (identifier-name id))
         (local (and definition-env (not (memq name special-form-names)) (env-lookup definition-env id))))
    (if local
        (lambda (bindings x)
          (if (%process-macro name) (mark-introduced id x) (local-identifier id local x)))
        (lambda (bindings x) (mark-introduced id x)))))

;; /**
;;  * A template's identifier, transcribed: what a pattern variable matched,
;;  * as it was written; a local of where the macro was defined, by its renamed
;;  * name; or else the identifier, marked as introduced. An explicit-renaming
;;  * macro renames with it (explicit_renaming.scm).
;;  */
(define (transcribe-identifier id bindings x)
  (let ((bound (assq id bindings)))
    (if bound
        (matched-datum (cdr bound))
        (let ((local (local-where-defined id x)))
          (if local (local-identifier id local x) (mark-introduced id x))))))

;; /**
;;  * The renamed name of the local a template's identifier names where the
;;  * macro was defined, or #f: not a special form's name, nor a macro's for
;;  * the process.
;;  */
(define (local-where-defined id x)
  (let ((name (identifier-name id)))
    (and (expansion-definition-env x)
         (not (memq name special-form-names))
         (not (%process-macro name))
         (env-lookup (expansion-definition-env x) id))))

;; /**
;;  * A template's identifier naming a local of where the macro was defined:
;;  * the local's renamed name, marked with the expansion's scope.
;;  * @param {identifier} id - The identifier.
;;  * @param {symbol} local - The local's renamed name.
;;  * @param {expansion} x - The expansion.
;;  * @returns {identifier}
;;  */
(define (local-identifier id local x)
  (if (syntax-object? id)
      (%identifier-flip-scope (%make-identifier local (%identifier-scopes id)) (expansion-scope x))
      (%make-identifier local (list (expansion-scope x)))))

;; /**
;;  * Marks an identifier a template introduces: with the expansion's scope,
;;  * and, if a library defined the macro, with the library's, unless it
;;  * carries a library's already -- it was written in that library, by a
;;  * macro of its that wrote this macro's template, and refers there.
;;  */
(define (mark-introduced id x)
  (let* ((library-scope (expansion-library-scope x))
         (in-library? (and library-scope (not (library-scope-of id)))))
    (if (syntax-object? id)
        (%identifier-flip-scope (if in-library? (%identifier-add-scope id library-scope) id)
                                (expansion-scope x))
        (%make-identifier id (if in-library?
                                 (list library-scope (expansion-scope x))
                                 (list (expansion-scope x)))))))

;; /**
;;  * The identifiers of a template, each once, in the order they appear.
;;  * @param {*} template - The template.
;;  * @returns {list}
;;  */
(define (template-identifiers template)
  (reverse
   (let walk ((t template) (found '()))
     (cond ((identifier? t) (if (memq t found) found (cons t found)))
           ((pair? t) (walk (cdr t) (walk (car t) found)))
           ((vector? t) (walk (vector->list t) found))
           (else found)))))

;; /**
;;  * The transcriber of `item <ellipsis> . rest`: the item transcribed once
;;  * for each match of the pattern variables it repeats -- those it uses that
;;  * are under more ellipses than it is, which are bound to sequences, and
;;  * must all be as long -- before `rest`.
;;  * @param {*} item - The template repeated.
;;  * @param {*} rest - The template after the ellipsis.
;;  * @param {list} depths - The pattern's variables (`pattern-depths`).
;;  * @param {list} literals - The macro's literals.
;;  * @param {symbol} ellipsis - Its ellipsis' name.
;;  * @param {syntactic-env} definition-env - Where the macro is defined.
;;  * @param {integer} level - How many ellipses the item is under, not
;;  *   counting its own.
;;  * @returns {procedure} A transcriber, as `template-transcriber` gives.
;;  */
(define (repeated-transcriber item rest depths literals ellipsis definition-env level)
  (let ((repeated (let keep ((ids (template-identifiers item)) (kept '()))
                    (cond ((null? ids) (reverse kept))
                          ((let ((depth (assq (car ids) depths))) (and depth (> (cdr depth) level)))
                           (keep (cdr ids) (cons (car ids) kept)))
                          (else (keep (cdr ids) kept)))))
        (each (template-transcriber item depths literals ellipsis definition-env (+ level 1)))
        (after (template-transcriber rest depths literals ellipsis definition-env level)))
    (if (null? repeated)
        (lambda (bindings x)
          (raise-syntax-error "Ellipsis template must contain at least one pattern variable bound to a list"
                              '() 'syntax-rules))
        (lambda (bindings x)
          (let ((columns (map (lambda (variable) (sequence-items (cdr (assq variable bindings)))) repeated)))
            (if (not (same-lengths? columns))
                (raise-syntax-error "Ellipsis expansion: variable lengths do not match" '() 'syntax-rules))
            (let ((tail (after bindings x)))
              (let loop ((columns columns) (items '()))
                (if (null? (car columns))
                    (append (reverse items) tail)
                    (loop (map cdr columns)
                          (cons (each (append (map (lambda (variable column) (cons variable (car column)))
                                                   repeated columns)
                                              bindings)
                                      x)
                                items))))))))))

;; /**
;;  * Whether lists are all as long as each other.
;;  */
(define (same-lengths? lists)
  (let ((n (length (car lists))))
    (let loop ((lists (cdr lists)))
      (or (null? lists)
          (and (= (length (car lists)) n) (loop (cdr lists)))))))

;; /**
;;  * `(<ellipsis> template)`'s template, transcribed as written: an ellipsis
;;  * in it is itself, and a pattern variable what it matched, marked with the
;;  * expansion's scope as the identifiers the template introduces are.
;;  */
(define (transcribe-escaped template bindings x)
  (cond ((identifier? template)
         (let ((bound (assq template bindings)))
           (cond ((eq? (identifier-name template) '...) template)
                 (bound (%flip-scope (matched-datum (cdr bound)) (expansion-scope x)))
                 (else (mark-introduced template x)))))
        ((vector? template)
         (list->vector (map (lambda (item) (transcribe-escaped item bindings x)) (vector->list template))))
        ((pair? template)
         (cons (transcribe-escaped (car template) bindings x) (transcribe-escaped (cdr template) bindings x)))
        (else template)))
