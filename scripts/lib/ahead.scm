;;; ahead.scm -- compiling a whole program ahead of time.
;;;
;;; A program compiled ahead of time runs with no interpreter beneath it
;;; (`runProgram` in src/compiler/ahead.js), so every form it runs has to be
;;; compiled: each top-level form of the program, and of every library it
;;; uses, which run as the libraries load -- procedures, and the few values a
;;; library makes, such as `equal-tree-budget` and the current ports' cells.
;;; Macros are not needed: an expanded program uses none.
;;;
;;; The build loads the program's libraries from their source, in a library
;;; registry of its own, noting each top-level form loading runs with the core
;;; form it expanded into, as the prebuilt tables' build does
;;; (scripts/lib/prebuild.scm), and expands the program's forms where its
;;; imports put it, without running them. Each core form is then items
;;; (`top-level-items`), and each item compiled.
;;;
;;; Then it follows what the code refers to, from every form that runs as its
;;; unit loads, other than a procedure's definition, which only binds it. Each
;;; name a piece of code refers to is found where it would be bound as the
;;; program runs -- defined by the unit the code is in, imported from another,
;;; through the libraries that re-export it, or a primitive (`bindings-at`) --
;;; and what defines it is reached in turn. A procedure nothing reaches is left
;;; out. A piece of code reached that the compiler declined -- one that
;;; names `dynamic-wind`, `guard`, `parameterize` or another form there is no
;;; compiled code for yet -- a constant reached that cannot be written down, or
;;; a primitive reached that the runtime does not carry, refuses the program, by
;;; name: it could not run.
;;;
;;; What is written is a table of units -- each library in the order it
;;; loaded, then the program -- each with the bindings it imports and its
;;; items, in order (`render-program`).

;; ---------------------------------------------------------------------------
;; Items
;; ---------------------------------------------------------------------------

;; /**
;;  * The items a top-level core form makes, as `(kind name form)`, in the
;;  * order they run: `(procedure name lambda)` for the definition of a
;;  * procedure, bound to compiled code as its unit loads; `(define name
;;  * expression)` for any other definition, its value computed then; and
;;  * `(run #f form)` for a form run for its effect. A body's forms, `(seq
;;  * forms)`, are each one's items in turn; a constant, which is what a
;;  * macro's definition expands into, makes none.
;;  * @param {list} core - The core form.
;;  * @returns {list}
;;  */
(define (top-level-items core)
  (case (car core)
    ((seq) (append-map top-level-items (cadr core)))
    ((define)
     (let ((value (caddr core)))
       (list (list (if (eq? (car value) 'lambda) 'procedure 'define) (cadr core) value))))
    ((lit) '())
    (else (list (list 'run #f core)))))

;; /**
;;  * An item, compiled.
;;  * @property {symbol} kind - `procedure`, `define` or `run`.
;;  * @property {symbol|boolean} name - The name it defines, or #f.
;;  * @property {generated|declined} code - Its code: a procedure's, or a
;;  *   thunk's that computes the value or runs the form.
;;  */
(define-record-type item
  (make-item kind name code)
  item?
  (kind item-kind)
  (name item-name)
  (code item-code))

;; /**
;;  * Compiles an item in the environment it will run in, where a primitive a
;;  * library supplies (`library-primitives`) is an ordinary procedure.
;;  * @param {list} spec - `(kind name form)` (`top-level-items`).
;;  * @param {object} env - The environment.
;;  * @returns {item}
;;  */
(define (compile-item spec env)
  (let ((kind (car spec))
        (name (cadr spec))
        (form (caddr spec)))
    (make-item kind name
               (parameterize ((generating-ahead? #t))
                 (generate-lambda (if (eq? kind 'procedure) form (expression-thunk form))
                                  (if name (symbol->string name) "top-level")
                                  #f env #f #f (map car library-primitives))))))

;; ---------------------------------------------------------------------------
;; Units
;; ---------------------------------------------------------------------------

;; The key of the library the runtime's primitives are imported from.
(define primitives-key "scheme.primitives")

;; /**
;;  * A library, or the program, as the build sees it.
;;  * @property {string|boolean} key - The library's key, `scheme.core`, or #f
;;  *   for the program.
;;  * @property {list|boolean} name - The library's name, as strings, or #f.
;;  * @property {object} env - Its environment, as the build made it.
;;  * @property {list} imports - What each name it imports came from, (local
;;  *   from-key . external), the latest import of a name first
;;  *   (`imported-variables`).
;;  * @property {list} exports - Each name it exports, (external . internal).
;;  * @property {list} items - Its items, in order.
;;  */
(define-record-type unit
  (make-unit key name env imports exports items)
  unit?
  (key unit-key)
  (name unit-name)
  (env unit-env)
  (imports unit-imports)
  (exports unit-exports)
  (items unit-items))

;; /**
;;  * A library's key from its name as an import set gives it, its parts
;;  * symbols or numbers.
;;  * @param {list} name - The name.
;;  * @returns {string}
;;  */
(define (name-key name)
  (library-key (map (lambda (part) (if (symbol? part) (symbol->string part) (number->string part))) name)))

;; /**
;;  * The variables some import sets bind, as `import-into!` binds them, each
;;  * as (local from-key . external): every variable each set's library
;;  * exports, under the name the set's filters give it.
;;  * @param {list} specs - The import sets, parsed, in order.
;;  * @returns {list} Latest first, so that `assq` finds the binding that
;;  *   stands.
;;  */
(define (imported-variables specs)
  (fold (lambda (spec bound)
          (let ((key (name-key (import-set-library-name spec))))
            (fold (lambda (export bound)
                    (let ((local (imported-name (car export) (import-set-steps spec))))
                      (if local (cons (cons local (cons key (car export))) bound) bound)))
                  bound
                  (library-variables key))))
        '()
        specs))

;; /**
;;  * A library loaded, as a unit: its imports and exports from its
;;  * definition, and its items from the forms its loading ran.
;;  * @param {procedure} read-source - A `source-reader`.
;;  * @param {list} loaded - `(name env forms)`: its name, as strings, its
;;  *   environment, and its forms, `(form . core)`.
;;  * @returns {unit}
;;  */
(define (library-unit read-source loaded)
  (let* ((name (car loaded))
         (env (cadr loaded))
         (definition (library-definition read-source name)))
    (if (pair? (library-definition-declaration-files definition))
        (error "ahead: a library that includes library declarations is not supported yet" name))
    (make-unit (library-key name) name env
               (imported-variables (library-definition-imports definition))
               (map (lambda (spec) (cons (cdr spec) (car spec))) (library-definition-exports definition))
               (map (lambda (spec) (compile-item spec env))
                    (append-map (lambda (noted) (top-level-items (cdr noted))) (caddr loaded))))))

;; /**
;;  * The program, as a unit. The names its forms define are bound, in the
;;  * build's environment, to a placeholder before its code is generated, since
;;  * its forms are not run: the compiler expands a primitive inline only where
;;  * the environment binds the name to the primitive, and the program may
;;  * define one of the same name. The procedures it defines for good
;;  * (`unit-procedures`) the compiler may write a call of as the body.
;;  * @param {list} imports - Its import sets, parsed.
;;  * @param {object} env - Its environment.
;;  * @param {list} cores - Its forms after the imports, expanded.
;;  * @returns {unit}
;;  */
(define (program-unit imports env cores)
  (let ((specs (append-map top-level-items cores)))
    (for-each (lambda (spec) (if (cadr spec) (%environment-define! env (cadr spec) #f))) specs)
    (make-unit #f #f env (imported-variables imports) '()
               (parameterize ((ahead-procedures (cons env (unit-procedures cores))))
                 (map (lambda (spec) (compile-item spec env)) specs)))))

;; /**
;;  * Whether a unit defines a name with an item of its own.
;;  * @param {unit} unit - The unit.
;;  * @param {symbol} name - The name.
;;  * @returns {boolean}
;;  */
(define (unit-defines? unit name)
  (any (lambda (item) (eq? (item-name item) name)) (unit-items unit)))

;; ---------------------------------------------------------------------------
;; Primitives a library of the system's does the work of
;; ---------------------------------------------------------------------------
;;
;; A few primitives a program compiled ahead of time cannot have as they are.
;; `%read` is a door into a library the library system's seed loads for
;; itself, on its own interpreter -- the reader -- and such a program has no
;; seed; `dynamic-wind` keeps its winds, and `with-exception-handler` its
;; handlers, as frames of the interpreter's, and such a program has no
;; interpreter. Such a primitive is a library's
;; procedure, compiled with the program instead: a program that reaches one
;; has the library loaded and compiled as its imports are, and the runtime
;; binds the primitive's name to the procedure, among the primitives, once the
;; library has loaded. A control global among them is an ordinary procedure
;; there, which the program's code calls as it calls any other
;; (`compile-item`).

;; /**
;;  * Each such primitive, the library whose procedure does its whole work, and
;;  * the procedure: `%read` is `read-from-port`, which checks the port too;
;;  * `dynamic-wind` is (scheme-js winds)'s, which keeps the winds in the
;;  * runtime's list (src/core/scheme/winds.scm); and the handlers and the
;;  * raises that call them are (scheme-js handlers)'s, which keep the
;;  * handlers so (src/core/scheme/handlers.scm). `error`, whose raise reaches
;;  * compiled code as a JavaScript throw, as a primitive's error does, needs
;;  * none: the driver hands it to that `raise`.
;;  */
(define library-primitives
  '((%read ("scheme-js" "reader") read-from-port)
    (dynamic-wind ("scheme-js" "winds") dynamic-wind)
    (with-exception-handler ("scheme-js" "handlers") with-exception-handler)
    (raise ("scheme-js" "handlers") raise)
    (raise-continuable ("scheme-js" "handlers") raise-continuable)))

;; ---------------------------------------------------------------------------
;; Where a name is bound
;; ---------------------------------------------------------------------------

;; /**
;;  * The units of a build, the program last, the names of the runtime's
;;  * primitives, as the build's registry has them, and where each item runs in
;;  * the program's load.
;;  * @property {list} units - The units, in the order they load.
;;  * @property {list} primitive-names - The primitives', as symbols.
;;  * @property {list} positions - Each `(item . position)` (`item-positions`).
;;  */
(define-record-type world
  (make-world units primitive-names positions)
  world?
  (units world-units)
  (primitive-names world-primitive-names)
  (positions world-positions))

;; /**
;;  * Each item of some units, numbered in the order the items run as the
;;  * program loads: each unit's in order, the units in the order they load.
;;  * @param {list} units - The units, in the order they load.
;;  * @returns {list} Each `(item . position)`.
;;  */
(define (item-positions units)
  (let ((items (append-map unit-items units)))
    (map cons items (iota (length items)))))

;; /**
;;  * Where an item runs in the program's load.
;;  * @param {world} world - The build's units.
;;  * @param {item} item - The item.
;;  * @returns {integer}
;;  */
(define (item-position world item)
  (cdr (assq item (world-positions world))))

;; /**
;;  * Where in the program's load a unit's first definition of a name runs, or
;;  * #f if it defines none.
;;  * @param {world} world - The build's units.
;;  * @param {unit} unit - The unit.
;;  * @param {symbol} name - The name.
;;  * @returns {integer|boolean}
;;  */
(define (definition-position world unit name)
  (let ((defining (find (lambda (item) (eq? (item-name item) name)) (unit-items unit))))
    (and defining (item-position world defining))))

;; /**
;;  * The unit of a library, by its key.
;;  * @param {world} world - The build's units.
;;  * @param {string} key - The key.
;;  * @returns {unit|boolean}
;;  */
(define (unit-by-key world key)
  (find (lambda (unit) (equal? (unit-key unit) key)) (world-units world)))

;; /**
;;  * The unit of a library, by its environment.
;;  * @param {world} world - The build's units.
;;  * @param {object} env - The environment.
;;  * @returns {unit|boolean}
;;  */
(define (unit-by-env world env)
  (find (lambda (unit) (eq? (unit-env unit) env)) (world-units world)))

;; /**
;;  * What binds a primitive's name: `(supplied name key procedure)`, where a
;;  * library of the system's does the primitive's work and the build has
;;  * loaded it (`library-primitives`); else `(primitive name)`.
;;  * @param {world} world - The build's units.
;;  * @param {symbol} name - The primitive's name.
;;  * @returns {list}
;;  */
(define (primitive-binding world name)
  (let* ((supplier (assq name library-primitives))
         (key (and supplier (library-key (cadr supplier)))))
    (if (and key (unit-by-key world key))
        (list 'supplied name key (caddr supplier))
        (list 'primitive name))))

;; /**
;;  * What binds a name in a unit where the unit's own definitions do not: an
;;  * import, as `(item key name)`, the item of the unit of that key that
;;  * defined what it imported, through every library that re-exported it, or
;;  * `(primitive name)` or `(supplied ...)` (`primitive-binding`); else, the
;;  * name not imported, the primitive of that name, which the runtime's
;;  * environment of primitives, inside which every unit's is, binds; or #f,
;;  * nowhere the build can see, as a JavaScript global is.
;;  * @param {world} world - The build's units.
;;  * @param {unit} unit - The unit.
;;  * @param {symbol} name - The name.
;;  * @returns {list|boolean}
;;  */
(define (outside-binding world unit name)
  (cond ((assq name (unit-imports unit))
         => (lambda (entry)
              (let ((from (cadr entry))
                    (external (cddr entry)))
                (if (string=? from primitives-key)
                    (primitive-binding world external)
                    (let* ((exporter (unit-by-key world from))
                           (internal (assq external (unit-exports exporter))))
                      (and internal (binding-of world exporter (cdr internal))))))))
        ((memq name (world-primitive-names world)) (primitive-binding world name))
        (else #f)))

;; /**
;;  * What binds a name in a unit once it has loaded, which is what it exports:
;;  * its own definition, if it has one, else what binds it outside
;;  * (`outside-binding`).
;;  * @param {world} world - The build's units.
;;  * @param {unit} unit - The unit.
;;  * @param {symbol} name - The name.
;;  * @returns {list|boolean}
;;  */
(define (binding-of world unit name)
  (if (unit-defines? unit name)
      (list 'item (unit-key unit) name)
      (outside-binding world unit name)))

;; /**
;;  * The bindings a read of a name in a unit's code can find, made at a point
;;  * in the program's load: the unit's own definition, if it has one, which
;;  * every read after it finds; and, a read made before the definition has
;;  * run, or where the unit has none, what binds the name outside -- an import
;;  * a program's form reads before the program defines the name itself, as the
;;  * interpreter lets it.
;;  * @param {world} world - The build's units.
;;  * @param {unit} unit - The unit.
;;  * @param {symbol} name - The name.
;;  * @param {integer} position - Where in the load the read is made.
;;  * @returns {list}
;;  */
(define (bindings-at world unit name position)
  (let ((defined (definition-position world unit name))
        (outside (outside-binding world unit name)))
    (append (if defined (list (list 'item (unit-key unit) name)) '())
            (if (and outside (or (not defined) (<= position defined))) (list outside) '()))))

;; ---------------------------------------------------------------------------
;; What the program reaches
;; ---------------------------------------------------------------------------

;; /**
;;  * The names a piece of code refers to, each where it reads it: `(env .
;;  * name)`, the environment of the unit it is in, or of the library whose own
;;  * binding a library's macro had it read (`generated-library-globals`).
;;  * @param {generated} code - The code.
;;  * @returns {list}
;;  */
(define (references code)
  (map (lambda (global)
         (let ((library (assq global (generated-library-globals code))))
           (if library
               (cons (cddr library) (cadr library))
               (cons (generated-env code) global))))
       (generated-globals code)))

;; /**
;;  * What a program reaches.
;;  * @property {list} items - The items reached, each `(unit . item)`.
;;  * @property {list} needs - Each binding a unit's reached code finds for a
;;  *   name it reads, `(unit name . binding)` (`bindings-at`).
;;  */
(define-record-type reach
  (make-reach items needs)
  reach?
  (items reach-items)
  (needs reach-needs))

;; /**
;;  * Whether an item is reached.
;;  * @param {reach} reach - What is reached.
;;  * @param {item} item - The item.
;;  * @returns {boolean}
;;  */
(define (reached? reach item)
  (any (lambda (entry) (eq? (cdr entry) item)) (reach-items reach)))

;; /**
;;  * The items a binding is made by, other than those already reached: each
;;  * of the defining unit's items that defines the name, a later one
;;  * redefining it too -- for a primitive a library's procedure supplies, the
;;  * procedure's.
;;  * @param {world} world - The build's units.
;;  * @param {list} binding - The binding (`bindings-at`).
;;  * @param {list} reached - The items reached so far, each `(unit . item)`.
;;  * @returns {list} Each `(unit . item)`.
;;  */
(define (items-making world binding reached)
  (define (defining key name)
    (let ((unit (unit-by-key world key)))
      (filter-map (lambda (item)
                    (and (eq? (item-name item) name)
                         (not (any (lambda (entry) (eq? (cdr entry) item)) reached))
                         (cons unit item)))
                  (unit-items unit))))
  (case (car binding)
    ((item) (defining (cadr binding) (caddr binding)))
    ((supplied) (defining (caddr binding) (cadddr binding)))
    (else '())))

;; /**
;;  * Whether two needs are the same: the same binding of the same name in the
;;  * same unit.
;;  * @param {list} a - A need, `(unit name . binding)`.
;;  * @param {list} b - Another.
;;  * @returns {boolean}
;;  */
(define (same-need? a b)
  (and (eq? (car a) (car b)) (eq? (cadr a) (cadr b)) (equal? (cddr a) (cddr b))))

;; /**
;;  * Follows the code from every item that runs as its unit loads -- every
;;  * one but a procedure's definition, which only binds it -- to everything it
;;  * reads, and from that in turn.
;;  *
;;  * Depth first, from each of those items in the order they run, so that a
;;  * piece of code is first followed from the earliest point in the load that
;;  * reaches it, and each name it reads is found as it is there
;;  * (`bindings-at`): a later read can only find the unit's own definition,
;;  * which every read reaches.
;;  * @param {world} world - The build's units.
;;  * @returns {reach}
;;  */
(define (follow world)
  (let ((roots (append-map (lambda (unit)
                             (filter-map (lambda (item)
                                           (and (not (eq? (item-kind item) 'procedure)) (cons unit item)))
                                         (unit-items unit)))
                           (world-units world))))
    (let loop ((pending roots) (position 0) (items roots) (needs '()))
      (if (null? pending)
          (make-reach (reverse items) (reverse needs))
          (let* ((item (cdar pending))
                 (position (if (eq? (item-kind item) 'procedure) position (item-position world item))))
            (if (not (generated? (item-code item)))
                (loop (cdr pending) position items needs)
                (let walk ((refs (references (item-code item))) (pending (cdr pending)) (items items)
                           (needs needs))
                  (if (null? refs)
                      (loop pending position items needs)
                      (let* ((unit (unit-by-env world (caar refs)))
                             (name (cdar refs))
                             (new (if unit
                                      (filter (lambda (need) (not (any (lambda (n) (same-need? n need)) needs)))
                                              (map (lambda (binding) (cons unit (cons name binding)))
                                                   (bindings-at world unit name position)))
                                      '()))
                             (found (fold (lambda (need found)
                                            (append found (items-making world (cddr need) (append found items))))
                                          '()
                                          new)))
                        (walk (cdr refs) (append found pending) (append (reverse found) items)
                              (append (reverse new) needs)))))))))))

;; ---------------------------------------------------------------------------
;; Refusing
;; ---------------------------------------------------------------------------

;; /**
;;  * Where an item is, for a refusal: its name and its unit's.
;;  * @param {unit} unit - Its unit.
;;  * @param {item} item - The item.
;;  * @returns {string}
;;  */
(define (item-place unit item)
  (string-append (if (item-name item) (symbol->string (item-name item)) "a top-level form")
                 " in " (if (unit-key unit) (string-append "(" (string-join (unit-name unit) " ") ")") "the program")))

;; /**
;;  * Why a program cannot run compiled ahead of time, each as a line: each
;;  * item reached the compiler declined, each constant reached that cannot be
;;  * written down, and each primitive reached that the runtime does not carry.
;;  * @param {reach} reach - What the program reaches.
;;  * @param {list} carried - The names of the primitives the runtime carries.
;;  * @returns {list} The reasons; empty if it can run.
;;  */
(define (refusals reach carried)
  (append
   (filter-map (lambda (entry)
                 (let ((code (item-code (cdr entry))))
                   (cond ((declined? code)
                          (string-append (item-place (car entry) (cdr entry)) " is not compiled: "
                                         (declined-reason code)))
                         ((not (constants-expression (generated-constants code)))
                          (string-append (item-place (car entry) (cdr entry))
                                         " holds a constant that cannot be written down: "
                                         (let ((port (open-output-string)))
                                           (write (find (lambda (c) (not (constant-expression c)))
                                                        (generated-constants code))
                                                  port)
                                           (get-output-string port))))
                         (else #f))))
               (reach-items reach))
   (delete-duplicates
    (filter-map (lambda (binding)
                  (and (eq? (car binding) 'primitive) (not (memq (cadr binding) carried))
                       (string-append "the primitive " (symbol->string (cadr binding))
                                      " is not carried by the runtime of a program compiled ahead of time")))
                (map cddr (reach-needs reach))))))

;; ---------------------------------------------------------------------------
;; The build
;; ---------------------------------------------------------------------------

;; /**
;;  * A program built ahead of time.
;;  * @property {world} world - Its units.
;;  * @property {reach} reach - What it reaches.
;;  * @property {list} refusals - Why it cannot run, if it cannot (`refusals`).
;;  */
(define-record-type program-build
  (make-program-build world reach refusals)
  program-build?
  (world program-build-world)
  (reach program-build-reach)
  (refusals program-build-refusals))

;; /**
;;  * Builds a program ahead of time: loads the libraries it imports from
;;  * their source, in a registry of the build's own, expands its forms, and
;;  * compiles every form that runs.
;;  * @param {list} forms - The program's forms, as read.
;;  * @param {procedure} read-source - A `source-reader` of the libraries'
;;  *   files.
;;  * @returns {program-build}
;;  */
(define (build-program forms read-source)
  (let ((imports (map parse-import-set (car (program-parts forms))))
        (loaded '()))
    ;; The libraries loaded since this was last asked, in the order they
    ;; loaded, which it forgets.
    (define (take-loaded!)
      (let ((taken (reverse loaded)))
        (set! loaded '())
        taken))
    (if (null? imports)
        (make-program-build #f #f
                            '("a program compiled ahead of time begins with the import declarations of the libraries it uses"))
        (with-private-libraries
         (library-resolver read-source)
         (lambda (name env) (set! loaded (cons (list name env (take-noted!)) loaded)))
         (lambda ()
           (for-each (lambda (spec) (load-library (import-set-library-name spec) note!)) imports)
           (let ((expanded (expand-program forms))
                 (primitive-names (map car (library-variables primitives-key))))
             (let ((program (program-unit imports (car expanded) (cdr expanded))))
               ;; Followed again with each library of the system's the program
               ;; is found to reach through a primitive, loaded and compiled
               ;; as its imports are, until it reaches no other.
               (let grow ((libraries '()))
                 (let* ((libraries (append libraries
                                           (map (lambda (l) (library-unit read-source l)) (take-loaded!))))
                        (units (append libraries (list program)))
                        (world (make-world units primitive-names (item-positions units)))
                        (reach (follow world))
                        (wanted (supplying-libraries reach)))
                   (if (null? wanted)
                       (make-program-build world reach (refusals reach (ahead-primitive-names)))
                       (begin
                         (for-each (lambda (name) (load-library (map string->symbol name) note!)) wanted)
                         (grow libraries))))))))))))

;; /**
;;  * The libraries of the system's that do the work of primitives a program
;;  * reaches and that the build has not loaded (`library-primitives`).
;;  * @param {reach} reach - What the program reaches.
;;  * @returns {list} Their names, as strings.
;;  */
(define (supplying-libraries reach)
  (delete-duplicates
   (filter-map (lambda (need)
                 (let ((binding (cddr need)))
                   (and (eq? (car binding) 'primitive)
                        (let ((supplier (assq (cadr binding) library-primitives)))
                          (and supplier (cadr supplier))))))
               (reach-needs reach))))

;; ---------------------------------------------------------------------------
;; Writing it down
;; ---------------------------------------------------------------------------

;; /**
;;  * The bindings a unit imports that its reached code reads, as the text of
;;  * an array of `[local, from, name]`: from the unit whose item defined it, or,
;;  * from `null`, a primitive. A primitive under its own name is not imported:
;;  * the runtime's environment of primitives, which every unit's is inside,
;;  * binds it -- unless the unit defines the name itself. A binding the unit
;;  * also defines is imported where something reads it before the definition
;;  * runs (`bindings-at`), so that the unit's environment binds the name from
;;  * the start and the definition changes that binding, which code that read
;;  * the name holds the cell of; found in the primitives' environment instead,
;;  * it was a binding the definition did not change.
;;  * @param {world} world - The build's units.
;;  * @param {reach} reach - What the program reaches.
;;  * @param {unit} unit - The unit.
;;  * @returns {string}
;;  */
(define (imports-text world reach unit)
  (let ((imports
         (filter-map (lambda (need)
                       (let ((name (cadr need))
                             (binding (cddr need)))
                         (and (eq? (car need) unit)
                              (case (car binding)
                                ((item)
                                 (and (not (equal? (cadr binding) (unit-key unit)))
                                      (string-append "[" (json-string (symbol->string name)) ", "
                                                     (json-string (cadr binding)) ", "
                                                     (json-string (symbol->string (caddr binding))) "]")))
                                ((primitive)
                                 (and (or (not (eq? (cadr binding) name)) (unit-defines? unit name))
                                      (string-append "[" (json-string (symbol->string name)) ", null, "
                                                     (json-string (symbol->string (cadr binding))) "]")))
                                (else #f)))))
                     (reach-needs reach))))
    (string-append "[" (string-join imports ", ") "]")))

;; /**
;;  * The primitives a library of the system's supplies that the program
;;  * reaches, as the text of an array of `[name, key, procedure]`: the runtime
;;  * binds each name, among the primitives, to the procedure of the library of
;;  * that key once the library has loaded.
;;  * @param {reach} reach - What the program reaches.
;;  * @returns {string}
;;  */
(define (supplied-text reach)
  (let ((supplied (delete-duplicates
                   (filter-map (lambda (need)
                                 (let ((binding (cddr need)))
                                   (and (eq? (car binding) 'supplied) (cdr binding))))
                               (reach-needs reach)))))
    (string-append
     "["
     (string-join (map (lambda (entry)
                         (string-append "[" (json-string (symbol->string (car entry))) ", "
                                        (json-string (cadr entry)) ", "
                                        (json-string (symbol->string (caddr entry))) "]"))
                       supplied)
                  ", ")
     "]")))

;; /**
;;  * An item as the text of an object: what it is, the function building its
;;  * constant pool from the constructors the loader gives it, and its code, a
;;  * function of the runtime, the environment and the pool, whose lines carry
;;  * their spans, as `place` resolves them, for the program's source map.
;;  * @param {item} item - The item, compiled, with constants that can be
;;  *   written down.
;;  * @param {procedure} place - From a span to the span the map is to name.
;;  * @returns {list} Pieces (`make-code-piece` in table_writer.scm).
;;  */
(define (item-pieces item place)
  (let ((code (item-code item)))
    (list
     (string-append
      "        {"
      (case (item-kind item)
        ((procedure) (string-append "procedure: " (json-string (symbol->string (item-name item)))))
        ((define) (string-append "define: " (json-string (symbol->string (item-name item)))))
        (else "run: true"))
      ",\n          constants: ({intern, Cons, Char, Flonum, Rational, Complex}) => "
      (constants-expression (generated-constants code))
      ",\n          make: (R, E, K) => {\n")
     (make-code-piece (generated-source code) (map place (generated-spans code)) "            ")
     "\n          }}")))

;; /**
;;  * A unit as the text of an object: its library's name, if it is one, its
;;  * imports, and the items that run as it loads and the procedures reached.
;;  * @param {world} world - The build's units.
;;  * @param {reach} reach - What the program reaches.
;;  * @param {unit} unit - The unit.
;;  * @param {procedure} place - From a span of the unit's code to the span
;;  *   the map is to name.
;;  * @returns {list} Pieces.
;;  */
(define (unit-pieces world reach unit place)
  (append
   (list (string-append
          "    {\n"
          (if (unit-key unit) (string-append "      library: " (json-strings (unit-name unit)) ",\n") "")
          "      imports: " (imports-text world reach unit) ",\n"
          "      items: [\n"))
   (join-pieces (map (lambda (item) (item-pieces item place))
                     (filter (lambda (item) (reached? reach item)) (unit-items unit)))
                ",\n")
   (list "\n      ]\n    }")))

;; /**
;;  * A program built ahead of time as a JavaScript module: its table, which
;;  * `runProgram` in src/compiler/ahead.js runs, and the program's file, which
;;  * a report of a raise nobody handled names (`runMain`). It imports nothing.
;;  * @param {program-build} build - The build, which nothing refused.
;;  * @param {string} source - The program's file, for the banner.
;;  * @returns {string}
;;  */
(define (render-program build source)
  (pieces-text (program-pieces build source (lambda (unit) (lambda (span) span)))))

;; /**
;;  * The pieces of a program's module (`render-program`).
;;  * @param {program-build} build - The build.
;;  * @param {string} source - The program's file.
;;  * @param {procedure} placing - From a unit to how its spans are placed
;;  *   (`unit-pieces`).
;;  * @returns {list} Pieces.
;;  */
(define (program-pieces build source placing)
  (append
   (list (string-append
          "// Auto-generated by scripts/lib/ahead.scm from " source " - do not edit manually\n"
          "//\n"
          "// A program compiled ahead of time, with what it uses of each library: run\n"
          "// it with `runProgram` in src/compiler/ahead.js.\n"
          "\n"
          "export default {\n"
          "  source: " (json-string source) ",\n"
          "  supplied: " (supplied-text (program-build-reach build)) ",\n"
          "  units: [\n"))
   (join-pieces (map (lambda (unit)
                       (unit-pieces (program-build-world build) (program-build-reach build) unit
                                    (placing unit)))
                     (world-units (program-build-world build)))
                ",\n")
   (list "\n  ]\n};\n")))

;; /**
;;  * How the spans of a unit's code are placed in the program's source map:
;;  * each given the path of its file, found as the build found it -- the
;;  * program's own in its directory, a library's beside the library's file,
;;  * as a file it includes is (`source-locator`), and a library whose code is
;;  * in its `define-library` form, which a span names by the library's name,
;;  * as its `.sld`.
;;  * @param {unit} unit - The unit.
;;  * @param {procedure} locate - A `source-locator` of the build's directories.
;;  * @param {string} program - The program's file's path.
;;  * @returns {procedure} From a span, or #f, to the span the map names, or #f.
;;  */
(define (span-placer unit locate program)
  (define (path-of file)
    (if (unit-key unit)
        (let ((beside (library-file-names (unit-name unit))))
          (or (apply locate file beside)
              (apply locate (string-append (last (string-split file "/")) ".sld") beside)))
        program))
  ;; The same span names the lines of one statement, one after another; so
  ;; does the span placed, so that the map writes them as the same place.
  (let ((last-span #f) (last-placed #f))
    (lambda (span)
      (cond ((not span) #f)
            ((eq? span last-span) last-placed)
            (else
             (let* ((file (js-ref span "filename"))
                    (path (and (string? file) (path-of file)))
                    (placed (if path
                                (js-obj "filename" path "line" (js-ref span "line") "column" (js-ref span "column"))
                                span)))
               (set! last-span span)
               (set! last-placed placed)
               placed))))))

;; /**
;;  * Builds a program's file ahead of time: the text of its table, or why it
;;  * cannot run so. What `node repl.js --build` asks, and then makes the table
;;  * one file with the runtime (src/packaging/ahead_bundle.js).
;;  * @param {string} file - The program's file.
;;  * @param {list} dirs - The directories its libraries are read from, in the
;;  *   order they are looked in, the program's own first.
;;  * @returns {object|list} The table's text and its source map, as a
;;  *   JavaScript object `{text, map}` -- the map naming each file by its path
;;  *   and holding its text, for the bundle's map to place the program's code,
;;  *   and the system's, in their Scheme; or the reasons it is refused, a list
;;  *   of strings.
;;  */
(define (build-program-file file dirs)
  (let ((build (build-program (read-program (file-text file) file) (source-reader dirs))))
    (if (pair? (program-build-refusals build))
        (program-build-refusals build)
        (let* ((locate (source-locator dirs))
               (program (string-append (car dirs) "/" (last (string-split file "/"))))
               (pieces (program-pieces build file (lambda (unit) (span-placer unit locate program))))
               (text (pieces-text pieces))
               (map-json (source-map (pieces-spans pieces) 0
                                     (lambda (path) (and (file-exists? path) (file-text path))))))
          (js-obj "text" (if map-json (string-append text "//# sourceMappingURL=table.mjs.map\n") text)
                  "map" (or map-json js-null))))))
