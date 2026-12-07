;; make.scm -- the Scheme-JS compiler as a program of the canonical suite.
;;
;; The compiler is Scheme (src/compiler/), and a large real program, so every
;; Scheme the suite compares can run it: how fast each runs the same compiler
;; on the same input says how much of what the compiler costs us is the
;; compiler and how much is the Scheme running it. This makes the program
;; `sjscompiler` from the compiler's own source:
;;
;;   - `benchmarks/r7rs/src/sjscompiler.scm`: the passes that turn a lambda
;;     into JavaScript -- lowering, lifting, inline expansion, liveness,
;;     scopes and code generation, each file as it is but for its record
;;     types, gathered first (`record-forms`) -- after stand-ins for what they
;;     take from the JavaScript host (`host.scm`), and before the benchmark
;;     around them (`driver.scm`).
;;   - `benchmarks/r7rs/inputs/sjscompiler.data`: its corpus, the procedures of
;;     the lowering pass itself as the expander gives them, and
;;     `inputs/sjscompiler.input`, with what compiling them must give, which
;;     Scheme-JS's own compiler, as it ships, gives.
;;   - `benchmarks/r7rs/glue/sjscompiler/`: for each Scheme, what it needs to
;;     run the program that R7RS-small lacks. The compiler calls procedures of
;;     SRFI 1, 151 and 152. Each Scheme gives them from its own implementation
;;     of those SRFIs, or of others with the same procedures, where it has one;
;;     else from Scheme-JS's, where that is portable Scheme; else from the
;;     SRFI's reference implementation, which is not kept here but fetched
;;     (`benchmarks/r7rs/fetch_references.js`). The harness inserts a Scheme's
;;     glue after the program's import declaration.
;;
;; Run it, from the repository's root, whenever the compiler changes:
;;
;;     node repl.js -I scripts/lib benchmarks/r7rs/sjscompiler/make.scm
;;     (npm run build:sjscompiler)
;;
;; With `--check` it writes nothing, and fails if any file it makes is not
;; what it would make now (tests/unit/sjscompiler_tests.js). Glue that copies
;; from a reference implementation not yet fetched is left unchecked.

(import (scheme base)
        (scheme char)
        (scheme eval)
        (scheme file)
        (scheme process-context)
        (scheme read)
        (scheme write)
        (srfi 1)
        (srfi 152)
        (scheme-js interop)
        (only (scheme primitives) %read-forms)
        (scheme-js compiler)
        (scheme-js expander)
        (scheme-js prebuild))

;; ---------------------------------------------------------------------------
;; What goes in
;; ---------------------------------------------------------------------------

;; The compiler's files the program is made of, in the order its library
;; includes them (src/compiler/compiler.sld): those that turn a lambda into
;; JavaScript.
(define compiler-files '("ir" "lift" "inline" "liveness" "scopes" "emit" "complex" "writes" "raw"))

;; Definitions the passes call from the rest of the compiler, by file.
(define borrowed '(("driver" subforms) ("sourcemap" span-file)
                   ("escape" escape-regions escape-region? rebuilt-region)))

;; The files whose procedures are the corpus.
(define corpus-files '("src/compiler/ir.scm"))

;; Where the benchmark's own parts are, and where what this makes goes.
(define here "benchmarks/r7rs/sjscompiler/")
(define program-file "benchmarks/r7rs/src/sjscompiler.scm")
(define data-file "inputs/sjscompiler.data")
(define input-file "benchmarks/r7rs/inputs/sjscompiler.input")
(define glue-directory "benchmarks/r7rs/glue/sjscompiler/")

;; The SRFIs the compiler imports, as Scheme-JS implements them.
(define srfi-libraries
  '(("(srfi 1)" "src/extras/scheme/1.sld" "src/extras/scheme/list_lib.scm")
    ("(srfi 151)" "src/extras/scheme/151.sld" "src/extras/scheme/bitwise.scm")
    ("(srfi 152)" "src/extras/scheme/152.sld" "src/extras/scheme/string_lib.scm")))

;; The libraries of R7RS-small the program imports, as Scheme-JS declares them.
(define standard-libraries
  '("base" "char" "cxr" "file" "read" "write" "time"))

;; Where SRFI 151's reference implementation is, once fetched
;; (`benchmarks/r7rs/references.json`).
(define reference-files
  '("benchmarks/r7rs/downloads/srfi-151/srfi-151/bitwise-core.scm"
    "benchmarks/r7rs/downloads/srfi-151/srfi-151/bitwise-33.scm"))

;; ---------------------------------------------------------------------------
;; Reading Scheme, and where each form is
;; ---------------------------------------------------------------------------

;; /**
;;  * A top-level form of a file, with the lines it takes, the comment lines
;;  * just above it included.
;;  * @property {*} datum - The form.
;;  * @property {integer} first - Its first line, from 1.
;;  * @property {integer} last - Its last line.
;;  * @property {vector} lines - The file's lines.
;;  */
(define-record-type top-form
  (make-top-form datum first last lines)
  top-form?
  (datum top-form-datum)
  (first top-form-first)
  (last top-form-last)
  (lines top-form-lines))

;; /**
;;  * The first line of a form's text, taking in the comment lines directly
;;  * above it, its documentation.
;;  * @param {vector} lines - The file's lines.
;;  * @param {integer} line - The form's own first line, from 1.
;;  * @returns {integer}
;;  */
(define (with-comments lines line)
  (if (and (> line 1) (string-prefix? ";" (string-trim (vector-ref lines (- line 2)))))
      (with-comments lines (- line 1))
      line))

;; /**
;;  * A file's top-level forms, each with its lines.
;;  * @param {string} path - The file.
;;  * @returns {list} Of `top-form`.
;;  */
(define (read-top-forms path)
  (let* ((text (file-text path))
         (lines (list->vector (string-split text "\n"))))
    (filter-map (lambda (datum)
                  (and (pair? datum)
                       (let ((span (js-ref datum "source")))
                         (make-top-form datum (with-comments lines (js-ref span "line"))
                                        (js-ref span "endLine") lines))))
                (%read-forms text path #f))))

;; /**
;;  * A form's text, as the file has it.
;;  * @param {top-form} form - The form.
;;  * @returns {string}
;;  */
(define (top-form-text form)
  (string-join (vector->list (top-form-lines form) (- (top-form-first form) 1) (top-form-last form)) "\n"))

;; /**
;;  * The names a top-level form defines.
;;  * @param {*} datum - The form.
;;  * @returns {list}
;;  */
(define (defined-names datum)
  (cond ((not (pair? datum)) '())
        ((memq (car datum) '(define define-syntax))
         (let ((target (cadr datum)))
           (list (if (pair? target) (car target) target))))
        ((eq? (car datum) 'define-record-type)
         (let ((constructor (caddr datum)) (predicate (cadddr datum)))
           (append (list (cadr datum))
                   (if (pair? constructor) (list (car constructor)) '())
                   (if (symbol? predicate) (list predicate) '())
                   (append-map cdr (filter pair? (cddddr datum))))))
        ((eq? (car datum) 'begin) (append-map defined-names (cdr datum)))
        (else '())))

;; /**
;;  * The global names a form refers to, read off its expansion: the expander
;;  * renames every local but a definition's inside a body, so a variable it
;;  * leaves as written is a global unless the form defines it somewhere. A
;;  * record type's definition refers to nothing outside it, though its
;;  * expansion leaves its constructor's parameters as written.
;;  * @param {*} datum - The form.
;;  * @returns {list}
;;  */
(define (references datum)
  (if (and (pair? datum) (eq? (car datum) 'define-record-type))
      '()
      (references-in (expand datum))))

;; /**
;;  * The global names an expanded form refers to (`references`).
;;  * @param {*} core - The core form.
;;  * @returns {list}
;;  */
(define (references-in core)
  (let ()
    ;; A lambda is (lambda params rest name body original-params original-rest):
    ;; only its body is code.
    (define (walk x found)
      (cond ((and (pair? x) (eq? (car x) 'lambda) (list? x) (> (length x) 4)) (walk (list-ref x 4) found))
            ((and (pair? x) (memq (car x) '(var set)) (pair? (cdr x)) (symbol? (cadr x)))
             (let ((found (if (string-contains (symbol->string (cadr x)) "_$") found (lset-adjoin eq? found (cadr x)))))
               (if (eq? (car x) 'set) (walk (cddr x) found) found)))
            ((and (pair? x) (eq? (car x) 'lit)) found)
            ((pair? x) (walk (cdr x) (walk (car x) found)))
            (else found)))
    (define (defined x found)
      (cond ((and (pair? x) (eq? (car x) 'lambda) (list? x) (> (length x) 4)) (defined (list-ref x 4) found))
            ((and (pair? x) (eq? (car x) 'define) (pair? (cdr x)) (symbol? (cadr x)))
             (defined (cddr x) (cons (cadr x) found)))
            ((and (pair? x) (eq? (car x) 'lit)) found)
            ((pair? x) (defined (cdr x) (defined (car x) found)))
            (else found)))
    (lset-difference eq? (walk core '()) (defined core '()))))

;; /**
;;  * The forms among some that define some names, and the forms those refer to
;;  * in turn, in the files' order, leaving out what is given otherwise.
;;  * @param {list} names - The names wanted.
;;  * @param {list} forms - Of `top-form`, where they are looked for.
;;  * @param {list} elsewhere - Names given otherwise, whose definitions are not
;;  *   taken even where something taken refers to them.
;;  * @param {string} what - What the forms are, for an error.
;;  * @returns {list} Of `top-form`.
;;  */
(define (definitions-of names forms elsewhere what)
  (define (defines? form wanted)
    (any (lambda (n) (and (memq n wanted) (not (memq n elsewhere)))) (defined-names (top-form-datum form))))
  (for-each (lambda (n)
              (if (not (any (lambda (f) (memq n (defined-names (top-form-datum f)))) forms))
                  (error (string-append what " defines no " (symbol->string n)))))
            names)
  (let loop ((chosen '()) (wanted names))
    (let ((more (filter (lambda (f) (and (not (memq f chosen)) (defines? f wanted))) forms)))
      (if (null? more)
          (filter (lambda (f) (memq f chosen)) forms)
          (loop (append more chosen) (append-map (lambda (f) (references (top-form-datum f))) more))))))

;; /**
;;  * The names a library declares it exports, read from its `.sld`.
;;  * @param {string} path - The declaration's file.
;;  * @returns {list}
;;  */
(define (library-exports path)
  (let ((library (car (%read-forms (file-text path) path #f))))
    (append-map (lambda (spec) (map (lambda (e) (if (pair? e) (caddr e) e)) (cdr spec)))
                (filter (lambda (d) (and (pair? d) (eq? (car d) 'export))) (cddr library)))))

;; ---------------------------------------------------------------------------
;; The program
;; ---------------------------------------------------------------------------

;; /**
;;  * Names as Scheme text, separated by spaces.
;;  * @param {list} names - Symbols.
;;  * @returns {string}
;;  */
(define (names-text names) (string-join (map symbol->string names) " "))

;; Every file's forms, read once.
(define compiler-forms
  (map (lambda (f) (cons f (read-top-forms (string-append "src/compiler/" f ".scm")))) compiler-files))
(define borrowed-forms
  (append-map (lambda (b)
                (definitions-of (cdr b) (read-top-forms (string-append "src/compiler/" (car b) ".scm"))
                                '() (string-append (car b) ".scm")))
              borrowed))
(define host-forms (read-top-forms (string-append here "host.scm")))
(define driver-forms (read-top-forms (string-append here "driver.scm")))

;; Every form of the program but the ones this writes itself.
(define program-forms (append host-forms (append-map cdr compiler-forms) borrowed-forms driver-forms))

;; The tables the compiler keeps for the whole run (host.scm): what it binds
;; at the top level to a new weak table.
(define run-tables
  (filter-map (lambda (f)
                (let ((d (top-form-datum f)))
                  (and (eq? (car d) 'define) (symbol? (cadr d)) (pair? (cddr d))
                       (equal? (caddr d) '(make-weak-table))
                       (cadr d))))
              (append-map cdr compiler-forms)))

;; /**
;;  * `start-tables!`, which the driver calls before each lambda.
;;  * @returns {string}
;;  */
(define (start-tables-text)
  (string-append
   ";; /**\n"
   ";;  * Starts afresh the tables the compiler keeps for the whole run, which in\n"
   ";;  * Scheme-JS lose a lambda's entries once it is compiled (host.scm).\n"
   ";;  */\n"
   "(define (start-tables!)\n"
   (string-join (map (lambda (t) (string-append "  (set! " (symbol->string t) " (make-weak-table))")) run-tables)
                "\n")
   ")"))

;; What the program defines, and what it refers to that it does not.
(define program-defines (cons 'start-tables! (append-map (lambda (f) (defined-names (top-form-datum f))) program-forms)))

;; A name defined twice -- a record type's and a procedure's, say -- is two
;; definitions of one name, which Scheme-JS takes as the second replacing the
;; first and a Scheme that keeps R7RS's rule refuses.
(let ((twice (filter (lambda (n) (> (count (lambda (m) (eq? m n)) program-defines) 1))
                     (delete-duplicates program-defines eq?))))
  (if (pair? twice)
      (error (string-append "the program defines these more than once: " (names-text twice)))))
(define program-free
  (lset-difference eq? (delete-duplicates (append-map (lambda (f) (references (top-form-datum f))) program-forms) eq?)
                   program-defines))

;; What R7RS-small's libraries the program imports give.
(define standard
  (append-map (lambda (l) (library-exports (string-append "src/core/scheme/" l ".sld"))) standard-libraries))

;; Each SRFI the compiler calls, with the procedures of it it calls that
;; R7RS-small does not give: Scheme-JS's SRFI 1 exports `cons` too.
(define srfi-needs
  (map (lambda (library)
         (cons (car library)
               (filter (lambda (n) (and (memq n program-free) (not (memq n standard))))
                       (library-exports (cadr library)))))
       srfi-libraries))
(define needed (append-map cdr srfi-needs))

;; What the program refers to that is neither its own nor an SRFI's must be
;; R7RS-small's -- `run-r7rs-benchmark` and `hide` come from the suite's
;; common.scm.
(let ((suite '(run-r7rs-benchmark hide)))
  (let ((stray (remove (lambda (n) (or (memq n needed) (memq n standard) (memq n suite))) program-free)))
    (if (pair? stray)
        (error (string-append "the program refers to names neither R7RS-small nor an SRFI gives: "
                              (names-text stray))))))

;; The compiler's record types, which the program defines first.
(define record-forms
  (filter (lambda (f) (eq? (car (top-form-datum f)) 'define-record-type)) (append-map cdr compiler-forms)))

;; /**
;;  * A file's text, all of it, but for some of its forms and the comments just
;;  * above them.
;;  * @param {list} forms - The file's forms, as `read-top-forms` gives them.
;;  * @param {list} out - The forms to leave out.
;;  * @returns {string}
;;  */
(define (text-without forms out)
  (let ((lines (top-form-lines (car forms))))
    (let loop ((i (vector-length lines)) (kept '()))
      (if (= i 0)
          (string-join kept "\n")
          (loop (- i 1)
                (if (any (lambda (f) (and (memq f forms) (<= (top-form-first f) i (top-form-last f)))) out)
                    kept
                    (cons (vector-ref lines (- i 1)) kept)))))))

;; /**
;;  * The program's text.
;;  * @returns {string}
;;  */
(define (program-text)
  (define (section title body)
    (string-append ";;; " (make-string 74 #\=) "\n;;; " title "\n;;; " (make-string 74 #\=) "\n\n" body "\n"))
  (define (text-of forms) (string-join (map top-form-text forms) "\n\n"))
  (string-append
   ";;; sjscompiler.scm -- the Scheme-JS compiler, as a program of the canonical suite.\n"
   ";;;\n"
   ";;; Made by benchmarks/r7rs/sjscompiler/make.scm, which says what it is and why:\n"
   ";;; the compiler's passes from src/compiler/, as they are but for their record\n"
   ";;; types, gathered first, between host.scm and driver.scm beside make.scm.\n"
   ";;; Change those, and run `npm run build:sjscompiler`, rather than this file.\n"
   ";;;\n"
   ";;; It compiles to JavaScript the lambdas of " data-file ", the\n"
   ";;; procedures of the compiler's lowering pass, and checks what it generated. What\n"
   ";;; it calls of SRFI 1, 151 and 152 each Scheme gives in glue, which the harness\n"
   ";;; inserts after the import declaration (benchmarks/r7rs/glue/sjscompiler/).\n\n"
   "(import (scheme base) (scheme char) (scheme cxr) (scheme file) (scheme read) (scheme write)\n"
   "        (scheme time))\n\n"
   (section "What the compiler takes from its host (benchmarks/r7rs/sjscompiler/host.scm)"
            (text-of host-forms))
   (section (string-append "The compiler's record types, from the files below. They come first, since Guile's\n"
                           ";;; SRFI 9 makes a record's procedures macros, which code above their definition\n"
                           ";;; takes for variables")
            (text-of record-forms))
   (string-concatenate
    (map (lambda (f)
           (section (string-append "src/compiler/" (car f) ".scm, but for its record types")
                    (text-without (cdr f) record-forms)))
         compiler-forms))
   (section "From the rest of the compiler: src/compiler/driver.scm and sourcemap.scm"
            (text-of borrowed-forms))
   (section "The benchmark (benchmarks/r7rs/sjscompiler/driver.scm)"
            (string-append (start-tables-text) "\n\n" (text-of driver-forms)))))

;; ---------------------------------------------------------------------------
;; The corpus
;; ---------------------------------------------------------------------------

;; /**
;;  * Whether a core form is data every Scheme reads back the same, and the
;;  * compiler writes the same in every Scheme: no library's environment, which
;;  * is a JavaScript object, and no inexact number, which the compiler writes
;;  * with `number->string`, whose digits R7RS leaves to the implementation.
;;  * @param {*} x - The form, or a part of it.
;;  * @returns {boolean}
;;  */
(define (portable-datum? x)
  (cond ((pair? x) (and (not (eq? (car x) 'library-var)) (portable-datum? (car x)) (portable-datum? (cdr x))))
        ((vector? x) (every portable-datum? (vector->list x)))
        ((number? x) (exact? x))
        (else (or (symbol? x) (string? x) (char? x) (boolean? x) (null? x) (bytevector? x)))))

;; /**
;;  * The lambdas a file defines procedures with, as the compiler is given
;;  * them: each top-level `(define name (lambda ...))` expanded. Those that
;;  * are not portable data, or that Scheme-JS's compiler would not compile --
;;  * its lowering refuses them, or they name a control global, which its
;;  * driver declines (`lowering-decline` in src/compiler/driver.scm) -- are
;;  * left out.
;;  * @param {string} path - The file.
;;  * @returns {list} Each (name lambda).
;;  */
(define (file-entries path)
  (filter-map
   (lambda (form)
     (let ((core (expand (top-form-datum form))))
       (and (pair? core) (eq? (car core) 'define) (pair? (caddr core)) (eq? (car (caddr core)) 'lambda)
            (portable-datum? (caddr core))
            (let ((lowered (lower-lambda (caddr core))))
              (and (not (js-undefined? (js-ref lowered "ir")))
                   (not (any (lambda (g) (memq g control-globals)) (js-ref lowered "globals")))
                   (list (symbol->string (cadr core)) (caddr core)))))))
   (read-top-forms path)))

;; The corpus as written, one entry a line, and as every Scheme reads it back.
(define corpus-text
  (let ((out (open-output-string)))
    (write-string "(\n" out)
    (for-each (lambda (entry) (write entry out) (newline out)) (append-map file-entries corpus-files))
    (write-string ")\n" out)
    (get-output-string out)))
(define corpus (read (open-input-string corpus-text)))

;; /**
;;  * What Scheme-JS's own compiler, as it ships, generates for an entry of the
;;  * corpus, as `compile-entry` in driver.scm asks it.
;;  * @param {list} entry - (name lambda).
;;  * @returns {string}
;;  */
(define (generated entry)
  (let* ((lowered (lower-lambda (cadr entry)))
         (globals (js-ref lowered "globals")))
    (car (generate-unit (js-ref lowered "ir") globals (js-ref lowered "library-globals") (car entry)
                        (filter (lambda (g) (memq g (inline-expansion-names))) globals)))))

;; `digest` from driver.scm, so that what the program checks is computed here
;; by the same code.
(define digest
  (let ((d (top-form-datum (car (definitions-of '(digest) driver-forms '() "driver.scm")))))
    (eval `(lambda ,(cdadr d) ,@(cddr d)) (environment '(scheme base) '(scheme char)))))

(define expected (digest (map generated corpus)))

;; What the check must allow -- temporaries numbered and declared in another
;; order, and base 16's digits in another case -- and a difference it must not.
(let ((first (digest '("let $t0, $t1; $t0 = R.f(n); $t1 = K[2];" "a_3f")))
      (reordered (digest '("let $t0, $t1; $t1 = R.f(n); $t0 = K[12];" "a_3F")))
      (other (digest '("let $t0, $t1; $t0 = R.g(n); $t1 = K[2];" "a_3f"))))
  (if (not (equal? first reordered)) (error "the program's check tells apart what R7RS leaves open"))
  (if (equal? first other) (error "the program's check misses a difference in what was generated")))

;; ---------------------------------------------------------------------------
;; Each Scheme's glue
;; ---------------------------------------------------------------------------
;;
;; For each Scheme, by the name its columns share in benchmarks/lib/r7rs_columns.js:
;;
;;   - `builtin`: the procedures it has with no import;
;;   - `head`: what its glue begins with, the imports of its own SRFI
;;     libraries and any adapter where only a name or an argument's place
;;     differs, and `supplies`, the procedures that gives;
;;   - `reference`: those taken from SRFI 151's reference implementation, as
;;     Scheme-JS's are JavaScript primitives;
;;
;; and every other procedure it needs is Scheme-JS's. What each Scheme has was
;; found by asking it, 2026-10-14.

(define srfi-1-needed (cdr (assoc "(srfi 1)" srfi-needs)))
(define srfi-151-needed (cdr (assoc "(srfi 151)" srfi-needs)))
(define srfi-152-needed (cdr (assoc "(srfi 152)" srfi-needs)))

;; /**
;;  * An import set of only some names of a library.
;;  * @param {string} library - The library's name, as text.
;;  * @param {list} names - The names.
;;  * @returns {string}
;;  */
(define (only-set library names) (string-append "(only " library " " (names-text names) ")"))

;; Gambit's compiler, unlike its interpreter, has no `let-values` or
;; `let*-values` (asked 2026-11-28, Gambit 4.9.8): it compiles either as a
;; call to an unbound variable, which fails when it runs. Both are given here
;; by its `receive`; `let-values` only with one binding, where it and
;; `let*-values` agree, so that a use with more fails to expand rather than
;; take `let*-values`'s scope.
(define gambit-multiple-values
  (string-append
   "(define-syntax let-values\n"
   "  (syntax-rules ()\n"
   "    ((_ ((formals expression)) body ...) (receive formals expression body ...))))\n"
   "(define-syntax let*-values\n"
   "  (syntax-rules ()\n"
   "    ((_ () body ...) (let () body ...))\n"
   "    ((_ ((formals expression) binding ...) body ...)\n"
   "     (receive formals expression (let*-values (binding ...) body ...)))))"))

(define schemes
  `((scheme-js
     "Scheme-JS, in every configuration but main's interpreter: its own SRFI 1, 151 and 152"
     (builtin)
     (head ,(string-append "(import " (only-set "(srfi 1)" srfi-1-needed) "\n        "
                           (only-set "(srfi 151)" srfi-151-needed) "\n        "
                           (only-set "(srfi 152)" srfi-152-needed) ")"))
     (supplies ,@needed)
     (reference))
    (main
     "main's interpreter, from before the compiler, which has none of the three SRFIs"
     (builtin)
     (head)
     (supplies)
     (reference bitwise-not bitwise-and bitwise-ior arithmetic-shift bit-set?))
    (gambit
     ,(string-append "Gambit's interpreter and Gambit compiled to JavaScript: its own SRFI 1 and SRFI 13's "
                     "string procedures, and SRFI 151's built in. It has no SRFI 152, and SRFI 13 has no "
                     "string-contains-right, so that one is Scheme-JS's. Its compiler has no let-values "
                     "or let*-values, so those are given by its receive")
     (builtin ,@srfi-151-needed)
     (head ,(string-append "(import " (only-set "(srfi 1)" srfi-1-needed) "\n        "
                           "(only (srfi 13) string-concatenate-reverse string-every string-join))")
           ,gambit-multiple-values)
     (supplies ,@srfi-1-needed string-concatenate-reverse string-every string-join)
     (reference))
    (gambit-c
     ,(string-append "Gambit compiled to C: what of SRFI 1 and 151 Gambit has built in, the rest Scheme-JS's. "
                     "Its executables, as the harness builds them, cannot load its SRFI libraries: one "
                     "that imports one stops before it starts. Its compiler has no let-values or "
                     "let*-values, so those are given by its receive")
     (builtin cons* drop filter fold iota last remove ,@srfi-151-needed)
     (head ,gambit-multiple-values)
     (supplies)
     (reference))
    (racket
     ,(string-append "Racket: its bitwise operations, SRFI 60's bit-set? and SRFI 13's string-every. Its "
                     "SRFI 1, and SRFI 13's procedures of lists, take Racket's immutable pairs, and the "
                     "pairs of its R7RS are mutable, so those are Scheme-JS's")
     (builtin)
     (head ,(string-append "(import (only (srfi 13) string-every)\n        "
                           "(only (racket base) bitwise-and bitwise-ior bitwise-not arithmetic-shift)\n        "
                           "(only (srfi 60) bit-set?))"))
     (supplies string-every bitwise-and bitwise-ior bitwise-not arithmetic-shift bit-set?)
     (reference))
    (chez
     "Chez Scheme, which has no SRFIs: R6RS's bitwise operations, the rest Scheme-JS's"
     (builtin bitwise-and bitwise-ior bitwise-not)
     (head "(define arithmetic-shift bitwise-arithmetic-shift)"
           "(define (bit-set? index n) (bitwise-bit-set? n index))")
     (supplies arithmetic-shift bit-set?)
     (reference))
    (chibi
     ,(string-append "Chibi: its own SRFI 1 and 151, and SRFI 130's string procedures, whose "
                     "string-contains-right gives a cursor. Its string-every answers #f whenever it is "
                     "given a start, so that one is Scheme-JS's")
     (builtin)
     (head ,(string-append "(import " (only-set "(srfi 1)" srfi-1-needed) "\n        "
                           (only-set "(srfi 151)" srfi-151-needed) "\n        "
                           "(only (srfi 130) string-concatenate-reverse string-join string-cursor->index)\n        "
                           "(rename (only (srfi 130) string-contains-right)\n"
                           "                (string-contains-right srfi-130-string-contains-right)))")
           "(define (string-contains-right s1 s2)\n  (let ((cursor (srfi-130-string-contains-right s1 s2)))\n    (and cursor (string-cursor->index s1 cursor))))")
     (supplies ,@srfi-1-needed ,@srfi-151-needed string-concatenate-reverse string-join string-contains-right)
     (reference))
    (guile
     "Guile: its own SRFI 1, 13 and 60, and arithmetic-shift from upstream's prelude"
     (builtin arithmetic-shift)
     (head ,(string-append "(use-modules ((srfi srfi-1) #:select (" (names-text srfi-1-needed) "))\n"
                           "             ((srfi srfi-13) #:select (string-concatenate-reverse string-every string-join))\n"
                           "             ((srfi srfi-60) #:select (bitwise-and bitwise-ior bitwise-not bit-set?)))"))
     (supplies ,@srfi-1-needed string-concatenate-reverse string-every string-join
               bitwise-and bitwise-ior bitwise-not bit-set?)
     (reference))
    (kawa
     ,(string-append "Kawa: its own SRFI 1, and bitwise and string procedures built in. Its "
                     "string-contains-right reads past the start of a string shorter than what it looks "
                     "for, so that one is Scheme-JS's")
     (builtin bitwise-and bitwise-ior bitwise-not arithmetic-shift string-concatenate-reverse string-every
              string-join)
     (head ,(string-append "(import " (only-set "(srfi 1)" srfi-1-needed) ")")
           "(define (bit-set? index n) (bitwise-bit-set? n index))")
     (supplies ,@srfi-1-needed bit-set?)
     (reference))
    (hoot
     ,(string-append "Hoot: its SRFI 13's string procedures and some of SRFI 60's bitwise operations. "
                     "It has no SRFI 1, and its string-every is syntax, not a procedure, so those are "
                     "Scheme-JS's. Its bit-set? answers the bit's value, 0, which is true, for a clear bit, "
                     "and its bitwise-and of a bignum and a negative fixnum answers 0, so those two are "
                     "the reference's")
     (builtin)
     (head ,(string-append "(import (only (srfi srfi-13) string-concatenate-reverse string-join)\n"
                           "        (only (srfi srfi-60) bitwise-ior bitwise-not arithmetic-shift))"))
     (supplies string-concatenate-reverse string-join bitwise-ior bitwise-not arithmetic-shift)
     (reference bitwise-and bit-set?))
    (biwascheme
     "BiwaScheme: what it has built in, which includes no arithmetic-shift or bit-set?"
     (builtin cons* filter find iota remove bitwise-and bitwise-ior bitwise-not string-join)
     (head)
     (supplies)
     (reference arithmetic-shift bit-set?))
    (lips
     "LIPS: what it has built in, which includes no bitwise operations"
     (builtin drop every filter find fold string-join)
     (head)
     (supplies)
     (reference bitwise-not bitwise-and bitwise-ior arithmetic-shift bit-set?))))

;; Scheme-JS's definitions of the SRFIs' procedures, and the reference's.
(define ours-forms (append-map (lambda (l) (read-top-forms (caddr l))) srfi-libraries))

;; /**
;;  * Definitions with each name defined once: Scheme-JS's SRFI libraries each
;;  * have their own copy of a helper or two, the same code, and a second copy
;;  * is left out. Two that differ are an error.
;;  * @param {list} forms - Of `top-form`.
;;  * @returns {list}
;;  */
(define (once forms)
  (let loop ((forms forms) (kept '()))
    (if (null? forms)
        (reverse kept)
        (let* ((form (car forms))
               (names (defined-names (top-form-datum form)))
               (earlier (find (lambda (k) (pair? (lset-intersection eq? names (defined-names (top-form-datum k)))))
                              kept)))
          (cond ((not earlier) (loop (cdr forms) (cons form kept)))
                ((equal? (top-form-datum earlier) (top-form-datum form)) (loop (cdr forms) kept))
                (else (error (string-append "Scheme-JS's SRFIs define " (names-text names) " twice, differently"))))))))

;; /**
;;  * Whether a definition of ours is portable: whether it calls none of
;;  * Scheme-JS's primitives, whose names begin with `%`.
;;  * @param {top-form} form - The definition.
;;  * @returns {boolean}
;;  */
(define (portable-form? form)
  (not (any (lambda (n) (string-prefix? "%" (symbol->string n))) (references (top-form-datum form)))))

;; /**
;;  * A run of a file's lines, as a glue file names it for the harness to copy
;;  * from the fetched reference implementation: `first-last`, from 1.
;;  * @param {top-form} form - The form.
;;  * @returns {string}
;;  */
(define (line-range form)
  (string-append (number->string (top-form-first form)) "-" (number->string (top-form-last form))))

;; /**
;;  * The lines of a reference file before its first form: its copyright notice,
;;  * which its license asks every copy to carry, and the harness copies with
;;  * the code it takes.
;;  * @param {list} forms - The file's forms, as `read-top-forms` gives them.
;;  * @returns {string} A range, as `line-range` writes one.
;;  */
(define (notice-range forms)
  (string-append "1-" (number->string (- (apply min (map top-form-first forms)) 1))))

;; /**
;;  * One Scheme's glue.
;;  * @param {list} scheme - Its entry in `schemes`.
;;  * @returns {string}
;;  */
(define (glue-text scheme)
  (let* ((field (lambda (name) (cdr (assq name (cddr scheme)))))
         (builtin (field 'builtin))
         (supplied (field 'supplies))
         (reference (field 'reference))
         (ours (remove (lambda (n) (or (memq n builtin) (memq n supplied) (memq n reference))) needed))
         (given (append builtin supplied reference ours))
         (ours-taken (once (definitions-of ours ours-forms (append builtin supplied reference) "Scheme-JS's SRFIs")))
         (reference-forms (if (null? reference)
                              '()
                              (map (lambda (path) (cons path (read-top-forms path))) reference-files)))
         (reference-taken
          (map (lambda (file)
                 (cons (car file)
                       (definitions-of (filter (lambda (n) (any (lambda (f) (memq n (defined-names (top-form-datum f))))
                                                                (cdr file)))
                                               reference)
                                       (cdr file) (append builtin supplied ours) (car file))))
               reference-forms))
         (defines (append (append-map (lambda (f) (defined-names (top-form-datum f))) ours-taken)
                          (append-map (lambda (r) (append-map (lambda (f) (defined-names (top-form-datum f))) (cdr r)))
                                      reference-taken))))
    (for-each (lambda (n)
                (if (not (= 1 (count (lambda (m) (eq? m n)) given)))
                    (error (string-append "for " (symbol->string (car scheme)) ", " (symbol->string n)
                                          " is given other than once"))))
              needed)
    (for-each (lambda (f)
                (if (not (portable-form? f))
                    (error (string-append "for " (symbol->string (car scheme)) ", Scheme-JS's "
                                          (names-text (defined-names (top-form-datum f)))
                                          " calls its primitives: take it from the reference"))))
              ours-taken)
    (let ((clash (filter (lambda (n) (memq n program-defines)) defines)))
      (if (pair? clash)
          (error (string-append "for " (symbol->string (car scheme)) ", the glue defines what the program does: "
                                (names-text clash)))))
    (string-append
     ";;; " (symbol->string (car scheme)) ".scm -- what sjscompiler.scm needs that R7RS-small lacks, for\n"
     ";;; " (cadr scheme) ".\n"
     ";;;\n"
     ";;; Made by benchmarks/r7rs/sjscompiler/make.scm, which says where each\n"
     ";;; procedure comes from and why. The harness inserts it after the program's\n"
     ";;; import declaration.\n"
     (if (null? (field 'head)) "" (string-append "\n" (string-join (field 'head) "\n") "\n"))
     (if (null? ours-taken)
         ""
         (string-append "\n;; " (names-text ours) ":\n;; Scheme-JS's, from src/extras/scheme/.\n\n"
                        (string-join (map top-form-text ours-taken) "\n\n") "\n"))
     (if (null? reference)
         ""
         (string-append
          "\n;; " (names-text reference) ":\n"
          ";; SRFI 151's reference implementation, copied in by the harness from the\n"
          ";; files benchmarks/r7rs/fetch_references.js fetches.\n"
          (string-concatenate
           (map (lambda (r)
                  (if (null? (cdr r))
                      ""
                      (string-append ";;@reference srfi-151 "
                                     (substring (car r) (string-length "benchmarks/r7rs/downloads/srfi-151/")
                                                (string-length (car r)))
                                     " " (notice-range (cdr (assoc (car r) reference-forms)))
                                     " " (string-join (map line-range (cdr r)) " ") "\n")))
                reference-taken)))))))

;; ---------------------------------------------------------------------------
;; Writing it all
;; ---------------------------------------------------------------------------

;; Whether this run only checks (`--check`), and the files it found stale.
(define checking? (member "--check" (command-line)))
(define stale '())

;; /**
;;  * Writes a file, replacing what it held; or, checking, notes it stale if it
;;  * does not hold that.
;;  * @param {string} path - The file.
;;  * @param {string} text - What it is to hold.
;;  */
(define (write-file path text)
  (let ((fs (js-invoke process "getBuiltinModule" "node:fs")))
    (if checking?
        (if (not (and (file-exists? path) (string=? (file-text path) text)))
            (set! stale (cons path stale)))
        (js-invoke fs "writeFileSync" path text))))

;; /**
;;  * Whether a Scheme's glue can be made here: it copies from no reference
;;  * implementation, or the one it copies from is fetched.
;;  * @param {list} scheme - Its entry in `schemes`.
;;  * @returns {boolean}
;;  */
(define (glue-makeable? scheme)
  (or (null? (cdr (assq 'reference (cddr scheme)))) (every file-exists? reference-files)))

(write-file program-file (program-text))
(write-file (string-append "benchmarks/r7rs/" data-file)
            (string-append
             ";;; The corpus of sjscompiler.scm: each procedure of src/compiler/ir.scm, the\n"
             ";;; compiler's lowering pass, as (name lambda), the lambda as the expander's core\n"
             ";;; form. Made by benchmarks/r7rs/sjscompiler/make.scm.\n"
             corpus-text))
(write-file input-file
            (string-append
             ";;; sjscompiler: the count, the file of the corpus, and what compiling it gives --\n"
             ";;; how many lambdas, how many characters of JavaScript but digits, and a hash of\n"
             ";;; them (`digest` in benchmarks/r7rs/sjscompiler/driver.scm), as Scheme-JS's own\n"
             ";;; compiler gives them. Made by benchmarks/r7rs/sjscompiler/make.scm.\n"
             "1\n"
             (let ((out (open-output-string))) (write data-file out) (get-output-string out)) "\n"
             (let ((out (open-output-string))) (write expected out) (get-output-string out)) "\n"))
(for-each (lambda (scheme)
            (cond ((glue-makeable? scheme)
                   (write-file (string-append glue-directory (symbol->string (car scheme)) ".scm") (glue-text scheme)))
                  (checking? (say "not checked, as SRFI 151's reference implementation is not fetched: "
                                  (symbol->string (car scheme)) ".scm"))
                  (else (error (string-append "the glue for " (symbol->string (car scheme))
                                              " copies from SRFI 151's reference implementation: fetch it with "
                                              "node benchmarks/r7rs/fetch_references.js")))))
          schemes)

(cond ((and checking? (pair? stale))
       (say "sjscompiler is stale; make it again with npm run build:sjscompiler:")
       (for-each (lambda (path) (say "  " path)) (reverse stale))
       (exit 1))
      (checking? (say "sjscompiler is current"))
      (else
       (say "sjscompiler: " (length corpus) " lambdas, " (cadr expected) " characters of JavaScript but digits; "
            (length needed) " SRFI procedures, glue for " (length schemes) " Schemes")
       (for-each (lambda (n) (say "  " (car n) ": " (names-text (cdr n)))) srfi-needs)))
