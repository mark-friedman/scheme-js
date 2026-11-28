;; The library system's Scheme (src/core/scheme/library_system.scm): parsing
;; `define-library` and import sets, the names an import set gives, and the
;; feature requirements `cond-expand` tests.

(import (scheme base)
        (scheme-js library-system))

;; /**
;;  * Whether a feature requirement is met, with the features `r7rs` and
;;  * `scheme-js` and only the library `(present lib)` available.
;;  * @param {*} requirement - The requirement.
;;  * @returns {boolean}
;;  */
(define (met? requirement)
  (requirement-met? requirement '(r7rs scheme-js)
                    (lambda (name) (equal? name '(present lib)))))

(test-group "library system - feature requirements"
  (test "a feature present" #t (met? 'r7rs))
  (test "a feature absent" #f (met? 'chicken))
  (test "and of present features" #t (met? '(and r7rs scheme-js)))
  (test "and with one absent" #f (met? '(and r7rs chicken)))
  (test "and of none" #t (met? '(and)))
  (test "or with one present" #t (met? '(or chicken r7rs)))
  (test "or of none" #f (met? '(or)))
  (test "not of an absent feature" #t (met? '(not chicken)))
  (test "nested" #t (met? '(or (and chicken r7rs) (not (not scheme-js)))))
  (test "a library available" #t (met? '(library (present lib))))
  (test "a library not available" #f (met? '(library (absent lib))))
  (test "an unknown requirement is not met" #f (met? '(frobnicate r7rs)))
  (test-error "not takes one requirement" "not" (met? '(not r7rs scheme-js)))
  (test-error "library takes one name" "library" (met? '(library))))

(test-group "library system - import sets"
  (define (steps spec) (import-set-steps (parse-import-set spec)))
  (define (library spec) (import-set-library-name (parse-import-set spec)))
  (test "a library name alone" '(scheme base) (library '(scheme base)))
  (test "has no filters" '() (steps '(scheme base)))
  (test "a name with a number in it" '(srfi 1) (library '(srfi 1)))
  (test "only" '((only car cdr)) (steps '(only (scheme base) car cdr)))
  (test "except" '((except car)) (steps '(except (scheme base) car)))
  (test "prefix" '((prefix . b:)) (steps '(prefix (scheme base) b:)))
  (test "rename" '((rename (car . first) (cdr . rest))) (steps '(rename (scheme base) (car first) (cdr rest))))
  (test "filters nest, innermost first" '((prefix . p:) (only p:car))
        (steps '(only (prefix (scheme base) p:) p:car)))
  (test "and the library is the innermost set's" '(scheme base)
        (library '(only (prefix (scheme base) p:) p:car)))
  ;; A library may be named by a filter's keyword: it is a filter only when
  ;; what follows the keyword is an import set.
  (test "a library whose name begins with a filter's keyword" '(only lib) (library '(only lib)))
  (test "is not filtered" '() (steps '(only lib))))

(test-group "library system - a program's import declarations"
  (test "the import sets of those it begins with, in order, and the forms after"
        '(((scheme base) (only (scheme write) display)) (display 1) (import (scheme char)))
        (program-parts '((import (scheme base)) (import (only (scheme write) display))
                         (display 1) (import (scheme char)))))
  (test "a program that begins with none has no import sets"
        '(() (define x 1) (import (scheme base)))
        (program-parts '((define x 1) (import (scheme base)))))
  (test "nor has an empty one" '(()) (program-parts '())))

(test-group "library system - the names an import set gives"
  (define (named name spec) (imported-name name (import-set-steps (parse-import-set spec))))
  (test "without filters, every name as it is" 'car (named 'car '(scheme base)))
  (test "only keeps a name listed" 'car (named 'car '(only (scheme base) car)))
  (test "and leaves out one that is not" #f (named 'cdr '(only (scheme base) car)))
  (test "except leaves out a name listed" #f (named 'car '(except (scheme base) car)))
  (test "and keeps one that is not" 'cdr (named 'cdr '(except (scheme base) car)))
  (test "prefix" 'b:car (named 'car '(prefix (scheme base) b:)))
  (test "rename" 'first (named 'car '(rename (scheme base) (car first))))
  (test "rename leaves other names" 'cdr (named 'cdr '(rename (scheme base) (car first))))
  (test "only around prefix names prefixed names" 'p:car (named 'car '(only (prefix (scheme base) p:) p:car)))
  (test "and leaves out the rest" #f (named 'cdr '(only (prefix (scheme base) p:) p:car)))
  (test "prefix around rename prefixes the new name" 'p:first
        (named 'car '(prefix (rename (scheme base) (car first)) p:))))

(test-group "library system - define-library"
  (define (parsed form) (parse-define-library form met?))
  (define simple
    (parsed '(define-library (my lib)
               (export a (rename b c))
               (import (scheme base) (only (srfi 1) fold))
               (begin (define a 1) (define b 2))
               (include "one.scm" "two.scm")
               (include-ci "three.scm")
               (include-library-declarations "decls.scm"))))
  (test "the name" '(my lib) (library-definition-name simple))
  (test "exports, each an internal name and the name exported" '((a . a) (b . c))
        (library-definition-exports simple))
  (test "imports, as import sets" '((scheme base) (srfi 1))
        (map import-set-library-name (library-definition-imports simple)))
  (test "with their filters" '(() ((only fold)))
        (map import-set-steps (library-definition-imports simple)))
  (test "the body's forms, in order" '((define a 1) (define b 2)) (library-definition-body simple))
  (test "included files" '("one.scm" "two.scm") (library-definition-includes simple))
  (test "included files folding case" '("three.scm") (library-definition-includes-ci simple))
  (test "files of library declarations" '("decls.scm") (library-definition-declaration-files simple))
  (test "declarations of a kind gather in order" '((define a 1) (define b 2) (define c 3))
        (library-definition-body
          (parsed '(define-library (l) (begin (define a 1)) (export a) (begin (define b 2) (define c 3))))))
  (test "cond-expand takes the first clause whose requirement is met" '((define x 'r7rs))
        (library-definition-body
          (parsed '(define-library (l)
                     (cond-expand (chicken (begin (define x 'chicken)))
                                  (r7rs (begin (define x 'r7rs)))
                                  (else (begin (define x 'else))))))))
  (test "or its else clause" '((define x 'else))
        (library-definition-body
          (parsed '(define-library (l)
                     (cond-expand (chicken (begin (define x 'chicken)))
                                  (else (begin (define x 'else))))))))
  (test "or nothing" '()
        (library-definition-body
          (parsed '(define-library (l) (cond-expand (chicken (begin (define x 1))))))))
  (test "a clause's declarations may be of any kind, cond-expand included" '((x . x) (y . y))
        (library-definition-exports
          (parsed '(define-library (l)
                     (cond-expand (r7rs (export x) (cond-expand ((library (present lib)) (export y)))))))))
  (test "an empty declaration is nothing" '() (library-definition-body (parsed '(define-library (l) ()))))
  (test-error "a library needs a name" "define-library" (parsed '(define-library)))
  (test-error "a form that is not define-library" "define-library" (parsed '(define-something (l))))
  (test-error "an unknown declaration" "unknown" (parsed '(define-library (l) (frobnicate x))))
  (test-error "a declaration that is not a list" "define-library" (parsed '(define-library (l) export)))
  (test-error "an export that is neither a name nor a rename" "export"
              (parsed '(define-library (l) (export (rename a))))))

(test-group "library system - names"
  (test "a library's key" "scheme.base" (library-key '(scheme base)))
  (test "with a number in its name" "srfi.1" (library-key '(srfi 1)))
  (test-error "a name is a list" "library" (library-key 'scheme))
  (test-error "of identifiers and exact integers" "library" (library-key '(scheme "base"))))

;; /**
;;  * A loader for these tests: a registry of its own, files from an
;;  * association list of paths to texts, and each form of a library's body
;;  * run by `eval`.
;;  * @param {list} files - Each file, `(path . text)`, its path a list of
;;  *   strings.
;;  * @param {procedure} [asked] - Called with what the resolver is asked
;;  *   for: each path, and for a file a library includes, the path of the
;;  *   library's own file too.
;;  * @returns {loader}
;;  */
(define (loader-over files . asked)
  (let* ((registry (make-library-registry #f #f '(r7rs)))
         (loader (make-loader registry
                              (lambda (path . library)
                                (if (pair? asked) (apply (car asked) path library))
                                (cond ((assoc path files) => cdr)
                                      (else (error "no such file" path))))
                              (interaction-environment)
                              (lambda (form env) (eval form env)))))
    ;; A library sees only what it imports, so the test libraries that add
    ;; import `+` from a library of the registry's own, and those that define
    ;; import `define` and `quote` from one, as the system's libraries import
    ;; them from (scheme-js special-forms).
    (register-exports! registry "test.arithmetic" (list (cons '+ +)) #f)
    (define-library! loader '(define-library (scheme-js special-forms) (export define quote)))
    loader))

;; The value a library exports under a name, loading it if need be.
(define (exported loader name key)
  (cdr (assq key (load-library loader name))))

(define test-files
  '((("test" "a") . "(define-library (test a) (export x (rename y z)) (import (scheme-js special-forms)) (begin (define x 1) (define y 2)))")
    (("test" "b") . "(define-library (test b) (export w) (import (scheme-js special-forms) (prefix (test a) a:) (test arithmetic)) (include \"b.scm\") (begin (define w0 10)))")
    (("test" "b.scm") . "(define w (+ w0 a:x a:z))")
    (("test" "ci") . "(define-library (test ci) (export ci-value) (import (scheme-js special-forms)) (include-ci \"ci.scm\"))")
    (("test" "ci.scm") . "(DEFINE CI-VALUE 'Folded)")
    (("test" "decls") . "(define-library (test decls) (include-library-declarations \"decls.scm\"))")
    (("test" "decls.scm") . "(export d) (import (scheme-js special-forms) (only (test a) x) (test arithmetic)) (begin (define d (+ x 100)))")
    (("test" "probe") . "(define-library (test probe) (export found liar missing) (import (scheme-js special-forms))
                           (cond-expand ((library (test a)) (begin (define found 'yes))) (else (begin (define found 'no))))
                           (cond-expand ((library (test liar)) (begin (define liar 'yes))) (else (begin (define liar 'no))))
                           (cond-expand ((library (test missing)) (begin (define missing 'yes))) (else (begin (define missing 'no)))))")
    (("test" "liar") . "(define-library (test other) (export o) (begin (define o 0)))")
    (("test" "twice") . "(define-library (test twice) (import (test a) (prefix (test a) p:)) (include \"b.scm\" \"b.scm\"))")
    (("test" "empty") . "")))

(test-group "library system - loading"
  (define loader (loader-over test-files))
  (test "a library's exports" 1 (exported loader '(test a) 'x))
  (test "an export renamed" 2 (exported loader '(test a) 'z))
  (test "is not exported under its own name" #f (assq 'y (load-library loader '(test a))))
  (test "an import set's filters, a library's includes, and its body" 13 (exported loader '(test b) 'w))
  (test "include-ci folds case" 'folded (exported loader '(test ci) 'ci-value))
  (test "a file of library declarations" 101 (exported loader '(test decls) 'd))
  (test "cond-expand finds a library that can be loaded" 'yes (exported loader '(test probe) 'found))
  (test "not one whose file declares another library" 'no (exported loader '(test probe) 'liar))
  (test "nor one the resolver cannot find" 'no (exported loader '(test probe) 'missing))
  (test "the libraries loaded, in order" '("test.a" "test.b")
        (let ((keys (registered-keys (loader-registry loader))))
          (list (car (member "test.a" keys)) (car (member "test.b" keys)))))
  (test "a define-library form" 5
        (cdr (assq 'v (define-library! loader '(define-library (test inline) (export v) (import (scheme-js special-forms)) (begin (define v 5)))))))
  (test "is registered" #t (and (registered-exports (loader-registry loader) "test.inline") #t))
  (test "importing into an environment" 1
        (let ((env (%make-library-environment (interaction-environment) '("test" "importer"))))
          (import-sets! loader env '((only (test a) x)))
          (eval 'x env)))
  (test-error "an empty library file" "empty" (load-library loader '(test empty)))
  (test-error "a resolver that cannot answer now" "async"
              (load-library (make-loader (make-library-registry #f #f '()) (lambda (path) #f) #f #f) '(test a))))

(test-group "library system - a library is loaded once"
  (define asked '())
  (define loader (loader-over test-files (lambda (path . library) (set! asked (cons path asked)))))
  (load-library loader '(test b))
  (load-library loader '(test a))
  (load-library loader '(test b))
  (test "each file read once, a library's imports before its includes"
        '(("test" "b") ("test" "a") ("test" "b.scm"))
        (reverse asked)))

(test-group "library system - a file a library includes is asked for beside the library"
  ;; A resolver that looks in several places is told, with the path of a file
  ;; a library includes, the path it was asked for the library's own file by,
  ;; so that it can look where it found that file first: a file named like
  ;; one a library of the system's includes, elsewhere, is not taken for it.
  (define asked '())
  (define loader (loader-over test-files (lambda request (set! asked (cons request asked)))))
  (load-library loader '(test b))
  (load-library loader '(test ci))
  (load-library loader '(test decls))
  (test "a library's own file by its path; what it includes, and its files of declarations, with the library's too"
        '((("test" "b")) (("test" "a")) (("test" "b.scm") ("test" "b"))
          (("test" "ci")) (("test" "ci.scm") ("test" "ci"))
          (("test" "decls")) (("test" "decls.scm") ("test" "decls")))
        (reverse asked))
  ;; A restorer standing for a table of (test b) built from other text: the
  ;; files it names are fetched to be fingerprinted, and it declines.
  (test "and so is each file a table was built from, fetched to be fingerprinted"
        '((("test" "b")) (("test" "b.scm") ("test" "b"))
          (("test" "b")) (("test" "a")) (("test" "b.scm") ("test" "b")))
        (let* ((fetched '())
               (restoring (loader-over test-files (lambda request (set! fetched (cons request fetched))))))
          (set-registry-restorer! (loader-registry restoring)
                                  (lambda (name texts)
                                    (and (equal? name '("test" "b")) (not texts) '("b.sld" "b.scm"))))
          (load-library restoring '(test b))
          (reverse fetched))))

(test-group "library system - closures run compiled, and as themselves for a debugger"
  ;; A closure run compiled, here as another procedure standing in for what
  ;; the compiler would make of it, so that which ran shows.
  (define registry (make-library-registry #f #f '()))
  (define debugged (make-debugged-programs))
  (define f (lambda () 'interpreted))
  (define compiled (lambda () 'compiled))
  (define held (list f))
  (define program (%make-library-environment (interaction-environment) '("test" "program")))
  (%run-compiled! f compiled)
  (record-compiled-over! registry debugged (list (cons f compiled)) program)
  (test "a closure run compiled runs compiled" 'compiled (f))
  (test "and is recorded as such" #t (compiled-over? registry f))
  (test "what it runs as is not" #f (compiled-over? registry compiled))
  (interpret-compiled-over! registry debugged #t program)
  (test "a program being debugged runs it as itself" 'interpreted (f))
  (test "and so does whatever holds it" 'interpreted ((car held)))
  (let ((later (lambda () 'interpreted-later))
        (later-compiled (lambda () 'compiled-later)))
    (%run-compiled! later later-compiled)
    (record-compiled-over! registry debugged (list (cons later later-compiled)) program)
    (test "one compiled while the program is debugged runs as itself at once" 'interpreted-later (later))
    (interpret-compiled-over! registry debugged #f program)
    (test "and, debugging over, compiled again" 'compiled-later (later)))
  (test "as is the other" 'compiled (f))
  (test "a program not debugged is left as it is" 'compiled
        (begin (interpret-compiled-over! registry debugged #f program) (f)))
  (test "a procedure whose resumable form no record's names is not switched back" #f
        (switch-back-to-closure! registry debugged f))
  ;; Debugged with only breakpoints set, only the closures that hold one run
  ;; as themselves: a procedure says which.
  (let ((g (lambda () 'g-interpreted))
        (g-compiled (lambda () 'g-compiled)))
    (%run-compiled! g g-compiled)
    (record-compiled-over! registry debugged (list (cons g g-compiled)) program)
    (interpret-compiled-over! registry debugged (lambda (closure) (eq? closure g)) program)
    (test "debugged so, the closures it chooses run as themselves, the rest compiled"
          '(g-interpreted compiled) (list (g) (f)))
    (let ((h (lambda () 'h-interpreted))
          (h-compiled (lambda () 'h-compiled)))
      (%run-compiled! h h-compiled)
      (record-compiled-over! registry debugged (list (cons h h-compiled)) program)
      (test "and one compiled meanwhile is chosen as they were" 'h-compiled (h)))
    (interpret-compiled-over! registry debugged #t program)
    (test "debugged with a step to take, every one runs as itself" '(g-interpreted interpreted) (list (g) (f)))
    (interpret-compiled-over! registry debugged #f program)
    (test "and none once it is not debugged" '(g-compiled compiled) (list (g) (f)))))

(test-group "library system - the system's own closures, opened to a program's debugger"
  ;; A registry standing for the compiler's, a tool's own, whose library's
  ;; closure is recorded in it; and a program debugged in another registry.
  (define programs (make-library-registry #f #f '()))
  (define tools (make-library-registry #f #f '()))
  (define debugged (make-debugged-programs))
  (define program (%make-library-environment (interaction-environment) '("test" "program")))
  (define tool (%make-library-environment (interaction-environment) '("test" "tool")))
  (define t (lambda () 't-interpreted))
  (define t-compiled (lambda () 't-compiled))
  (%run-compiled! t t-compiled)
  (record-compiled-over! tools debugged (list (cons t t-compiled)) tool)
  (test "the system is closed to the programs' debuggers at first" #f (system-open-to-debugger? debugged))
  (interpret-compiled-over! programs debugged #t program)
  (test "and a tool's own closures run compiled while a program is debugged" 't-compiled (t))
  (interpret-compiled-over! programs debugged #f program)
  (open-system-to-debugger! debugged)
  (test "opened, it says so" #t (system-open-to-debugger? debugged))
  (open-registry-to-debugger! debugged tools)
  (interpret-compiled-over! programs debugged (lambda (closure) (eq? closure t)) program)
  (test "a registry opened to the debugger has the closures it chooses run as themselves"
        't-interpreted (t))
  (interpret-compiled-over! programs debugged #f program)
  (test "and compiled again once the program is not debugged" 't-compiled (t)))

(test-group "library system - the files a load would read"
  ;; A loader that has at hand only the files named, of the test files, and
  ;; answers #f for any other, as one waiting for a fetch does; the
  ;; libraries of the registry's own are loaded already.
  (define (loader-with paths)
    (let ((registry (make-library-registry #f #f '(r7rs))))
      (register-exports! registry "test.arithmetic" (list (cons '+ +)) #f)
      (register-exports! registry "scheme-js.special-forms" '() #f)
      (make-loader registry
                   (lambda (path . library) (and (member path paths) (cdr (assoc path test-files))))
                   #f #f)))
  (define (wanted paths name) (files-wanted (loader-with paths) name))
  (test "with nothing at hand, the library's own file" '(("test" "b")) (wanted '() '(test b)))
  (test "with that, the files of what it imports, then what it includes"
        '(("test" "a") ("test" "b.scm"))
        (wanted '(("test" "b")) '(test b)))
  (test "with those too, nothing" '() (wanted '(("test" "b") ("test" "a") ("test" "b.scm")) '(test b)))
  (test "include-ci's files" '(("test" "ci.scm")) (wanted '(("test" "ci")) '(test ci)))
  (test "a file of library declarations" '(("test" "decls.scm")) (wanted '(("test" "decls")) '(test decls)))
  (test "and then what its declarations import" '(("test" "a"))
        (wanted '(("test" "decls") ("test" "decls.scm")) '(test decls)))
  (test "each file once" '(("test" "a") ("test" "b.scm")) (wanted '(("test" "twice")) '(test twice)))
  (test "nothing of a library loaded already" '(("test" "b.scm"))
        (let ((loader (loader-with '(("test" "b")))))
          (register-exports! (loader-registry loader) "test.a" (list (cons 'x 1) (cons 'z 2)) #f)
          (files-wanted loader '(test b))))
  (test "a define-library form's" '(("test" "a") ("test" "b.scm"))
        (definition-files-wanted (loader-with '())
                                 '(define-library (test form) (import (test a)) (include "b.scm")))))

(test-group "library system - restoring a library from its table"
  ;; A restorer standing for a table of (test a): asked with the library's
  ;; name alone, it names the one file the table was built from; given that
  ;; file's text, it answers with no `define-library` form, so that the file
  ;; is read for it, no table the process's libraries know, what binds a
  ;; procedure the table restores and the library's forms in order -- x such a
  ;; procedure, bound here to 1000, and y's definition a form -- or #f for any
  ;; other library, or for text it was not built from.
  (define bound '())
  (define (restorer name texts)
    (and (equal? name '("test" "a"))
         (if (not texts)
             '("a.sld")
             (and (equal? texts (list (cdr (assoc '("test" "a") test-files))))
                  (cons #f
                        (cons #f
                              (cons (lambda (env name)
                                      (set! bound (cons name bound))
                                      (%environment-define! env name 1000))
                                    '((procedure x) (form (define y 2000))))))))))
  (define loader (loader-over test-files))
  (set-registry-restorer! (loader-registry loader) restorer)
  (test "a procedure the table restores, bound by it" 1000 (exported loader '(test a) 'x))
  (test "and the forms run in their places, not its source" 2000 (exported loader '(test a) 'z))
  (test "each procedure bound once" '(x) bound)
  (test "a library the restorer declines loads from its source, importing the restored one"
        3010 (exported loader '(test b) 'w))
  (test "text other than the table's is declined" 1
        (let ((other (loader-over (cons (cons '("test" "a") "(define-library (test a) (export x (rename y z)) (import (scheme-js special-forms)) (begin (define x 1) (define y 2) 'edited))")
                                        test-files))))
          (set-registry-restorer! (loader-registry other) restorer)
          (exported other '(test a) 'x)))
  (test "a define-library form is the program's own, never restored" 5
        (let ((inline (loader-over test-files)))
          (set-registry-restorer! (loader-registry inline)
                                  (lambda (name texts)
                                    (if texts
                                        (cons #f (cons #f (cons (lambda (env name) (%environment-define! env name 0))
                                                                '((procedure v)))))
                                        '("a.sld"))))
          (cdr (assq 'v (define-library! inline '(define-library (test a) (export v) (import (scheme-js special-forms)) (begin (define v 5))))))))
  ;; A table that has the library's `define-library` form gives it, and the
  ;; file, fetched to be fingerprinted, is never read: here it is not Scheme.
  (test "a library whose table has its define-library form, its file not read" 7
        (let ((unreadable (loader-over (cons (cons '("test" "c") "((( not a datum") test-files))))
          (set-registry-restorer! (loader-registry unreadable)
                                  (lambda (name texts)
                                    (and (equal? name '("test" "c"))
                                         (if texts
                                             (list '(define-library (test c) (export c) (import (scheme-js special-forms))) #f
                                                   (lambda (env name) #f) '(form (define c 7)))
                                             '("c.sld")))))
          (exported unreadable '(test c) 'c))))

;; ---------------------------------------------------------------------------
;; The process's libraries
;; ---------------------------------------------------------------------------

;; Libraries as the shipped libraries' tables stand for them, each
;; `(name text forms)`: its name, the text of its file the table was built
;; from, and the forms the table restores it with. Each entry stands for its
;; table, as the object the restorer names.
(define shipped-tables
  (list
   (list '(scheme-js special-forms)
         "(define-library (scheme-js special-forms) (export define quote))" '())
   (list '(test shared)
         "(define-library (test shared) (export cell made-by) (import (scheme-js special-forms) (scheme primitives)) (begin (define cell (cons 1 2)) (define made-by marker)))"
         '((define cell (cons 1 2)) (define made-by marker)))
   (list '(test user)
         "(define-library (test user) (export user-cell) (import (scheme-js special-forms) (scheme primitives) (test shared)) (begin (define user-cell (cons cell 0))))"
         '((define user-cell (cons cell 0))))
   (list '(test interpreter)
         "(define-library (test interpreter) (export here) (import (scheme-js special-forms) (only (scheme primitives) interaction-environment cons)) (begin (define here (cons interaction-environment 0))))"
         '((define here (cons interaction-environment 0))))
   (list '(test above-interpreter)
         "(define-library (test above-interpreter) (export above) (import (scheme-js special-forms) (scheme primitives) (test interpreter)) (begin (define above (cons here 0))))"
         '((define above (cons here 0))))
   (list '(test seeded)
         "(define-library (test seeded) (export seeded) (import (scheme-js special-forms)) (begin (define seeded 'made)))"
         '((define seeded 'made)))))

;; A table of the same text no shipped library has: a library restored from it
;; is the registry's own.
(define other-table
  (list '(test unshipped)
        "(define-library (test unshipped) (export lone) (import (scheme-js special-forms) (scheme primitives)) (begin (define lone (cons 3 4))))"
        '((define lone (cons 3 4)))))

;; /**
;;  * A restorer over tables: named a library's file, and given its text,
;;  * answers its `define-library` form, the table, a binder no table here
;;  * needs, and its forms, if a table was built from that text.
;;  * @param {list} tables - The tables.
;;  * @returns {procedure}
;;  */
(define (restorer-over tables)
  (lambda (name texts)
    (let ((table (assoc (map string->symbol name) tables)))
      (cond ((not table) #f)
            ((not texts) (list (string-append (car (reverse name)) ".sld")))
            ((equal? (car texts) (cadr table))
             (cons (car (%read-forms (cadr table) #f #f))
                   (cons table
                         (cons (lambda (env name) #f)
                               (map (lambda (form) (list 'form form)) (caddr table))))))
            (else #f)))))

;; The forms each evaluator ran, newest first.
(define process-ran '())
(define registries-ran '())

;; /**
;;  * The process's libraries for these tests: made in this environment, by an
;;  * evaluator that notes each form it runs, with the shipped tables, and
;;  * primitives whose `marker` and `interaction-environment` say they are the
;;  * process's.
;;  * @returns {process-libraries}
;;  */
(define (test-process)
  (make-process-libraries (interaction-environment)
                          (lambda (form env)
                            (set! process-ran (cons form process-ran))
                            (eval form env))
                          shipped-tables
                          (list (cons 'cons cons)
                                (cons 'marker 'process)
                                (cons 'interaction-environment 'process))))

;; /**
;;  * A loader for these tests over a registry of its own, sharing a process's
;;  * libraries or not, restoring from the shipped tables and the other one,
;;  * its own primitives named `who`, and the files the tables were built from,
;;  * or those given in their place.
;;  * @param {process-libraries|boolean} process - The process's libraries, or
;;  *   #f for a registry that does not share them.
;;  * @param {symbol} who - What its primitives say it is.
;;  * @param {list} [edited] - Files in place of the tables' text, each
;;  *   `(path . text)`.
;;  * @returns {loader}
;;  */
(define (sharing-loader process who . edited)
  (let* ((files (append (if (pair? edited) (car edited) '())
                        (map (lambda (table) (cons (map symbol->string (car table)) (cadr table)))
                             (cons other-table shipped-tables))))
         (registry (make-library-registry #f #f '(r7rs))))
    (register-exports! registry "scheme.primitives"
                       (list (cons 'cons cons) (cons 'marker who) (cons 'interaction-environment who))
                       #f)
    (set-registry-restorer! registry (restorer-over (cons other-table shipped-tables)))
    (if process (set-registry-process! registry process))
    (make-loader registry
                 (lambda (path . library)
                   (cond ((assoc path files) => cdr)
                         (else (error "no such file" path))))
                 (interaction-environment)
                 (lambda (form env)
                   (set! registries-ran (cons form registries-ran))
                   (eval form env)))))

;; /**
;;  * The forms among some that are a given one.
;;  * @param {*} form - The form.
;;  * @param {list} forms - The forms.
;;  * @returns {list}
;;  */
(define (filter-forms form forms)
  (cond ((null? forms) '())
        ((equal? (car forms) form) (cons (car forms) (filter-forms form (cdr forms))))
        (else (filter-forms form (cdr forms)))))

(test-group "library system - the process's libraries"
  (define process (test-process))
  (define a (sharing-loader process 'a))
  (define b (sharing-loader process 'b))
  (define own (sharing-loader #f 'own))
  (test "a library a shipped table restores is one instance in every registry that shares them" #t
        (eq? (exported a '(test shared) 'cell) (exported b '(test shared) 'cell)))
  (test "its forms run once, by the process's evaluator" '(1 0)
        (list (length (filter-forms '(define cell (cons 1 2)) process-ran))
              (length (filter-forms '(define cell (cons 1 2)) registries-ran))))
  (test "with the process's primitives" 'process (exported b '(test shared) 'made-by))
  (test "and registered in both" #t
        (eq? (registered-environment (loader-registry a) "test.shared")
             (registered-environment (loader-registry b) "test.shared")))
  (test "one that imports it, restored too, is the process's" #t
        (eq? (exported a '(test user) 'user-cell) (exported b '(test user) 'user-cell)))
  (test "a registry that does not share has its own" #f
        (eq? (exported own '(test shared) 'cell) (exported a '(test shared) 'cell)))
  (test "made by its own evaluator, with its own primitives" 'own (exported own '(test shared) 'made-by))
  (test "a library restored from a table not of the shipped ones is the registry's own" #f
        (eq? (exported a '(test unshipped) 'lone) (exported b '(test unshipped) 'lone)))
  (test "a library that chooses a primitive of the interpreter's own is the registry's own" '(a b)
        (list (car (exported a '(test interpreter) 'here)) (car (exported b '(test interpreter) 'here))))
  (test "and so is one that imports it" #f
        (eq? (exported a '(test above-interpreter) 'above) (exported b '(test above-interpreter) 'above))))

(test-group "library system - the process's libraries, while one is edited"
  ;; A library loaded from its source, its text not the table's, is the
  ;; registry's own; so is one importing it, though its own table restores
  ;; it, so that it imports the library as edited.
  (define process (test-process))
  (define a (sharing-loader process 'a))
  (define edited
    (sharing-loader process 'edited
                    (list (cons '("test" "shared")
                                "(define-library (test shared) (export cell made-by) (import (scheme-js special-forms) (scheme primitives)) (begin (define cell (cons 'edited 2)) (define made-by marker)))"))))
  (test "a library read from other text than its table's is the registry's own" '(1 edited)
        (list (car (exported a '(test shared) 'cell)) (car (exported edited '(test shared) 'cell))))
  (test "and one that imports it imports it as edited" 'edited
        (car (car (exported edited '(test user) 'user-cell))))
  (test "where another registry's is the process's" 1
        (car (car (exported a '(test user) 'user-cell)))))

(test-group "library system - the process's libraries, the load hook and the seed"
  (define process (test-process))
  ;; Each call of a registry's load hook, newest first: `(registry . env)`.
  (define hooked '())
  (define a (sharing-loader process 'a))
  (define b (sharing-loader process 'b))
  (set-registry-load-hook! (loader-registry a) (lambda (name env) (set! hooked (cons (cons 'a env) hooked))))
  (set-registry-load-hook! (loader-registry b) (lambda (name env) (set! hooked (cons (cons 'b env) hooked))))
  (load-library a '(test shared))
  (load-library b '(test shared))
  (test "each registry's load hook is called with a library of the process's, made or found"
        '(a b)
        (let ((shared (registered-environment (loader-registry a) "test.shared")))
          (let loop ((calls (reverse hooked)))
            (cond ((null? calls) '())
                  ((eq? (cdar calls) shared) (cons (caar calls) (loop (cdr calls))))
                  (else (loop (cdr calls)))))))
  ;; The seed's own libraries are loaded before the library system is, and
  ;; enter the process's libraries as they are.
  (let ((env (%make-library-environment (interaction-environment) '("test" "seeded"))))
    (%environment-define! env 'seeded 'from-the-seed)
    (enter-process-library! process '(define-library (test seeded) (export seeded)) env)
    (test "a library the seed entered is found, not made again" 'from-the-seed
          (exported a '(test seeded) 'seeded))
    (load-library b '(test seeded))
    (test "and found by every registry that shares" #t
          (eq? (registered-environment (loader-registry b) "test.seeded")
               (registered-environment (loader-registry a) "test.seeded")))))
