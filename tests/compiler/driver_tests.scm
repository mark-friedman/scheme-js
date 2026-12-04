;; The compiler's driver and the tier's policies (src/compiler/driver.scm,
;; safety.scm, tier.scm)
;;
;; Runs in the compiler's own environment. Compiling real procedures, and the
;; tier compiling a program's as it runs, are checked end to end by the
;; functional tests (tests/functional/compiler_tests.js, tiering_tests.js,
;; capture_policy_tests.js); these check the decisions on their own, where a
;; wrong answer would only show up as a slower program.

;; The body of a procedure definition, analyzed: what the tier decides from.
(define (body-of definition) (ast-4 (analyze-lambda definition)))

(test-group "driver - what compiling a form is worth"
  (test "a procedure of straight-line code neither loops nor makes procedures"
        #f (makes-procedures-or-loops? (body-of '(define (square x) (* x x)))))
  (test "one that returns a procedure makes one"
        #t (makes-procedures-or-loops? (body-of '(define (adder n) (lambda (x) (+ x n))))))
  (test "one with a named let loops"
        #t (makes-procedures-or-loops?
             (body-of '(define (count n) (let loop ((i 0)) (if (= i n) i (loop (+ i 1))))))))
  (test "one with a do loops"
        #t (makes-procedures-or-loops? (body-of '(define (count n) (do ((i 0 (+ i 1))) ((= i n) i))))))
  (test "a procedure handed to another counts"
        #t (makes-procedures-or-loops? (body-of '(define (bump l) (map (lambda (x) (+ x 1)) l)))))
  (test "a lambda deep inside a conditional counts"
        #t (makes-procedures-or-loops? (body-of '(define (f x) (if x (begin 1 (lambda () x)) 2)))))
  (test "a quoted list is data, not code"
        #f (makes-procedures-or-loops? (body-of '(define (f) '(lambda (x) x)))))
  (test "a top-level loop contains a loop"
        #t (contains-loop? (analyze-form '(let loop ((i 0)) (if (< i 10) (loop (+ i 1)) i)))))
  (test "a top-level expression that only makes a procedure does not"
        #f (contains-loop? (analyze-form '(list (lambda () 1)))))
  (test "a loop inside a procedure it makes does"
        #t (contains-loop? (analyze-form '(list (lambda (n) (do ((i 0 (+ i 1))) ((= i n))))))))
  (test "straight-line code does not"
        #f (contains-loop? (analyze-form '(display (+ 1 2))))))

(test-group "driver - what defines at top level"
  (test "a definition does" #t (defines-at-top-level? (analyze-form '(define x 1))))
  (test "a begin holding one does" #t (defines-at-top-level? (analyze-form '(begin (display 1) (define x 1)))))
  (test "an expression does not" #f (defines-at-top-level? (analyze-form '(+ 1 2))))
  (test "a definition inside a let is internal, and does not"
        #f (defines-at-top-level? (analyze-form '(let () (define x 1) x)))))

(test-group "driver - a top-level expression as a procedure"
  (let ((thunk (expression-thunk (analyze-form '(+ 1 2)))))
    (test "is a lambda" 'lambda (car thunk))
    (test "of no parameters" '() (cadr thunk))
    (test "and no rest parameter" #f (caddr thunk))
    (test "named top-level" "top-level" (cadddr thunk))))

(test-group "driver - why a lowered procedure is declined"
  (test "a plain procedure is not" #f (lowering-decline (lower-lambda (analyze-lambda '(define (f x) (* x x)))) #f))
  (test "one naming a control global is, saying which"
        "references control global 'eval'"
        (lowering-decline (lower-lambda (analyze-lambda '(define (f g) (eval g)))) #f))
  (test "one naming dynamic-wind is not declined"
        #f
        (lowering-decline (lower-lambda (analyze-lambda '(define (f g) (dynamic-wind g g g)))) #f))
  (test "one naming with-exception-handler, raise, or raise-continuable is not declined"
        '(#f #f #f)
        (list (lowering-decline (lower-lambda (analyze-lambda '(define (f h t) (with-exception-handler h t)))) #f)
              (lowering-decline (lower-lambda (analyze-lambda '(define (f x) (raise x)))) #f)
              (lowering-decline (lower-lambda (analyze-lambda '(define (f x) (raise-continuable x)))) #f)))
  ;; `make-parameter` is a procedure of (scheme core)'s that makes a closure
  ;; over a cell (parameter.scm); it transfers no control.
  (test "one making a parameter is not" #f
        (lowering-decline (lower-lambda (analyze-lambda '(define (f) (make-parameter 1)))) #f))
  ;; `this` is a method's receiver, which the runtime keeps as JavaScript calls
  ;; a procedure as a method, and compiled code reads it from there.
  (test "one reading this is not, and this is no global of it" '(#f ())
        (let ((lowered (lower-lambda (analyze-lambda '(define (f) (lambda () this))))))
          (list (lowering-decline lowered #f) (lowered-globals lowered))))
  ;; A lambda's parameters as written, kept for a debugger, are no forms to
  ;; look into: `(var)` is one parameter, named `var`.
  (test "nor one making a lambda whose only parameter is named var" #f
        (lowering-decline (lower-lambda (analyze-lambda '(define (f) (lambda (var) var)))) #f))
  ;; An ordinary procedure substituted in a build (e.g. from library-primitives)
  ;; is not declined when listed as ordinary.
  (test "nor one naming a control global that is an ordinary procedure where it runs" #f
        (lowering-decline (lower-lambda (analyze-lambda '(define (f g) (eval g)))) #f
                          '(eval)))
  (test "though one naming another still is" "references control global 'exit'"
        (lowering-decline (lower-lambda (analyze-lambda '(define (f g) (eval g) (exit g))))
                          #f '(eval)))
  (let ((captures (lower-lambda (analyze-lambda '(define (f) (call/cc (lambda (k) (k 1))))))))
    (test "one that captures is compiled by default" #f (lowering-decline captures #f))
    (test "and declined when captures are"
          "captures a continuation, and captures are declined" (lowering-decline captures #t))))

;; A core form the expander never makes: an assignment with no name or value.
;; The lowering raises on it, as it would on a bug of its own, which is what a
;; failure of the compiler is.
(define unlowerable '(lambda (x) #f #f (set)))

;; /**
;;  * What a thunk writes as the compiler's warnings, and its value.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {pair} The value and the text.
;;  */
(define (with-error-text thunk)
  (let ((port (open-output-string)))
    (let ((value (parameterize ((compiler-warning-port port)) (thunk))))
      (cons value (get-output-string port)))))

(test-group "driver - when the compiler fails"
  (let ((outcome (with-error-text (lambda () (generate-lambda unlowerable "f" #f #f #f #f)))))
    (test "the procedure is declined, to run interpreted" #t (declined? (car outcome)))
    (test "with the failure as the reason"
          #t (string-prefix? "the compiler failed: " (declined-reason (car outcome))))
    (test "a warning naming it is written to the compiler's warning port"
          #t (and (string-contains (cdr outcome) "the compiler failed on f") #t))
    (take-compiler-failures!))
  ;; The compiler shares the program's libraries, and with them the current
  ;; ports: a program capturing its own errors with `parameterize` does not
  ;; capture the compiler's warnings, which go where the error port was when
  ;; the compiler started.
  (test "not to the error port current where it failed" ""
        (let ((port (open-output-string)))
          (parameterize ((current-error-port port))
            (with-error-text (lambda () (generate-lambda unlowerable "e" #f #f #f #f))))
          (get-output-string port)))
  (test "which is the error port current when the compiler started, here the console's" #t
        (eq? (compiler-warning-port) (current-error-port)))
  (take-compiler-failures!)
  (let ((outcome (with-error-text (lambda () (generate-lambda unlowerable "f" #f #f #f #f)))))
    (test "and the failure is kept, by the procedure's name"
          '("f") (map car (take-compiler-failures!)))
    (test "until it is taken" '() (take-compiler-failures!)))
  (let ((outcome (with-error-text (lambda () (compile-lambda unlowerable "g" #f #f #f #f #f)))))
    (test "compiling it to a procedure declines it too" #t (declined? (car outcome)))
    (test "and keeps that failure" '("g") (map car (take-compiler-failures!))))
  (test "a procedure the compiler declines for a reason of its own is no failure"
        '() (begin (with-error-text
                    (lambda () (generate-lambda (analyze-lambda '(define (f g) (eval g)))
                                                "f" #f #f #f #f)))
                   (take-compiler-failures!))))

(test-group "driver - generated code too large to keep"
  (test "a source within the limit is kept" #f (source-too-large (make-string 10 #\a)))
  (test "one over it is declined, saying why"
        #t (string? (source-too-large (make-string (+ max-source 1) #\a)))))

;; Facts as the lowering reports them, written by hand: globals, whether the
;; procedure calls something it was handed, a control global it names, and
;; whether it captures.
(define (plain . globals) (make-facts globals '() #f #f #f))
(define none (lambda (name) #f))

(test-group "safety - declining what a capture could unwind through"
  (test "a procedure naming a control global is declined"
        '((f . "references control global 'eval'"))
        (unsafe-from-facts (list (cons 'f (make-facts '(eval) '() #f 'eval #f))) none #f))
  (test "so is one that captures"
        '(f) (map car (unsafe-from-facts (list (cons 'f (make-facts '() '() #f #f #t))) none #f)))
  (test "a caller of a declined procedure in the unit is declined, with the path"
        "reaches g, which captures a continuation, which costs more compiled than interpreted"
        (cdr (assq 'f (unsafe-from-facts (list (cons 'f (plain 'g))
                                               (cons 'g (make-facts '() '() #f #f #t)))
                                         none #f))))
  (test "and so is its caller's caller"
        '(e f g)
        (map car (unsafe-from-facts (list (cons 'e (plain 'f)) (cons 'f (plain 'g))
                                          (cons 'g (make-facts '() '() #f #f #t)))
                                    none #f)))
  (test "a procedure reaching none is compiled" '() (unsafe-from-facts (list (cons 'f (plain 'car))) none #f))
  (test "calling something handed to it is declined only when strict"
        '(() (f))
        (list (map car (unsafe-from-facts (list (cons 'f (make-facts '() '() #t #f #f))) none #f))
              (map car (unsafe-from-facts (list (cons 'f (make-facts '() '() #t #f #f))) none #t))))
  (let ((library (lambda (name)
                   (case name
                     ((helper) (plain 'escape))
                     ((escape) (make-facts '() '() #f #f #t))
                     ((loop-a) (plain 'loop-b))
                     ((loop-b) (plain 'loop-a))
                     (else #f)))))
    (test "a procedure outside the unit is looked inside, through its callees"
          "reaches helper -> escape captures a continuation"
          (cdr (assq 'f (unsafe-from-facts (list (cons 'f (plain 'helper))) library #f))))
    (test "a cycle outside the unit is not itself a reason"
          '() (unsafe-from-facts (list (cons 'f (plain 'loop-a))) library #f))))

(test-group "tier - procedures whose frames are re-entered"
  (test "too few resumes to judge" #f (re-entered? 1 (- reentry-minimum 1)))
  (test "enough, at many resumes a save" #t (re-entered? 1 reentry-minimum))
  (test "enough, but about one resume a save, is an escape" #f (re-entered? reentry-minimum reentry-minimum))
  (test "the ratio is the boundary" #t (re-entered? (/ reentry-minimum reentry-ratio) reentry-minimum))
  (test "just under it is not" #f (re-entered? (+ (/ reentry-minimum reentry-ratio) 1) reentry-minimum))
  (test "resumes counted by JavaScript arrive as flonums" #t (re-entered? 1. (inexact reentry-minimum)))
  (test "first asked at the minimum" reentry-minimum (first-resume-to-ask))
  (test "not asked again before the minimum" reentry-minimum (next-resume-to-ask 1 5))
  (test "nor before resumes reach the ratio of the saves so far" (* reentry-ratio 300) (next-resume-to-ask 300 1100))
  (test "and otherwise at the next resume" 2001 (next-resume-to-ask 1 2000))
  (test "counted by JavaScript, the answer is a number JavaScript can compare"
        #t (real? (next-resume-to-ask 1. 5.))))

(test-group "driver - a procedure that stops the program for the debugger"
  ;; The `pause` the CLI and the REPL page bind is marked so; only an
  ;; interpreted procedure has a next step of its own to stop at.
  (define (marked) #f)
  (js-set! marked "stopsForDebugger" #t)
  (define (own) #f)
  (define (holding pause) (lambda (g) (if (eq? g 'pause) pause car)))
  (test "a global holding the debugger's pause is found" 'pause
        (debugger-stop-among '(car pause) (holding marked)))
  (test "and the procedure calling it declined, saying which"
        "calls 'pause', which stops the program for the debugger"
        (debugger-stop-decline '(car pause) (holding marked)))
  (test "a program's own pause is not, whatever its name" '(#f #f)
        (list (debugger-stop-among '(car pause) (holding own)) (debugger-stop-decline '(car pause) (holding own))))
  (test "nor a global with no value" #f (debugger-stop-among '(pause) (lambda (g) #f))))

(test-group "driver - a library's own binding"
  ;; What a library's macro makes, used outside the library, of a binding of
  ;; the library's: a reference to it in the library's environment.
  (define library (js-obj "libraryName" (vector "test" "lib")))
  (define lowered
    (lower-lambda `(lambda (x) #f "f" (app (library-var helper ,library) ((var x))) (x) #f)))
  ;; Written so, since a name with a dot in it reads as a property's here.
  (define key (string->symbol "helper@test.lib"))
  (test "is a global of its own, named for the binding and the library"
        (list key) (lowered-globals lowered))
  (test "which the lowering says is the library's" #t
        (eq? (cddr (assq key (lowered-library-globals lowered))) library))
  (test "and which the code reads from the library's environment" #t
        (and (string-contains (car (generate-unit (lowered-ir lowered) (lowered-globals lowered)
                                                  (lowered-library-globals lowered) "f" '()))
                              "R.globalCell(K[0], \"helper\")")
             #t))
  (test "an assignment to it writes the library's environment" '(#t #t)
        (let* ((assigning (lower-lambda `(lambda (x) #f "f" (library-set count ,library (var x)) (x) #f)))
               (source (car (generate-unit (lowered-ir assigning) (lowered-globals assigning)
                                           (lowered-library-globals assigning) "f" '()))))
          (list (and (string-contains source "(S0 ?? A0())(x)") #t)
                (and (string-contains source "const A0 = () => (S0 = R.globalAssigner(K[0], \"count\"));") #t))))
  (test "a control global reached so is one, by its name"
        "references control global 'eval'"
        (lowering-decline
          (lower-lambda `(lambda (f) #f "f" (app (library-var eval ,library) ((var f))) (f) #f)) #f))
  ;; As (scheme control)'s `guard` writes it, wherever it is used.
  (test "but call/cc called so is a capture, as a variable's call is, and not declined"
        '(#f #t ())
        (let ((capturing (lower-lambda `(lambda (f) #f "f" (app (library-var call/cc ,library) ((var f))) (f) #f))))
          (list (lowering-decline capturing #f) (lowered-captures? capturing) (lowered-globals capturing))))
  ;; As (scheme control)'s `define-values` writes it, wherever it is used.
  (test "but call-with-values called so is rewritten, as a variable's call is, and not declined"
        '(#f (list))
        (let ((rewritten (lower-lambda `(lambda (p) #f "f"
                                          (app (library-var call-with-values ,library) ((var p) (var list)))
                                          (p) #f))))
          (list (lowering-decline rewritten #f) (lowered-globals rewritten)))))

(test-group "driver - a source map's scopes, only for DevTools"
  ;; They cost as much again to make as the rest of the code and its map,
  ;; and only a debugger reads them (scopes.scm).
  (define (generated-for for-devtools?)
    (lower-and-emit (analyze-lambda '(lambda (x) (let ((y x)) y))) "f" #f #f #f #f for-devtools? #f))
  (test "compiled while DevTools debugs, a procedure's code has the scopes of its Scheme" #t
        (unit-scopes? (generated-scopes (generated-for #t))))
  (test "and otherwise none" #f (generated-scopes (generated-for #f))))

(test-group "driver - resumable forms made when first needed, only beside the program"
  (define (source-of late?)
    (generated-source
      (lower-and-emit (analyze-lambda '(lambda (x) (list (g x) x))) "f" #f #f #f #f #f late?)))
  (test "asked to, the code has a stub in the resumable form's place" '(#t #f)
        (let ((text (source-of #t)))
          (list (and (string-contains text "R.lateTwin(") #t) (and (string-contains text "switch ($pc)") #t))))
  (test "and otherwise the resumable form itself" '(#f #t)
        (let ((text (source-of #f)))
          (list (and (string-contains text "R.lateTwin(") #t) (and (string-contains text "switch ($pc)") #t)))))

(test-group "driver - which globals hold a record's procedure"
  (define-record-type spot (make-spot x y) spot? (x spot-x set-spot-x!) (y spot-y))
  (define-record-type place (make-place x y) place? (x place-x) (y place-y))
  (define-record-type turned (make-turned y x) turned? (x turned-x) (y turned-y))
  (define-record-type partial (make-partial y) partial? (x partial-x) (y partial-y))
  (define (key-of constructor) (cadr (%record-procedure-kind constructor)))
  (test "an accessor, by its field" '(accessor . x) (%record-procedure-kind spot-x))
  (test "a modifier, by its field" '(modifier . x) (%record-procedure-kind set-spot-x!))
  (test "a predicate" '(predicate) (%record-procedure-kind spot?))
  (test "a constructor, by a key, its type's fields and its own" '(constructor #t (x y) (x y))
        (let ((kind (%record-procedure-kind make-spot)))
          (list (car kind) (string? (cadr kind)) (caddr kind) (cadddr kind))))
  (test "and one taking them out of order, or leaving one out" '(((x y) (y x)) ((x y) (y)))
        (map (lambda (c) (cddr (%record-procedure-kind c))) (list make-turned make-partial)))
  (test "two constructors of the same fields from the same arguments share a key" #t
        (string=? (key-of make-spot) (key-of make-place)))
  (test "and others do not" '(#f #f)
        (list (string=? (key-of make-spot) (key-of make-turned)) (string=? (key-of make-spot) (key-of make-partial))))
  (test "none: another procedure, no procedure" '(#f #f) (map %record-procedure-kind (list car 'x))))

(test-group "driver - imported primitives taken for the primitives"
  ;; These tests run in the compiler's library environment, which is closed
  ;; and imports `car`: the outermost environment of a procedure defined here.
  (define (probe) #f)
  (define here
    (let up ((env (closure-environment probe)))
      (let ((parent (environment-parent env)))
        (if parent (up parent) env))))
  (test "a closed environment's imported primitive is fixed, generating ahead" '(car)
        (parameterize ((generating-ahead? #t)) (fixed-primitives '(car) '() here #f)))
  (test "and in the tier, whose code falls back should the import change" '(car)
        (fixed-primitives '(car) '() here #f))
  (test "but not while the tier compiles for DevTools, whose ways back are the debugger's" '()
        (fixed-primitives '(car) '() here #t))
  (test "nor a name the environment defined itself" '()
        (parameterize ((generating-ahead? #t)) (fixed-primitives '(generate-unit) '() here #f)))
  (test "nor in an environment that is not closed" '()
        (parameterize ((generating-ahead? #t)) (fixed-primitives '(car) '() (js-obj) #f)))
  (test "a library's binding is looked up in the library's environment" '(car)
        (parameterize ((generating-ahead? #t))
          (fixed-primitives '(car) (list (cons 'car (cons 'car here))) (js-obj) #f)))
  ;; `case` calls `eqv?` as `(scheme control)` binds it, wherever it is used;
  ;; that library is one the library system's seed makes, before there is a
  ;; library system, and is closed and imports `eqv?` as every library is.
  (let* ((lowered (lower-lambda (analyze-lambda '(lambda (x) (case x ((#\a) 1) (else 0))))))
         (globals (lowered-globals lowered)))
    (test "a library the seed makes is closed, so the primitive its macro calls is fixed"
          (list (string->symbol "eqv?@scheme.control"))
          (fixed-primitives globals (lowered-library-globals lowered) (js-obj) #f))))
