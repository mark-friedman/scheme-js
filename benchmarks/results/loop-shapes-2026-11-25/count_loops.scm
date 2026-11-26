;;; The shapes of the loops in some Scheme source, counted from its text, for
;;; tasks 149 and 141 of docs/compiler_plan.md.
;;;
;;; A loop here is a named `let` or a `do`. The compiler places a loop inside
;;; the procedure that enters it, rather than making it a closure, when the
;;; loop is in tail position and its name is only ever called by its own
;;; looping calls (`inline-loop?` in src/compiler/ir.scm). This walks the
;;; source as written, before any macro is expanded, and asks of each loop:
;;;
;;;  - whether it is simple: its name is never used but as the callee of a
;;;    call in tail position of its own body, as the compiler requires;
;;;  - whether it is in tail position of the procedure around it, and so
;;;    placed inside it today, or not, and so made as a closure at each entry
;;;    (task 149's shape), and whether such a loop is inside another loop's
;;;    body, where it is made at every turn of that loop;
;;;  - whether its body calls nothing but primitives the compiler expands
;;;    inline, record procedures of the same file, and its own looping
;;;    calls, makes no procedure, and holds no loop that is not placed inside
;;;    it: the loops whose only calls are the expansions' slow paths (task
;;;    141's shape).
;;;
;;; It is an estimate: a macro can hide a loop or make one, and a name
;;; rebound inside a loop is taken for the loop's name. The counts say how
;;; common each shape is, not exactly which loops the compiler sees.
;;;
;;; Usage: node repl.js count_loops.scm LABEL FILE...
;;; (`command-line` under repl.js begins with node, repl.js and this file.)
;;; Prints one line of counts for the files together, and one per loop of
;;; task 149's shape, so that the loops can be found again.

(import (scheme base) (scheme read) (scheme write) (scheme file) (scheme process-context) (scheme cxr))

;; ---------------------------------------------------------------------------
;; What the compiler expands inline
;; ---------------------------------------------------------------------------

;; /**
;;  * The primitives with an inline expansion (`inline-expansions` in
;;  * src/compiler/inline.scm), `vector-ref` and `vector-set!` among them,
;;  * whose expansions call a runtime helper.
;;  */
(define inline-primitives
  '(+ - * < > <= >= = car cdr cons pair? null? not eq? eqv? vector-ref vector-set! vector-length
    quotient remainder modulo char=? char<? char>? char<=? char>=? char->integer char? symbol?
    string? vector? boolean? procedure?))

;; ---------------------------------------------------------------------------
;; The loops found
;; ---------------------------------------------------------------------------

;; /**
;;  * A loop found in the source, and what was learned of it while its body
;;  * was walked.
;;  */
(define-record-type loop-record
  (make-loop-record name file tail? nested? simple? calls?)
  loop-record?
  (name loop-name)
  (file loop-file)
  (tail? loop-tail?)
  (nested? loop-nested?)
  (simple? loop-simple? set-loop-simple!)
  (calls? loop-calls? set-loop-calls!))

;; Every loop found, newest first.
(define found '())

;; The record procedures `define-record-type` binds in the file being walked,
;; which the compiler expands inline when the type is the file's own.
(define record-procedures '())

;; ---------------------------------------------------------------------------
;; The walk
;; ---------------------------------------------------------------------------
;;
;; `tails` is what the position walked is in tail position of: the symbol
;; `procedure` for the procedure around it, and each loop record whose body
;; it ends. `loops` is every loop whose body the position is in, within the
;; same procedure, innermost first.

;; /**
;;  * The loop record a name refers to, among loops around a position.
;;  * @param {symbol} name - The name.
;;  * @param {list} loops - Loops around, innermost first.
;;  * @returns {loop-record|boolean}
;;  */
(define (loop-named name loops)
  (cond ((null? loops) #f)
        ((eq? (loop-name (car loops)) name) (car loops))
        (else (loop-named name (cdr loops)))))

;; /**
;;  * Notes, for every loop a position is in, that its body calls something
;;  * other than an expansion or its own looping calls.
;;  * @param {list} loops - The loops around.
;;  * @returns {unspecified}
;;  */
(define (calls-something! loops)
  (for-each (lambda (l) (set-loop-calls! l #t)) loops))

;; /**
;;  * Walks the expressions of a body, the last one in the body's position.
;;  * @param {list} body - The expressions.
;;  * @param {list} tails - What the body's last expression is in tail position of.
;;  * @param {list} loops - The loops around.
;;  * @returns {unspecified}
;;  */
(define (walk-body body tails loops)
  (cond ((not (pair? body)) #f)
        ((null? (cdr body)) (walk (car body) tails loops))
        (else (walk (car body) '() loops) (walk-body (cdr body) tails loops))))

;; /**
;;  * Walks expressions none of which is in tail position.
;;  * @param {list} exprs - The expressions.
;;  * @param {list} loops - The loops around.
;;  * @returns {unspecified}
;;  */
(define (walk-each exprs loops)
  (for-each (lambda (e) (walk e '() loops)) (if (list? exprs) exprs '())))

;; /**
;;  * Walks a procedure's body: a new procedure, in no loop of the one around
;;  * it, though making it is a call as far as a loop around is concerned.
;;  * @param {list} body - The body.
;;  * @param {list} loops - The loops around the procedure's making.
;;  * @returns {unspecified}
;;  */
(define (walk-procedure body loops)
  (calls-something! loops)
  (walk-body body '(procedure) '()))

;; /**
;;  * Enters a loop found at a position, walks its body, and records it.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} tails - What the loop form is in tail position of.
;;  * @param {list} loops - The loops around.
;;  * @param {procedure} walk-inside - Walks the body, given what the body's
;;  *   tail positions are in tail position of and the loops around it.
;;  * @returns {unspecified}
;;  */
(define (enter-loop name tails loops walk-inside)
  (let ((l (make-loop-record name current-file (and (memq 'procedure tails) #t) (pair? loops) #t #f)))
    (set! found (cons l found))
    (set! scope (cons l scope))
    (walk-inside (cons l tails) (cons l loops))
    (set! scope (cdr scope))
    ;; A loop not placed inside its procedure is a call for a loop around it.
    (if (not (and (loop-simple? l) (memq 'procedure tails)))
        (calls-something! loops))
    ;; And a loop that calls something makes the loops around it call it too.
    (if (loop-calls? l) (calls-something! loops))))

;; The file being walked, for the records.
(define current-file "")

;; Every loop whose body the walk is in, across procedures too, innermost
;; first: a call to a loop's name from a procedure made inside it is not a
;; looping call, and the compiler does not place such a loop.
(define scope '())

;; /**
;;  * Walks one expression.
;;  * @param {*} x - The expression.
;;  * @param {list} tails - What it is in tail position of.
;;  * @param {list} loops - The loops around, in this procedure.
;;  * @returns {unspecified}
;;  */
(define (walk x tails loops)
  (cond
    ((symbol? x)
     ;; A loop's name used as a value: not a loop the compiler places.
     (let ((l (loop-named x scope)))
       (if l (set-loop-simple! l #f))))
    ((not (pair? x)) #f)
    ((not (list? x)) #f)
    (else
     (let ((head (car x)))
       (case (and (symbol? head) head)
         ((quote quasiquote define-syntax let-syntax letrec-syntax syntax-rules import include
           include-ci cond-expand export)
          #f)
         ((lambda)
          (if (pair? (cdr x)) (walk-procedure (cddr x) loops)))
         ((case-lambda)
          (calls-something! loops)
          (for-each (lambda (clause) (if (pair? clause) (walk-body (cdr clause) '(procedure) '())))
                    (cdr x)))
         ((define define-values)
          (cond ((and (pair? (cdr x)) (pair? (cadr x)))
                 (walk-procedure (cddr x) loops))
                ((and (pair? (cdr x)) (pair? (cddr x)))
                 (walk-each (cddr x) loops))))
         ((define-record-type)
          (for-each (lambda (spec)
                      (cond ((symbol? spec) (set! record-procedures (cons spec record-procedures)))
                            ((pair? spec)
                             (for-each (lambda (s) (if (symbol? s) (set! record-procedures (cons s record-procedures))))
                                       spec))))
                    (if (pair? (cdr x)) (cddr x) '())))
         ((define-library)
          (for-each (lambda (decl) (if (and (pair? decl) (eq? (car decl) 'begin)) (walk-body (cdr decl) '() '())))
                    (if (pair? (cdr x)) (cddr x) '())))
         ((begin) (walk-body (cdr x) tails loops))
         ((if)
          (if (pair? (cdr x)) (walk (cadr x) '() loops))
          (if (and (pair? (cdr x)) (pair? (cddr x))) (walk-body (list (caddr x)) tails loops))
          (if (and (pair? (cdr x)) (pair? (cddr x)) (pair? (cdddr x))) (walk (cadddr x) tails loops)))
         ((when unless)
          (if (pair? (cdr x))
              (begin (walk (cadr x) '() loops) (walk-body (cddr x) tails loops))))
         ((and or) (walk-body (cdr x) tails loops))
         ((set!) (if (and (pair? (cdr x)) (pair? (cddr x))) (walk (caddr x) '() loops)))
         ((cond)
          (for-each (lambda (clause)
                      (if (pair? clause)
                          (cond ((eq? (car clause) 'else) (walk-body (cdr clause) tails loops))
                                ((and (pair? (cdr clause)) (eq? (cadr clause) '=>))
                                 (calls-something! loops)
                                 (walk (car clause) '() loops)
                                 (walk-each (cddr clause) loops))
                                (else (walk (car clause) '() loops)
                                      (walk-body (cdr clause) tails loops)))))
                    (cdr x)))
         ((case)
          (if (pair? (cdr x))
              (begin
                (walk (cadr x) '() loops)
                (for-each (lambda (clause)
                            (if (pair? clause)
                                (if (and (pair? (cdr clause)) (eq? (cadr clause) '=>))
                                    (begin (calls-something! loops) (walk-each (cddr clause) loops))
                                    (walk-body (cdr clause) tails loops))))
                          (cddr x)))))
         ((let)
          (cond ((and (pair? (cdr x)) (symbol? (cadr x)) (pair? (cddr x)))
                 ;; A named `let`: its inits around it, its body the loop's.
                 (let ((name (cadr x)) (bindings (caddr x)) (body (cdddr x)))
                   (walk-each (map (lambda (b) (if (and (pair? b) (pair? (cdr b))) (cadr b) #f))
                                   (if (list? bindings) bindings '()))
                              loops)
                   (enter-loop name tails loops
                     (lambda (inner-tails inner-loops) (walk-body body inner-tails inner-loops)))))
                ((pair? (cdr x)) (walk-let x tails loops))))
         ((let* letrec letrec* let-values let*-values)
          (if (pair? (cdr x)) (walk-let x tails loops)))
         ((do)
          ;; Its inits around it; its steps, test and body in it, none in tail
          ;; position; its result expressions the loop's exits.
          (if (and (pair? (cdr x)) (pair? (cddr x)) (list? (cadr x)) (pair? (caddr x)))
              (let ((specs (cadr x)) (exit (caddr x)) (body (cdddr x)))
                (walk-each (map (lambda (s) (if (and (pair? s) (pair? (cdr s))) (cadr s) #f)) specs) loops)
                (enter-loop 'do tails loops
                  (lambda (inner-tails inner-loops)
                    (walk-each (map (lambda (s) (if (and (pair? s) (pair? (cdr s)) (pair? (cddr s))) (caddr s) #f))
                                    specs)
                               inner-loops)
                    (walk (car exit) '() inner-loops)
                    (walk-body (cdr exit) (cdr inner-tails) inner-loops)
                    (walk-each body inner-loops))))))
         ((delay delay-force make-promise)
          (walk-procedure (cdr x) loops))
         ((guard)
          (if (pair? (cdr x))
              (begin (calls-something! loops)
                     (walk-each (cddr x) loops)
                     (if (pair? (cadr x))
                         (for-each (lambda (clause) (if (pair? clause) (walk-body clause tails loops)))
                                   (cdadr x))))))
         ((parameterize)
          (calls-something! loops)
          (if (pair? (cdr x)) (walk-each (cddr x) loops)))
         (else
          ;; An application.
          (let ((l (and (symbol? head) (loop-named head scope))))
            (cond (l (if (not (memq l tails)) (set-loop-simple! l #f)))
                  ((and (symbol? head) (or (memq head inline-primitives) (memq head record-procedures))) #f)
                  (else (calls-something! loops)))
            (if (not (symbol? head)) (walk head '() loops))
            (walk-each (cdr x) loops))))))))

;; /**
;;  * Walks a `let` that is not named, or any other binding form: its inits,
;;  * none in tail position, and its body in its own position.
;;  * @param {list} x - The form.
;;  * @param {list} tails - What it is in tail position of.
;;  * @param {list} loops - The loops around.
;;  * @returns {unspecified}
;;  */
(define (walk-let x tails loops)
  (let ((bindings (cadr x)))
    (walk-each (map (lambda (b) (if (and (pair? b) (pair? (cdr b))) (cadr b) #f))
                    (if (list? bindings) bindings '()))
               loops)
    (walk-body (cddr x) tails loops)))

;; ---------------------------------------------------------------------------
;; Reading the files
;; ---------------------------------------------------------------------------

;; /**
;;  * Walks every top-level form of a file, or reports why it cannot be read.
;;  * @param {string} file - Its path.
;;  * @returns {boolean} Whether it was read.
;;  */
(define (walk-file file)
  (set! current-file file)
  (set! record-procedures '())
  (set! scope '())
  (guard (e (#t (display "unreadable: ") (display file) (newline) #f))
    (call-with-input-file file
      (lambda (port)
        (let next ((form (read port)))
          (if (eof-object? form)
              #t
              (begin (walk form '() '()) (next (read port)))))))))

;; /**
;;  * How many of the loops found satisfy a test.
;;  * @param {procedure} keep? - The test.
;;  * @returns {integer}
;;  */
(define (how-many keep?)
  (let count ((ls found) (n 0))
    (cond ((null? ls) n)
          ((keep? (car ls)) (count (cdr ls) (+ n 1)))
          (else (count (cdr ls) n)))))

(let* ((args (cdddr (command-line)))
       (label (car args))
       (files (cdr args))
       (read-ok (let count ((fs files) (n 0))
                  (if (null? fs) n (count (cdr fs) (if (walk-file (car fs)) (+ n 1) n))))))
  (let ((simple (lambda (l) (loop-simple? l))))
    (for-each display
      (list label ": " read-ok " files, " (length found) " loops, "
            (how-many simple) " simple; placed inside "
            (how-many (lambda (l) (and (simple l) (loop-tail? l)))) ", of them calling nothing "
            (how-many (lambda (l) (and (simple l) (loop-tail? l) (not (loop-calls? l))))) "; not in tail position "
            (how-many (lambda (l) (and (simple l) (not (loop-tail? l))))) ", in another loop "
            (how-many (lambda (l) (and (simple l) (not (loop-tail? l)) (loop-nested? l)))) ", calling nothing "
            (how-many (lambda (l) (and (simple l) (not (loop-tail? l)) (not (loop-calls? l)))))))
    (newline)
    (for-each (lambda (l)
                (if (and (simple l) (not (loop-tail? l)))
                    (begin (display "  149: ") (display (loop-name l)) (display " in ") (display (loop-file l))
                           (display (if (loop-nested? l) ", in a loop" ""))
                           (display (if (loop-calls? l) "" ", calls nothing"))
                           (newline))))
              (reverse found))))
