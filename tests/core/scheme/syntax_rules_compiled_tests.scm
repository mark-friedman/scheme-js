;; syntax-rules, compiled
;;
;; A `syntax-rules` macro's clauses are compiled the first time a use needs
;; them: each pattern into a matcher, each template into a transcriber, with
;; what the macro alone decides -- which items the ellipsis follows, which
;; identifiers are literals, what a part under an ellipsis binds and a
;; template under one repeats, what a template's identifier names where the
;; macro was defined -- worked out then (src/core/scheme/syntax_rules.scm).
;; And a procedure's parameters, and the locals its `let`s and body's
;; definitions bind, share a frame of the expander's environment
;; (`env-extend` in src/core/scheme/expander.scm).
;; These check that a macro means the same at every use, whatever is bound
;; where it is used; that every shape of pattern and template transcribes as
;; R7RS 4.3.2 says; that each error is raised where a use needs it; and that
;; a local is found, and shadows, as it did when each had a frame of its own.
;; The names are unusual, since test files share an environment.

(import (srfi 1))

;; /**
;;  * The message and irritants of the error that evaluating a form at top
;;  * level raises, or #f if it raises none.
;;  * @param {*} form - The form.
;;  * @returns {list|boolean} (message irritant ...), or #f.
;;  */
(define (sxc-raised form)
  (guard (e ((error-object? e) (cons (error-object-message e) (error-object-irritants e)))
            (#t (list 'not-an-error-object)))
    (eval form (interaction-environment))
    #f))

(define-syntax sxc-my-cond
  (syntax-rules (else)
    ((_ (else e)) e)
    ((_ (c e) clause ...) (if c e (sxc-my-cond clause ...)))
    ((_) 'none)))

(define-syntax sxc-pairs
  (syntax-rules ()
    ((_ (a b ...) ...) '((a (b ...)) ...))))

(define-syntax sxc-ends
  (syntax-rules ()
    ((_ first middle ... last1 last2) '(first (middle ...) last1 last2))))

(define-syntax sxc-dotted
  (syntax-rules ()
    ((_ a ... . rest) '((a ...) rest))))

(define-syntax sxc-as-vector
  (syntax-rules ()
    ((_ (a ...) ...) '#((a ...) ...))))

(define-syntax sxc-unrepeated
  (syntax-rules ()
    ((_ (a ...) ...) '(a ...))))

(define-syntax sxc-colons
  (syntax-rules ::: ()
    ((_ x :::) '(x ::: (... ...)))))

(define-syntax sxc-escaped
  (syntax-rules ()
    ((_ x) '(x (... ...)))))

(define-syntax sxc-wild
  (syntax-rules ()
    ((_ _ x _) 'x)))

(define-syntax sxc-swap!
  (syntax-rules ()
    ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp)))))

(define-syntax sxc-kind
  (syntax-rules (=>)
    ((_ x => y) 'arrow)
    ((_ x y) 'two)
    ((_ x) 'one)
    ((_ . anything) 'other)))

(test-group "syntax-rules, compiled - a macro means the same at every use"
  (test "the first use and the next ones" '(2 2 3)
        (list (sxc-my-cond (#f 1) (else 2)) (sxc-my-cond (#f 1) (else 2)) (sxc-my-cond (#f 1) (#t 3) (else 4))))
  (test "a literal bound where the macro is used is no literal there, and is again after" '(none 2)
        (list (let ((else #f)) (sxc-my-cond (else 1)))
              (sxc-my-cond (else 2))))
  (test "clauses tried in order, each compiled as it is first tried" '(arrow two one other other)
        (list (sxc-kind 1 => 2) (sxc-kind 1 2) (sxc-kind 1) (sxc-kind) (sxc-kind 1 2 3)))
  (test "hygiene: the template's binding captures nothing of the use's" '(2 1)
        (let ((tmp 1) (other 2)) (sxc-swap! tmp other) (list tmp other)))
  (test "a template's identifier naming a local where the macro is defined" '(11 12)
        (let ((helper (lambda (n) (+ n 10))))
          (let-syntax ((add-ten (syntax-rules () ((_ x) (helper x)))))
            (let ((helper (lambda (n) 'shadowed)))
              (list (add-ten 1) (add-ten 2)))))))

(test-group "syntax-rules, compiled - patterns and templates"
  (test "nested ellipses" '((1 (2 3)) (4 ()) (5 (6))) (sxc-pairs (1 2 3) (4) (5 6)))
  (test "items after an ellipsis" '(1 (2 3) 4 5) (sxc-ends 1 2 3 4 5))
  (test "none between" '(1 () 4 5) (sxc-ends 1 4 5))
  (test "a dotted tail after an ellipsis" '((1 2) 3) (sxc-dotted 1 2 . 3))
  (test "a vector template under an ellipsis" '#((1 2) (3)) (sxc-as-vector (1 2) (3)))
  (test "a sequence used with fewer ellipses, as vectors" '(#(1 2) #(3)) (sxc-unrepeated (1 2) (3)))
  (test "with a macro's own ellipsis, the standard one is an identifier" '(1 2 (... ...)) (sxc-colons 1 2))
  (test "an escaped ellipsis" '(1 ...) (sxc-escaped 1))
  (test "_ matches anything, each time, and binds nothing" 2 (sxc-wild 1 2 3)))

(test-group "syntax-rules, compiled - errors where a use needs them"
  (test "no clause matching" #t
        (pair? (sxc-raised '(sxc-ends 1))))
  (test "a variable bound twice, when its clause is tried" '("syntax-rules: Duplicate pattern variable 'a'")
        (begin
          (eval '(define-syntax sxc-twice (syntax-rules () ((_ a a) 'never) ((_) 'zero)))
                (interaction-environment))
          (sxc-raised '(sxc-twice 1 2))))
  (test "and none where no use matches it" #f
        (sxc-raised '(define sxc-twice-zero (sxc-twice))))
  (test "a repeated template with no sequence in it"
        '("syntax-rules: Ellipsis template must contain at least one pattern variable bound to a list")
        (begin
          (eval '(define-syntax sxc-no-sequence (syntax-rules () ((_ a) '(a ...))))
                (interaction-environment))
          (sxc-raised '(sxc-no-sequence 1))))
  (test "sequences of different lengths repeated together"
        '("syntax-rules: Ellipsis expansion: variable lengths do not match")
        (begin
          (eval '(define-syntax sxc-zip (syntax-rules () ((_ (a ...) (b ...)) '((a b) ...))))
                (interaction-environment))
          (sxc-raised '(sxc-zip (1 2) (3))))))

(test-group "a procedure's locals share a frame"
  (test "a body's definition shadows a parameter" 5
        ((lambda (x) (define x 5) x) 1))
  (test "and a rest parameter" 5
        ((lambda args (define args 5) args) 1 2))
  (test "an inner let shadows an outer one, and the outer is seen again after" '(2 1)
        (let ((x 1)) (list (let ((x 2)) x) x)))
  (test "the body's definitions see each other, defined in any order" '(#t #f)
        ((lambda ()
           (define (sxc-even? n) (if (= n 0) #t (sxc-odd? (- n 1))))
           (define (sxc-odd? n) (if (= n 0) #f (sxc-even? (- n 1))))
           (list (sxc-even? 10) (sxc-odd? 10)))))
  (test "a lambda of three hundred parameters" 299
        (apply (eval `(lambda ,(map (lambda (i) (string->symbol (string-append "p" (number->string i))))
                                    (iota 300))
                        p299)
                     (interaction-environment))
               (iota 300)))
  (test "a body of three hundred definitions, the last calling the first" 0
        ((eval `(lambda ()
                  ,@(map (lambda (i)
                           (let ((name (string->symbol (string-append "d" (number->string i)))))
                             (if (= i 0)
                                 `(define (,name) 0)
                                 `(define (,name) (d0)))))
                         (iota 300))
                  (d299))
               (interaction-environment)))))
