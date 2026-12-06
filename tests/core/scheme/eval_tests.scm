;; (scheme eval) library tests
;;
;; Tests for eval, environment, interaction-environment

(test-group "(scheme eval) tests"
  
  ;; ===== eval basic tests =====
  
  (test "eval simple arithmetic"
    (eval '(+ 1 2) (interaction-environment))
    3)
  
  (test "eval quote"
    (eval '(quote hello) (interaction-environment))
    'hello)
  
  (test "eval list construction"
    (eval '(list 1 2 3) (interaction-environment))
    '(1 2 3))
  
  (test "eval lambda application"
    (eval '((lambda (x) (* x x)) 5) (interaction-environment))
    25)
  
  (test "eval if expression true"
    (eval '(if #t 'yes 'no) (interaction-environment))
    'yes)
  
  (test "eval if expression false"
    (eval '(if #f 'yes 'no) (interaction-environment))
    'no)
  
  ;; ===== eval with definitions =====
  
  (test "eval define then use"
    (begin
      (eval '(define eval-test-var 42) (interaction-environment))
      (eval 'eval-test-var (interaction-environment)))
    42)
  
  (test "eval define procedure"
    (begin
      (eval '(define (eval-test-add x y) (+ x y)) (interaction-environment))
      (eval '(eval-test-add 3 4) (interaction-environment)))
    7)
  
  ;; ===== eval with let =====
  
  (test "eval let expression"
    (eval '(let ((x 10) (y 20)) (+ x y)) (interaction-environment))
    30)
  
  (test "eval nested let"
    (eval '(let ((x 5))
             (let ((y 10))
               (* x y)))
          (interaction-environment))
    50)
  
  ;; ===== environment tests =====
  
  (test "interaction-environment returns env"
    (not (eq? (interaction-environment) #f))
    #t)
  
  (test "environment makes an environment of its import sets, not the interaction environment"
    #f
    (eq? (environment '(scheme base)) (interaction-environment)))
  
  ;; ===== eval with quasiquote =====
  
  (test "eval quasiquote"
    (eval '`(a b c) (interaction-environment))
    '(a b c))
  
  (test "eval quasiquote with unquote"
    (eval (list 'quasiquote (list 'a (list 'unquote '(+ 1 2)) 'c))
          (interaction-environment))
    '(a 3 c))
  
  ;; ===== eval error handling =====
  
  (test "eval with malformed expression"
    (guard (e (#t 'error-caught))
      (eval '(1 2 3) (interaction-environment)))  ; 1 is not a procedure
    'error-caught)
  
  ) ;; end test-group

;; eval called where the environment around the call is not the one eval is
;; given: inside procedures, not in tail position.
(define eval-shadowed 'global)

(test-group "eval inside a procedure"
  (test "looks names up in the environment it is given"
    (let ((eval-shadowed 'local))
      (let ((found (eval 'eval-shadowed (interaction-environment))))
        found))
    'global)

  (test "defines in the environment it is given, not the procedure's"
    (begin
      (let ((env (interaction-environment)))
        (eval '(define eval-defined-from-a-procedure 'there) env)
        'done)
      (eval 'eval-defined-from-a-procedure (interaction-environment)))
    'there))

;; The expander notes which of a closed unit's variables the code it expands
;; assigns, by `set!` or by a definition after the first, before that code
;; runs: the compiler copies a small procedure's body where it is called only
;; from a variable none assigns (`inlinable-callee` in src/compiler/driver.scm).
(test-group "eval - the variables expanded code assigns"
  (let ((env (environment '(scheme base))))
    (eval '(define (kept x) x) env)
    (eval '(define (redefined x) x) env)
    (eval '(define (assigned x) x) env)
    (eval '(define (assigner) (set! assigned car)) env)
    (test "not a variable defined once" #f (%environment-assigned? env 'kept))
    (test "a variable a set! assigns, as soon as the set! is expanded, before it runs" #t
          (%environment-assigned? env 'assigned))
    (test "and not the procedure the set! is in" #f (%environment-assigned? env 'assigner))
    (test "a variable defined once so far is not" #f (%environment-assigned? env 'redefined))
    (eval '(define (redefined x) 'again) env)
    (test "but defined again, it is" #t (%environment-assigned? env 'redefined))
    (test "an import is not" #f (%environment-assigned? env 'cadr))
    (eval '(define (cadr x) 'own) env)
    (test "but defined over, it is: the variable held the import first" #t
          (%environment-assigned? env 'cadr))))
