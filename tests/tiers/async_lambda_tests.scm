;; async-lambda: procedures that wait for promises with `await`.
;;
;; An async-lambda returns a promise of its body's value, and an `await` in
;; its body waits for a promise to settle, wherever in the body it is: in a
;; binding, a test, an argument, a loop. Each test here is `test-async`, which
;; reports once the promise it is given settles. `js-promise-all` gives a
;; vector of what its promises fulfil with.

(import (scheme base)
        (scheme-js promise))

;; /**
;;  * A promise already fulfilled with a value.
;;  * @param {*} value - The value.
;;  * @returns {promise}
;;  */
(define (soon value) (js-promise-resolve value))

;; /**
;;  * A promise rejected with a reason, its rejection handled where the test
;;  * looks at it.
;;  * @param {*} reason - The reason.
;;  * @returns {promise}
;;  */
(define (refused reason) (js-promise-reject reason))

;; /**
;;  * What a promise settles to, as a promise that always fulfils: the value it
;;  * fulfils with, or `(rejected reason)`.
;;  * @param {promise} p - The promise.
;;  * @returns {promise}
;;  */
(define (outcome p)
  (js-promise-catch p (lambda (reason)
                        (list 'rejected (if (error-object? reason)
                                            (error-object-message reason)
                                            reason)))))

(test-group "async-lambda: what it returns"
  (test "a promise, with no await" #t (js-promise? ((async-lambda () 1))))
  (test-async "of the body's value" 3 ((async-lambda (x) (+ x 1)) 2))
  (test-async "of the last of several expressions" 'last ((async-lambda () 1 2 'last)))
  (test-async "a promise the body returns is the one waited for" 7
    ((async-lambda () (soon 7))))
  (test-async "a rest parameter" '(1 2 3) ((async-lambda args (await (soon args))) 1 2 3))
  (test-async "quoted data mentioning await is data" '(await x) ((async-lambda () '(await x)))))

(test-group "async-lambda: await in bindings and sequences"
  (test-async "one await bound by let, the body's only expression" 11
    ((async-lambda (x) (let ((v (await (soon (* x 2))))) (+ v 1))) 5))
  (test-async "await of a value that is not a promise" 4 ((async-lambda () (await 4))))
  (test-async "two awaits, the second using the first" 12
    ((async-lambda (x)
       (let ((a (await (soon (+ x 1)))))
         (let ((b (await (soon (* a 2)))))
           (+ a b))))
     3))
  (test-async "let with several bindings, some awaited" '(1 2 3)
    ((async-lambda () (let ((a 1) (b (await (soon 2))) (c (await (soon 3)))) (list a b c)))))
  (test-async "a let's bindings do not see one another" '(outer 2)
    ((async-lambda ()
       (let ((a 'outer))
         (let ((a (await (soon 1))) (b (list a)))
           (list (car b) (+ a 1)))))))
  (test-async "let*, each binding seeing the last" 7
    ((async-lambda () (let* ((a (await (soon 1))) (b (+ a (await (soon 2)))) (c (+ a b))) (+ a b c -1)))))
  (test-async "awaits in a sequence keep their order" '(a b c)
    ((async-lambda ()
       (let ((log '()))
         (set! log (cons (await (soon 'a)) log))
         (await (soon #f))
         (set! log (cons 'b log))
         (set! log (cons (await (soon 'c)) log))
         (reverse log)))))
  (test-async "begin with an await in it" 2
    ((async-lambda () (begin (await (soon 1)) (await (soon 2))))))
  (test-async "an internal define with an await" 9
    ((async-lambda (x)
       (define a (await (soon x)))
       (define (square n) (* n n))
       (square a))
     3))
  (test-async "an internal procedure that a later definition's await follows" 10
    ((async-lambda ()
       (define (double n) (* 2 n))
       (define a (await (soon 5)))
       (double a))))
  (test-async "set! of an awaited value" 8
    ((async-lambda () (let ((v 0)) (set! v (await (soon 8))) v)))))

(test-group "async-lambda: await in expressions"
  (test-async "in a call's arguments, left to right" '(1 2 3)
    ((async-lambda () (list (await (soon 1)) 2 (await (soon 3))))))
  (test-async "as the procedure called" 5
    ((async-lambda () ((await (soon (lambda (n) (+ n 1)))) 4))))
  (test-async "nested in arguments" 10
    ((async-lambda () (+ 1 (* 3 (await (soon (+ (await (soon 1)) 2))))))))
  (test-async "in an if's test" 'yes
    ((async-lambda (x) (if (await (soon (> x 0))) 'yes 'no)) 1))
  (test-async "in one arm of an if and not the other" #(pos neg)
    (let ((sign (async-lambda (x) (if (> x 0) (await (soon 'pos)) 'neg))))
      (js-promise-all (list (sign 1) (sign -1)))))
  (test-async "what follows an if with an await in one arm runs once, either way" #((pos 1) (neg 1))
    (let ((tagged (async-lambda (x)
                    (let ((runs 0))
                      (let ((tag (if (> x 0) (await (soon 'pos)) 'neg)))
                        (set! runs (+ runs 1))
                        (list tag runs))))))
      (js-promise-all (list (tagged 1) (tagged -1)))))
  (test-async "cond, its tests and its arms" #(small big other)
    (let ((size (async-lambda (n)
                  (cond ((await (soon (< n 10))) 'small)
                        ((< n 100) (await (soon 'big)))
                        (else 'other)))))
      (js-promise-all (list (size 1) (size 50) (size 500)))))
  (test-async "cond with =>" 3
    ((async-lambda () (cond ((await (soon 2)) => (lambda (v) (+ v 1))) (else 0)))))
  (test-async "case on an awaited key" 'two
    ((async-lambda () (case (await (soon 2)) ((1) 'one) ((2) 'two) (else 'many)))))
  (test-async "when and unless" '(ran #t)
    ((async-lambda ()
       (let ((log '()))
         (when (await (soon #t)) (set! log (cons 'ran log)))
         (unless (await (soon #t)) (set! log (cons 'did-not log)))
         (list (car log) (null? (cdr log)))))))
  (test-async "and, stopping at the first false" '(#f 0)
    ((async-lambda ()
       (let ((later 0))
         (let ((v (and (await (soon #f)) (begin (set! later 1) #t))))
           (list v later))))))
  (test-async "or, stopping at the first true" 'first
    ((async-lambda () (or (await (soon 'first)) (await (soon 'second)))))))

(test-group "async-lambda: loops"
  (test-async "a named let awaiting in every iteration" 45
    ((async-lambda ()
       (let loop ((i 0) (sum 0))
         (if (= i 10)
             sum
             (loop (+ i 1) (+ sum (await (soon i)))))))))
  (test-async "a named let awaiting in some iterations" 45
    ((async-lambda ()
       (let loop ((i 0) (sum 0))
         (cond ((= i 10) sum)
               ((even? i) (loop (+ i 1) (+ sum (await (soon i)))))
               (else (loop (+ i 1) (+ sum i))))))))
  (test-async "a named let's value used after it" 46
    ((async-lambda ()
       (let ((total (let loop ((i 0) (sum 0))
                      (if (= i 10) sum (loop (+ i 1) (+ sum (await (soon i))))))))
         (+ total 1)))))
  (test-async "ten thousand iterations awaiting" 49995000
    ((async-lambda ()
       (let loop ((i 0) (sum 0))
         (if (= i 10000) sum (loop (+ i 1) (+ sum (await (soon i)))))))))
  (test-async "a do loop awaiting" '(4 3 2 1 0)
    ((async-lambda ()
       (do ((i 0 (+ i 1))
            (acc '() (cons (await (soon i)) acc)))
           ((= i 5) acc)))))
  (test-async "a named let with no await is an ordinary loop" 10
    ((async-lambda () (let loop ((i 0)) (if (< i 10) (loop (+ i 1)) i))))))

(test-group "async-lambda: errors"
  (test-async "a rejected await rejects its promise" '(rejected no)
    (outcome ((async-lambda () (await (refused 'no)) 'not-here))))
  (test-async "an error after an await rejects its promise" '(rejected "late")
    (outcome ((async-lambda () (await (soon 1)) (error "late")))))
  (test-async "an error before any await rejects its promise" '(rejected "early")
    (outcome ((async-lambda () (error "early") (await (soon 1))))))
  (test-async "guard takes a rejected await" '(caught no)
    ((async-lambda ()
       (guard (e (#t (list 'caught e)))
         (await (refused 'no))
         'not-here))))
  (test-async "guard takes an error raised after an await" '(caught "after")
    ((async-lambda ()
       (guard (e ((error-object? e) (list 'caught (error-object-message e))))
         (await (soon 1))
         (error "after")))))
  (test-async "guard's value when nothing is raised, and what follows it" '(fine 1)
    ((async-lambda ()
       (let ((v (guard (e (#t 'caught)) (await (soon 'fine)))))
         (list v (await (soon 1)))))))
  (test-async "an await in guard's clause" '(handled 2)
    ((async-lambda ()
       (guard (e (#t (list 'handled (await (soon 2)))))
         (await (refused 'no))))))
  (test-async "guard raises again what no clause takes" '(rejected other)
    (outcome ((async-lambda ()
                (guard (e ((string? e) 'string))
                  (await (refused 'other)))))))
  (test-async "an outer guard takes what an inner one raises again" 'outer
    ((async-lambda ()
       (guard (e ((symbol? e) 'outer))
         (guard (e ((string? e) 'inner))
           (await (refused 'other))))))))

(test-group "async-lambda: calling and composing"
  (define add-later (async-lambda (a b) (+ (await (soon a)) b)))
  (test-async "an async-lambda awaiting another" 6
    ((async-lambda () (* 2 (await (add-later 1 2))))))
  (test-async "async-lambdas run at once, awaited together" #(3 7)
    (js-promise-all (list (add-later 1 2) (add-later 3 4))))
  (test-async "an async-lambda defined inside one" 12
    ((async-lambda ()
       (let ((inner (async-lambda (n) (* n (await (soon 3))))))
         (await (inner 4))))))
  (test-async "a closure made after an await sees the awaited value" 15
    ((async-lambda ()
       (let ((a (await (soon 5))))
         (let ((f (lambda (n) (* a n))))
           (f (await (soon 3)))))))))

(test-group "async-lambda: more binding forms"
  (test-async "letrec whose init waits" 120
    ((async-lambda ()
       (letrec ((n (await (soon 5)))
                (fact (lambda (k) (if (= k 0) 1 (* k (fact (- k 1)))))))
         (fact n)))))
  (test-async "letrec whose body waits, its procedures mutually recursive" '(#t #f)
    ((async-lambda ()
       (letrec ((even? (lambda (n) (if (= n 0) #t (odd? (- n 1)))))
                (odd? (lambda (n) (if (= n 0) #f (even? (- n 1))))))
         (list (even? (await (soon 10))) (even? (await (soon 7))))))))
  (test-async "let-values of an awaited value" '(1 (2 3))
    ((async-lambda ()
       (let-values (((a . rest) (apply values (await (soon '(1 2 3))))))
         (list a rest)))))
  (test-async "let-values holding several values while a later init waits" '(1 2 3)
    ((async-lambda ()
       (let-values (((a b) (values 1 2)) ((c) (await (soon 3))))
         (list a b c)))))
  (test-async "let*-values, each seeing the last" '(1 2 3)
    ((async-lambda ()
       (let*-values (((a) (await (soon 1))) ((b c) (values (+ a 1) (+ a (await (soon 2))))))
         (list a b c)))))
  (test-async "an argument's value is taken before a later argument waits" '(0 1)
    ((async-lambda ()
       (let ((x 0))
         (list x (begin (set! x 1) (await (soon x))))))))
  (test-async "a named let whose own calls are not its result" 10
    ((async-lambda ()
       (let count ((n 4))
         (if (= n 0) 0 (+ n (count (- n (await (soon 1))))))))))
  (test-async "a do loop with no step for a variable" '(3 x)
    ((async-lambda ()
       (do ((i 0 (+ i 1)) (tag 'x))
           ((= i (await (soon 3))) (list i tag)))))))

(test-group "async-lambda: what crosses a wait"
  (test-async "a character waited for, and returned" #\a
    ((async-lambda () (await (soon #\a)))))
  (test-async "a character made after a wait" #\b
    ((async-lambda () (await (soon 1)) (integer->char 98))))
  (test-async "an inexact integer stays inexact" 2.
    ((async-lambda () (* 1 (await (soon 2.))))))
  (test-async "an exact integer beyond 2^53" 123456789012345678901234567890
    ((async-lambda () (await (soon 1)) 123456789012345678901234567890)))
  (test-async "a mutable string is the same string" #t
    ((async-lambda ()
       (let ((s (make-string 2 #\z)))
         (eq? s (await (soon s)))))))
  (test-async "a raise of what is not an error, after a wait, rejects with it" '(rejected boom)
    (outcome ((async-lambda () (await (soon 1)) (raise 'boom)))))
  (test-async "guard takes what is raised after a wait as it was raised" 'symbol
    ((async-lambda ()
       (guard (e ((symbol? e) 'symbol) ((error-object? e) 'error-object))
         (await (soon 1))
         (raise 'boom))))))

(test-group "async-lambda: syntax"
  (define async-environment (environment '(scheme base) '(scheme-js promise)))
  (test-error "await outside an async-lambda" "await"
    (eval '(await 1) async-environment))
  (test-error "await inside a lambda in an async-lambda" "await"
    (eval '(async-lambda () (lambda () (await 1))) async-environment))
  (test-error "await inside parameterize" "await"
    (eval '(async-lambda (p) (parameterize ((p 1)) (await 2))) async-environment)))
