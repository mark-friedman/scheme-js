;; match_clause_chain_tests.scm -- SRFI 241 `match`, alike in either tier.
;;
;; `match` tries its clauses in order, and a clause that fails -- a test of its
;; pattern, a guard, an element under an ellipsis -- goes on to the next. Each
;; clause is expanded as a loop entered once whose body is the clause, and a
;; failure goes round it with a flag that sends it on to the next clause
;; (`prepare-clause` in src/extras/scheme/match.scm), a loop the compiler
;; places inside the procedure rather than making a closure of it. These
;; check that a program sees what SRFI 241 says wherever a failure comes from,
;; where the match's value is wanted rather than returned, where a body calls
;; in tail position, where a continuation is taken in a clause reached by
;; failing others and resumed, and where a closure made in such a clause keeps
;; its bindings.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js); each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second
;; call.

(import (srfi 1) (srfi 241))

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * The message of the error a thunk raises, or #f if it raises none.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {string|boolean}
;;  */
(define (error-message thunk)
  (guard (e ((error-object? e) (error-object-message e)))
    (thunk)
    #f))

;; /**
;;  * Which clause a datum matches, each clause failing at a different depth
;;  * of its pattern: at the head, at the second element, at the end of the
;;  * list, and in a nested list.
;;  * @param {*} x - The datum.
;;  * @returns {list}
;;  */
(define (shape x)
  (match x
    ((point ,a) (list 'point a))
    ((pair ,a ,b) (list 'pair a b))
    ((pair ,a) (list 'single a))
    ((box (inner ,v)) (list 'boxed v))
    ((box ,v) (list 'box v))
    (#(,a ,b) (list 'vector2 a b))
    (,_ 'other)))

;; /**
;;  * Which clause a number matches, by guards that fail in turn.
;;  * @param {*} x - The datum.
;;  * @returns {symbol}
;;  */
(define (classify x)
  (match x
    (,n (guard (number? n) (< n 0)) 'negative)
    (,n (guard (number? n) (= n 0)) 'zero)
    (,n (guard (number? n)) 'positive)
    ((,a . ,_) (guard (symbol? a)) 'tagged)
    (,_ 'other)))

;; /**
;;  * A list of numbers summed, a list holding anything else failing under the
;;  * ellipsis and going on to the next clause.
;;  * @param {*} x - The datum.
;;  * @returns {*}
;;  */
(define (sum-or-count x)
  (match x
    ((,n ...) (guard (every-number? n)) (apply + n))
    (((,k . ,v) ...) (list 'alist (length k)))
    ((,x ...) (list 'count (length x)))
    (,_ 'not-a-list)))

;; /**
;;  * Whether every element of a list is a number.
;;  * @param {list} xs - The list.
;;  * @returns {boolean}
;;  */
(define (every-number? xs)
  (or (null? xs) (and (number? (car xs)) (every-number? (cdr xs)))))

;; /**
;;  * One more than what a match gives, so that the match's value is wanted
;;  * where it is rather than returned.
;;  * @param {*} x - The datum.
;;  * @returns {number}
;;  */
(define (plus-one x)
  (+ 1 (match x
         ((a ,n) n)
         ((b ,n) (* 2 n))
         (,_ 0))))

;; /**
;;  * Counts down to zero, the count going round through a clause reached by
;;  * failing the one before it, in tail position.
;;  * @param {integer} n - Where to start.
;;  * @returns {symbol}
;;  */
(define (count-down n)
  (match n
    (0 'done)
    (,k (count-down (- k 1)))))

;; /**
;;  * An arithmetic expression simplified, the catamorphisms of a clause
;;  * reached by failing others run after its guard.
;;  * @param {*} e - The expression.
;;  * @returns {*}
;;  */
(define (simplify e)
  (match e
    ((add 0 ,(b)) b)
    ((add ,(a) 0) a)
    ((add ,(a) ,(b)) (if (and (number? a) (number? b)) (+ a b) (list 'add a b)))
    ((mul 1 ,(b)) b)
    ((mul ,(a) ,(b)) (if (and (number? a) (number? b)) (* a b) (list 'mul a b)))
    (,x x)))

;; /**
;;  * Sixteen clauses, each a different symbol, reached in turn.
;;  * @param {symbol} s - The symbol.
;;  * @returns {integer}
;;  */
(define (sixteen s)
  (match s
    (s0 0) (s1 1) (s2 2) (s3 3) (s4 4) (s5 5) (s6 6) (s7 7)
    (s8 8) (s9 9) (s10 10) (s11 11) (s12 12) (s13 13) (s14 14) (s15 15)))

;; /**
;;  * A match inside a loop over a list, each element going to a different
;;  * clause, the loop going round from inside the clauses.
;;  * @param {list} xs - The list.
;;  * @returns {list} The counts of each kind, as (numbers symbols others).
;;  */
(define (count-kinds xs)
  (let loop ((xs xs) (numbers 0) (symbols 0) (others 0))
    (if (null? xs)
        (list numbers symbols others)
        (match (car xs)
          (,n (guard (number? n)) (loop (cdr xs) (+ numbers 1) symbols others))
          (,s (guard (symbol? s)) (loop (cdr xs) numbers (+ symbols 1) others))
          (,_ (loop (cdr xs) numbers symbols (+ others 1)))))))

;; /**
;;  * A closure made in a clause reached by failing the one before, over the
;;  * clause's pattern variable.
;;  * @param {*} x - The datum.
;;  * @returns {procedure}
;;  */
(define (adder x)
  (match x
    ((times ,k) (lambda (y) (* k y)))
    ((plus ,k) (lambda (y) (+ k y)))))

;; The continuation taken in `resumable`'s second clause.
(define saved #f)

;; /**
;;  * Takes a continuation in a clause reached by failing the first, and gives
;;  * the clause's variable plus what the continuation is called with.
;;  * @param {*} x - The datum.
;;  * @returns {*}
;;  */
(define (resumable x)
  (match x
    ((first ,a) a)
    ((second ,a) (+ a (call/cc (lambda (k) (set! saved k) 0))))
    (,_ 'none)))

;; /**
;;  * How many times a match evaluated its operand.
;;  * @returns {integer}
;;  */
(define (evaluations)
  (let ((count 0))
    (match (begin (set! count (+ count 1)) '(c 3))
      ((a ,_) 'a)
      ((b ,_) 'b)
      ((c ,_) 'c))
    count))

;; /**
;;  * A match with no clause for some data.
;;  * @param {*} x - The datum.
;;  * @returns {*}
;;  */
(define (partial x)
  (match x
    ((only ,a) a)
    (,n (guard (number? n)) n)))

;; Each called twice, for the tier to compile.
(for-each (lambda (thunk) (thunk) (thunk))
          (list (lambda () (shape '(pair 1 2)))
                (lambda () (classify 3))
                (lambda () (sum-or-count '(1 2)))
                (lambda () (plus-one '(b 2)))
                (lambda () (count-down 3))
                (lambda () (simplify '(add 1 2)))
                (lambda () (sixteen 's3))
                (lambda () (count-kinds '(1 a "s")))
                (lambda () (adder '(plus 1)))
                (lambda () (evaluations))
                (lambda () (partial 1))
                (lambda () (resumable '(first 1)))))

(test-group "match - a failure goes on to the next clause"
  (test "failing at the head, the second element, the end, a nested list"
        '((point 1) (pair 1 2) (single 1) (boxed 9) (box (outer 9)) (box 4) other)
        (map shape '((point 1) (pair 1 2) (pair 1) (box (inner 9)) (box (outer 9)) (box 4) (pair 1 2 3))))
  (test "a vector of two, and of three" '((vector2 a b) other) (map shape '(#(a b) #(a b c))))
  (test "guards failing in turn" '(negative zero positive tagged other other)
        (map classify (list -1 0 7 '(a b) '(1 b) "s")))
  (test "an element under an ellipsis failing" '(6 (alist 2) (count 3) not-a-list)
        (map sum-or-count (list '(1 2 3) '((a . 1) (b . 2)) '(1 a 2) 5)))
  (test "catamorphisms of a clause reached by failing others"
        '(3 x (add x 2) (mul x 6) y 12)
        (map simplify '((add 1 2) (add 0 x) (add x (add 1 1)) (mul (add 0 x) (mul 2 3))
                        (mul 1 y) (mul (add 1 2) 4))))
  (test "sixteen clauses, each reached" (iota 16)
        (map sixteen '(s0 s1 s2 s3 s4 s5 s6 s7 s8 s9 s10 s11 s12 s13 s14 s15)))
  (test "the operand evaluated once" 1 (evaluations))
  (test "no clause matching is an error" '(5 7 "match: no matching clause")
        (list (partial '(only 5)) (partial 7) (error-message (lambda () (partial 'x))))))

(test-group "match - where its value goes"
  (test "wanted where it is" '(5 5 1) (map plus-one '((b 2) (a 4) (c 9))))
  (test "a body's tail call, a million times round" 'done (count-down 1000000))
  (test "a loop going round from inside its clauses" '(3 2 1)
        (count-kinds '(1 a 2 "s" b 3)))
  (test "a closure over a clause's variable" '(10 7)
        (list ((adder '(times 2)) 5) ((adder '(plus 2)) 5))))

(test-group "match - a continuation taken in a clause reached by failing one"
  (test "resumed, the clause goes on with its variable" '(10 15)
        (let* ((results '())
               (value (resumable '(second 10))))
          (set! results (cons value results))
          (if (= (length results) 1) (saved 5))
          (reverse results))))

(test-group "match - compiled"
  (test "the procedures are compiled where the tier is attached" *tier-attached*
        (and (compiled? shape) (compiled? classify) (compiled? sum-or-count)
             (compiled? plus-one) (compiled? count-down) (compiled? simplify)
             (compiled? sixteen) (compiled? count-kinds) (compiled? adder)
             (compiled? partial) (compiled? resumable))))
