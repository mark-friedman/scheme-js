;; expand.scm -- the expander's and the lowering's walks, run by the command
;; line, which expands and runs what `eval` is given: a body of 20,000
;; expressions, a macro use whose ellipsis matches 20,000 forms, and a
;; procedure with a body of 3,000 calls, defined and called until the tier has
;; compiled it. Each line is milliseconds, the best of three.
(import (scheme base) (scheme write) (scheme time) (scheme eval) (scheme repl))

;; /**
;;  * The integers from 0 below n.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (numbers-below n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

;; /**
;;  * Prints the best of three timings of a thunk, in milliseconds.
;;  * @param {string} name - What is timed.
;;  * @param {procedure} thunk - What to time.
;;  */
(define (time-it name thunk)
  (let best ((tries 0) (fastest #f))
    (if (< tries 3)
        (let ((start (current-jiffy)))
          (thunk)
          (let ((ms (/ (* 1000.0 (- (current-jiffy) start)) (jiffies-per-second))))
            (best (+ tries 1) (if (or (not fastest) (< ms fastest)) ms fastest))))
        (begin (display name) (display ": ") (display (/ (round (* 10 fastest)) 10)) (display " ms") (newline)))))

(define long-body
  (cons 'let (cons '((n 0)) (append (map (lambda (i) '(set! n (+ n 1))) (numbers-below 20000)) '(n)))))

(define long-macro-use
  (list 'let '()
        '(define-syntax my-list (syntax-rules () ((_ x ...) (list x ...))))
        (cons 'my-list (numbers-below 20000))))

(define calls 0)

;; A procedure of 3,000 calls, a fresh name each time so the tier compiles it
;; again; defined, then called until it is compiled.
(define (long-procedure-compiled round)
  (let ((name (string->symbol (string-append "long-procedure-" (number->string round)))))
    (eval (cons 'define (cons (list name 'g) (map (lambda (i) (list 'g i)) (numbers-below 3000))))
          (interaction-environment))
    (let ((procedure (eval name (interaction-environment))))
      (procedure (lambda (i) (set! calls (+ calls 1))))
      (procedure (lambda (i) (set! calls (+ calls 1))))
      (procedure (lambda (i) (set! calls (+ calls 1)))))))

(time-it "a body of 20,000 expressions" (lambda () (eval long-body (interaction-environment))))
(time-it "an ellipsis matching 20,000 forms" (lambda () (eval long-macro-use (interaction-environment))))
(let ((round 0))
  (time-it "a procedure of 3,000 calls, defined and compiled"
           (lambda () (set! round (+ round 1)) (long-procedure-compiled round))))
