;; quasiquote_sharing_tests.scm -- `quasiquote`'s constant parts, alike in
;; either tier.
;;
;; R7RS 4.2.8 lets a quasiquote expression return literal structure for any
;; part that is not rebuilt at run time, and says that parts that need no
;; rebuilding always are literal. The expander makes each part of a template
;; with nothing unquoted in it, and each list's tail of such elements, one
;; literal (`quasi` in src/core/scheme/expander.scm), so that a template's
;; constant parts are made once rather than each time it is evaluated. These
;; check that what a template builds is what it built before, everywhere a
;; constant part can be -- an element, a list's tail, a vector, a whole
;; template, an inner quasiquote -- that the constant parts are the same
;; objects each time and the rest new, and that what is unquoted or spliced
;; is still evaluated, in order.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js); each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second
;; call.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * A template with an unquoted element before a constant tail.
;;  * @param {*} x - What is unquoted.
;;  * @returns {list}
;;  */
(define (tagged x) `(tag ,x a b c))

;; /**
;;  * A template whose constant elements are lists and a vector, on either side
;;  * of what is unquoted.
;;  * @param {*} x - What is unquoted.
;;  * @returns {list}
;;  */
(define (nested x) `((p q) ,x (r (s)) #(1 2)))

;; /**
;;  * A template with nothing unquoted.
;;  * @returns {list}
;;  */
(define (constant) `(a (b c) #(d)))

;; /**
;;  * A list spliced in before a constant tail, and one spliced at the end.
;;  * @param {list} xs - What is spliced.
;;  * @returns {list}
;;  */
(define (spliced xs) (list `(head ,@xs mid end) `(head ,@xs)))

;; /**
;;  * An unquoted tail after constant elements, and a constant dotted tail.
;;  * @param {*} x - What is unquoted.
;;  * @returns {list}
;;  */
(define (dotted x) (list `(a b . ,x) `(,x b . c)))

;; /**
;;  * A vector, with something unquoted and without.
;;  * @param {*} x - What is unquoted.
;;  * @returns {list}
;;  */
(define (vectors x) (list `#(a ,x c) `#(a b c) `#()))

;; /**
;;  * An inner quasiquote whose unquote belongs to it, and one with an unquote
;;  * of the outer.
;;  * @param {*} x - What the outer unquotes.
;;  * @returns {list}
;;  */
(define (inner x) (list `(a `(b ,x)) `(a `(b ,,x))))

;; /**
;;  * Forty elements, the last thirty constant: built as a long list is.
;;  * @param {*} x - What is unquoted.
;;  * @returns {list}
;;  */
(define (long x)
  `(,x ,x ,x ,x ,x ,x ,x ,x ,x ,x
    0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29))

;; /**
;;  * The order a template's unquoted and spliced parts were evaluated in, with
;;  * constant parts among them.
;;  * @returns {list} The result and the order.
;;  */
(define (evaluation-order)
  (let* ((log '())
         (note (lambda (x) (set! log (cons x log)) x))
         (result `(k ,(note 1) (m n) ,@(list (note 2)) o ,(note 3) p q)))
    (list result (reverse log))))

;; /**
;;  * The integers below n, in order.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (iota-list n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

;; Each called twice, for the tier to compile.
(for-each (lambda (thunk) (thunk) (thunk))
          (list (lambda () (tagged 1))
                (lambda () (nested 1))
                (lambda () (constant))
                (lambda () (spliced '(1)))
                (lambda () (dotted 1))
                (lambda () (vectors 1))
                (lambda () (inner 1))
                (lambda () (long 1))
                (lambda () (evaluation-order))))

(test-group "quasiquote - what a template builds"
  (test "an unquoted element before a constant tail" '(tag 1 a b c) (tagged 1))
  (test "constant lists and a vector about it" '((p q) 9 (r (s)) #(1 2)) (nested 9))
  (test "nothing unquoted" '(a (b c) #(d)) (constant))
  (test "spliced before a constant tail, and at the end" '((head 1 2 mid end) (head 1 2))
        (spliced '(1 2)))
  (test "spliced nothing" '((head mid end) (head)) (spliced '()))
  (test "an unquoted tail, and a constant dotted tail" '((a b . z) (z b . c)) (dotted 'z))
  (test "vectors" '(#(a 5 c) #(a b c) #()) (vectors 5))
  (test "an inner quasiquote" '((a (quasiquote (b (unquote x)))) (a (quasiquote (b (unquote 7)))))
        (inner 7))
  (test "a long list with a constant tail" (append (make-list 10 'x) (iota-list 30)) (long 'x))
  (test "unquoted and spliced parts evaluated in order" '((k 1 (m n) 2 o 3 p q) (1 2 3))
        (evaluation-order)))

(test-group "quasiquote - constant parts made once"
  (test "a constant tail is the same each time" #t (eq? (cddr (tagged 1)) (cddr (tagged 2))))
  (test "the pairs before it are new" #f (eq? (tagged 1) (tagged 1)))
  (test "a constant element is the same each time" '(#t #t #t)
        (let ((a (nested 1)) (b (nested 2)))
          (list (eq? (car a) (car b)) (eq? (cddr a) (cddr b)) (eq? (cadddr a) (cadddr b)))))
  (test "a whole constant template is the same each time" #t (eq? (constant) (constant)))
  (test "a constant tail after a splice is the same each time" #t
        (eq? (cddr (car (spliced '(1)))) (cddr (car (spliced '(2))))))
  (test "a spliced list is still copied before a tail" #f
        (let ((xs (list 1))) (eq? (cdr (car (spliced xs))) xs)))
  (test "a constant vector is the same each time" #t (eq? (cadr (vectors 1)) (cadr (vectors 2))))
  (test "a vector with something unquoted is new" #f (eq? (car (vectors 1)) (car (vectors 1))))
  (test "an inner quasiquote with nothing of the outer's unquoted is one constant" #t
        (eq? (car (inner 1)) (car (inner 2))))
  (test "a long list's constant tail is the same each time" #t
        (eq? (list-tail (long 1) 10) (list-tail (long 2) 10))))

(test-group "quasiquote - compiled"
  (test "the procedures are compiled where the tier is attached" *tier-attached*
        (and (compiled? tagged) (compiled? nested) (compiled? constant) (compiled? spliced) (compiled? dotted)
             (compiled? vectors) (compiled? inner) (compiled? long) (compiled? evaluation-order))))
