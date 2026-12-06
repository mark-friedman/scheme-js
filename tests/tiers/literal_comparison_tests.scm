;; literal_comparison_tests.scm -- `equal?`, `member`, `memv` and `memq`
;; against a literal, alike in either tier.
;;
;; Compiled, a call of `equal?` with a small literal operand -- its leaves
;; symbols, booleans, the empty list, characters and exact integers in
;; JavaScript's safe range -- compares the other operand with the literal's
;; structure where it is written, and a call of `member`, `memv` or `memq`
;; with a short literal list of such data tests each item there and answers
;; the literal's own tail (the expansions in src/compiler/inline.scm, taken
;; where the name is the procedure `(scheme base)` exports, for good:
;; `library-procedure-globals` in src/compiler/driver.scm). These check that
;; what a program sees is what the procedures answer: every kind of leaf, a
;; value of each other kind compared with them, an exact integer against an
;; inexact one, lists longer, shorter and improper, and tails that are the
;; literal's own.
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

;; Values of every kind, compared with each literal below.
(define values-to-compare
  (list 'a 'b 0 1 -7 1.0 0.5 1/2 9007199254740993 #\a #\b #t #f '() "a" (vector 'a)
        (list 'a) (list 'a 'b) (list 'a 'b 3) (list 'a 'b 3 4) (cons 'a 'b) (list 'a (list 'b))
        (list (list 'x 1) #\c) (list 'a 'b 3.0) (cons 'a (cons 'b 3))))

;; /**
;;  * `equal?` against a literal of each kind, the literal first and second.
;;  * @param {*} x - The value.
;;  * @returns {list} The answers, as booleans.
;;  */
(define (against-literals x)
  (list (equal? x 'a) (equal? 0 x) (equal? x -7) (equal? x #\a) (equal? x #t) (equal? x #f)
        (equal? x '()) (equal? x '(a)) (equal? x '(a b 3)) (equal? '(a b 3) x)
        (equal? x '(a . b)) (equal? x '(a (b))) (equal? x '((x 1) #\c)) (equal? x '(a b . 3))))

;; /**
;;  * The same comparisons through `equal?` called as a procedure.
;;  * @param {*} x - The value.
;;  * @returns {list} The answers, as booleans.
;;  */
(define (against-literals-called x)
  (let ((same? equal?))
    (list (same? x 'a) (same? 0 x) (same? x -7) (same? x #\a) (same? x #t) (same? x #f)
          (same? x '()) (same? x '(a)) (same? x '(a b 3)) (same? '(a b 3) x)
          (same? x '(a . b)) (same? x '(a (b))) (same? x '((x 1) #\c)) (same? x '(a b . 3)))))

;; /**
;;  * Literals too large or of other kinds to be compared where they are
;;  * written, compared all the same.
;;  * @param {*} x - The value.
;;  * @returns {list} The answers, as booleans.
;;  */
(define (against-other-literals x)
  (list (equal? x "a") (equal? x '#(a)) (equal? x 1.0) (equal? x 9007199254740993)
        (equal? x '(a b c d e f g h i j k l m n o))))

;; /**
;;  * `memq`, `memv` and `member` against a literal list.
;;  * @param {*} x - The value.
;;  * @returns {list} What each answers.
;;  */
(define (memberships x)
  (list (memq x '(a 0 #\a #t () -7)) (memv x '(a 0 #\a #t () -7)) (member x '(a 0 #\a #t () -7))
        (member x '((a b) c (d . 3))) (memv x '(1 2 3 4 5 6 7 8 9))))

;; /**
;;  * `memv` against a literal list, answering the literal's own tail.
;;  * @param {*} x - The value.
;;  * @returns {list|boolean}
;;  */
(define (tail-of x) (memv x '(p q r)))

;; Each called twice, for the tier to compile.
(for-each (lambda (thunk) (thunk) (thunk))
          (list (lambda () (against-literals 'a))
                (lambda () (against-literals-called 'a))
                (lambda () (against-other-literals 'a))
                (lambda () (memberships 'a))
                (lambda () (tail-of 'q))))

(test-group "equal? against a literal"
  (test "every value against every literal, as equal? called answers"
        (map against-literals-called values-to-compare)
        (map against-literals values-to-compare))
  (test "a few by hand" '((#t #f #f #f #f #f #f #f #f #f #f #f #f #f)
                          (#f #f #f #f #f #f #f #f #t #t #f #f #f #f)
                          (#f #f #f #f #f #f #f #f #f #f #f #f #f #f))
        (map against-literals (list 'a (list 'a 'b 3) (list 'a 'b 3.0))))
  (test "an exact integer against an inexact one" '(#f #f) (list (equal? 1.0 1) (car (against-literals 1.0))))
  (test "literals of other kinds" '((#t #f #f #f #f) (#f #t #f #f #f) (#f #f #t #f #f) (#f #f #f #t #f))
        (map against-other-literals (list (string #\a) (vector 'a) 1.0 9007199254740993))))

(test-group "member, memv and memq against a literal list"
  (test "found, each answers a tail of the list"
        '(((a 0 #\a #t () -7) (a 0 #\a #t () -7) (a 0 #\a #t () -7) #f #f)
          ((0 #\a #t () -7) (0 #\a #t () -7) (0 #\a #t () -7) #f #f)
          ((#\a #t () -7) (#\a #t () -7) (#\a #t () -7) #f #f)
          ((() -7) (() -7) (() -7) #f #f)
          ((-7) (-7) (-7) #f #f)
          (#f #f #f ((a b) c (d . 3)) #f)
          (#f #f #f ((d . 3)) #f)
          (#f #f #f #f (9)))
        (map memberships (list 'a 0 #\a '() -7 (list 'a 'b) (cons 'd 3) 9)))
  (test "not found" '((#f #f #f #f #f) (#f #f #f #f #f) (#f #f #f #f #f))
        (map memberships (list 'z 1.0 "a")))
  (test "the tail is the literal's own" #t (eq? (tail-of 'q) (tail-of 'q)))
  (test "and what memv called answers" '(q r) (tail-of 'q)))

(test-group "literal comparisons - compiled"
  (test "the procedures are compiled where the tier is attached" *tier-attached*
        (and (compiled? against-literals) (compiled? against-other-literals)
             (compiled? memberships) (compiled? tail-of))))
