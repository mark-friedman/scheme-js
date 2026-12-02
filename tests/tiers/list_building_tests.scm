;; list_building_tests.scm -- lists built by compiled code, in either tier.
;;
;; `map`, `for-each`, `list-copy` and `make-list` build and walk their lists in
;; loops (src/core/scheme/list.scm), and a quasiquoted list of more than 32
;; elements is built by flat calls of `list` and `append` rather than a `cons`
;; nested for each element (`quasi-list` in src/core/scheme/expander.scm).
;; These check that compiled code calling them, and compiled code a long
;; quasiquote is part of, gives the interpreter's answers: on lists longer
;; than the stack is deep, and where a continuation taken in the procedure
;; `map` was given returns from `map` a second time, which must leave the list
;; the first return gave as it was.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). Each procedure is called twice
;; before the tests, which the tier compiles it after.

;; /**
;;  * A list of the integers from 0 below n.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (numbers-below n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

;; /**
;;  * Each number's square, by `map` with a closure.
;;  * @param {list} xs - The numbers.
;;  * @param {number} k - Added to each square.
;;  * @returns {list}
;;  */
(define (squares-plus xs k)
  (map (lambda (x) (+ (* x x) k)) xs))

;; /**
;;  * Two lists' sums, element by element, by `map` over both.
;;  * @param {list} xs - The first numbers.
;;  * @param {list} ys - The second.
;;  * @returns {list}
;;  */
(define (sums xs ys)
  (map (lambda (x y) (+ x y)) xs ys))

;; /**
;;  * The total of a list, by `for-each` with a closure that assigns it.
;;  * @param {list} xs - The numbers.
;;  * @returns {number}
;;  */
(define (total xs)
  (let ((sum 0))
    (for-each (lambda (x) (set! sum (+ sum x))) xs)
    sum))

;; The continuation `marked` took last.
(define resume #f)

;; /**
;;  * A list as `map` gives it back, the element `mark` replaced by what the
;;  * continuation taken where it was met is called with, the second time
;;  * `map` returns.
;;  * @param {list} xs - The elements.
;;  * @returns {list}
;;  */
(define (marked xs)
  (map (lambda (x)
         (if (eq? x 'mark) (call-with-current-continuation (lambda (k) (set! resume k) x)) x))
       xs))

;; /**
;;  * A copy of a list and a list of copies of an element, by `list-copy` and
;;  * `make-list`.
;;  * @param {list} xs - The list.
;;  * @param {integer} n - How many copies.
;;  * @returns {list}
;;  */
(define (copies xs n)
  (list (list-copy xs) (make-list n 'z)))

;; /**
;;  * A quasiquoted list of 46 elements, two unquoted, one spliced, and an
;;  * unquoted tail.
;;  * @param {*} a - Unquoted.
;;  * @param {list} b - Spliced.
;;  * @returns {list}
;;  */
(define (long-template a b)
  `(0 ,a 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29
    30 31 32 33 34 35 36 37 38 39 ,@b 41 42 43 44 ,a . ,a))

;; /**
;;  * A quasiquoted list of 4 elements, as nested `cons` calls.
;;  * @param {*} a - Unquoted.
;;  * @param {list} b - Spliced.
;;  * @returns {list}
;;  */
(define (short-template a b)
  `(,a 1 ,@b 2))

(squares-plus '(1) 0) (squares-plus '(1) 0)
(sums '(1) '(2)) (sums '(1) '(2))
(total '(1)) (total '(1))
(marked '(a)) (marked '(a))
(copies '(1) 1) (copies '(1) 1)
(long-template 1 '(2)) (long-template 1 '(2))
(short-template 1 '(2)) (short-template 1 '(2))

(test-group "lists built by compiled code"
  (test "the tier compiled them"
        (map (lambda (p) *tier-attached*) '(1 2 3 4 5 6 7))
        (map (lambda (p) (eq? #t (js-ref p "$compiled")))
             (list squares-plus sums total marked copies long-template short-template)))
  (test "map over 100,000"
        '(100000 7 9999800008)
        (let ((result (squares-plus (numbers-below 100000) 7)))
          (list (length result) (car result) (list-ref result 99999))))
  (test "map over two lists of 100,000, to the shorter"
        '(99999 199997)
        (let ((result (sums (numbers-below 100000) (cdr (numbers-below 100000)))))
          (list (length result) (list-ref result 99998))))
  (test "for-each over 100,000" 4999950000 (total (numbers-below 100000)))
  (test "a second return from map leaves the list the first gave as it was"
        '((a mark c) (a resumed c))
        (let ((results '()))
          (let ((result (marked '(a mark c))))
            (set! results (cons result results))
            (if (= (length results) 1) (resume 'resumed))
            (reverse results))))
  (test "list-copy and make-list of 100,000"
        '(#t 100000 z)
        (let* ((xs (numbers-below 100000)) (result (copies xs 100000)))
          (list (equal? xs (car result)) (length (cadr result)) (list-ref (cadr result) 99999))))
  (test "a long quasiquoted list"
        '(0 a 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20 21 22 23 24 25 26 27 28 29
          30 31 32 33 34 35 36 37 38 39 b c 41 42 43 44 a . a)
        (long-template 'a '(b c)))
  (test "a long quasiquoted list's unquoted tail shared"
        #t
        (let* ((a (list 'a)) (result (long-template a '(b))))
          (eq? a (cdr (list-tail result 45)))))
  (test "a short quasiquoted list" '(a 1 b c 2) (short-template 'a '(b c))))
