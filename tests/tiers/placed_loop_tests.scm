;; placed_loop_tests.scm -- loops whose value is wanted, in either tier.
;;
;; A named `let` or a `do` entered once is compiled inside the procedure that
;; enters it, rather than as a closure, even where the code after it wants
;; its value: each way out of its body leaves the loop with the value, and the
;; code after goes on (`inline-loop?` in src/compiler/ir.scm, `emit-inline-
;; loop!` in src/compiler/emit.scm). These check that such loops give the
;; interpreter's answers where a way out is a value, a call, a capture or a
;; loop inside; where a continuation is taken inside one and resumed, so that
;; the procedure's resumable form goes on in the middle of the loop; where
;; recursion beneath one moves its frame to the heap; and where closures made
;; in one keep each turn's bindings.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). Every procedure here loops, so the
;; tier compiles it when it is bound.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; /**
;;  * One more than the length of a list, counted by a loop.
;;  * @param {list} xs - The list.
;;  * @returns {integer}
;;  */
(define (length-plus-one xs)
  (+ 1 (let loop ((xs xs) (n 0)) (if (null? xs) n (loop (cdr xs) (+ n 1))))))

;; /**
;;  * The sum of the squares below n, by a `do` that fills a vector and a loop
;;  * after it that sums it.
;;  * @param {integer} n - How many.
;;  * @returns {integer}
;;  */
(define (sum-of-squares n)
  (let ((v (make-vector n 0)))
    (do ((i 0 (+ i 1))) ((= i n)) (vector-set! v i (* i i)))
    (let loop ((i 0) (s 0)) (if (= i n) s (loop (+ i 1) (+ s (vector-ref v i)))))))

;; /**
;;  * Each row's sum, by a loop over the columns inside a loop over the rows,
;;  * which goes round again after it: the shape of `simp3` in
;;  * benchmarks/r7rs/src/simplex.scm.
;;  * @param {vector} m - A vector of vectors.
;;  * @returns {list}
;;  */
(define (row-sums m)
  (let rows ((i 0) (acc '()))
    (if (= i (vector-length m))
        (reverse acc)
        (let ((s (let cols ((j 0) (s 0))
                   (if (= j (vector-length (vector-ref m i)))
                       s
                       (cols (+ j 1) (+ s (vector-ref (vector-ref m i) j)))))))
          (rows (+ i 1) (cons s acc))))))

;; /**
;;  * A value passed through unchanged, by a call the compiler cannot expand.
;;  * @param {*} x - The value.
;;  * @returns {*}
;;  */
(define (pass x) x)

;; /**
;;  * The first element that satisfies a predicate, tagged, the loop's way out
;;  * when it finds one a call.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} xs - The list.
;;  * @returns {list}
;;  */
(define (first-match pred xs)
  (list 'found (let loop ((xs xs))
                 (cond ((null? xs) #f)
                       ((pred (car xs)) (pass (car xs)))
                       (else (loop (cdr xs)))))))

(define in-loop-k #f)

;; /**
;;  * 100 more than the sum of three numbers, the second taken by a
;;  * continuation saved for re-entry, inside the loop that sums them.
;;  * @returns {integer}
;;  */
(define (capture-in-loop)
  (+ 100 (let loop ((i 0) (s 0))
           (if (= i 3)
               s
               (loop (+ i 1) (+ s (if (= i 1) (call/cc (lambda (k) (set! in-loop-k k) 1)) 1)))))))

;; /**
;;  * Re-enters `capture-in-loop`'s continuation twice after it returned,
;;  * collecting what it returns each time.
;;  * @returns {list}
;;  */
(define (reenter-in-loop)
  (let ((runs 0) (results '()))
    (let ((r (capture-in-loop)))
      (set! results (cons r results))
      (set! runs (+ runs 1))
      (if (< runs 3) (in-loop-k (* runs 10)) (reverse results)))))

(define exit-k #f)

;; /**
;;  * 1000 more than the count a loop reaches, its way out a capture saved for
;;  * re-entry.
;;  * @returns {integer}
;;  */
(define (capture-at-exit)
  (+ 1000 (let loop ((i 0)) (if (< i 2) (loop (+ i 1)) (call/cc (lambda (k) (set! exit-k k) i))))))

;; /**
;;  * Re-enters `capture-at-exit`'s continuation twice after it returned.
;;  * @returns {list}
;;  */
(define (reenter-at-exit)
  (let ((runs 0) (results '()))
    (let ((r (capture-at-exit)))
      (set! results (cons r results))
      (set! runs (+ runs 1))
      (if (< runs 3) (exit-k (* runs 5)) (reverse results)))))

;; /**
;;  * n, by recursion n deep.
;;  * @param {integer} n - The depth.
;;  * @returns {integer}
;;  */
(define (deep n) (if (= n 0) 0 (+ 1 (deep (- n 1)))))

;; /**
;;  * One more than twice n, the recursion beneath a loop whose value is wanted
;;  * deep enough to move the loop's frame to the heap, where it goes on in its
;;  * resumable form.
;;  * @param {integer} n - The depth.
;;  * @returns {integer}
;;  */
(define (deep-in-loop n)
  (+ 1 (let loop ((i 0) (s 0)) (if (= i 2) s (loop (+ i 1) (+ s (deep n)))))))

;; /**
;;  * Twice the sum of the powers of two of a list's elements, the powers by a
;;  * loop whose value is wanted inside another.
;;  * @param {list} xs - The exponents.
;;  * @returns {integer}
;;  */
(define (doubled-powers xs)
  (* 2 (let outer ((xs xs) (acc 0))
         (if (null? xs)
             acc
             (outer (cdr xs)
                    (+ acc (let inner ((n (car xs)) (p 1)) (if (= n 0) p (inner (- n 1) (* p 2))))))))))

;; /**
;;  * Where a countdown from each element first passes 3, or `none`: the way
;;  * out of the outer loop, whose value is wanted, is in the inner loop, in
;;  * tail position in it, which goes round the outer loop when it reaches 0.
;;  * @param {list} xs - The starting points.
;;  * @returns {list}
;;  */
(define (where-three xs)
  (list (let outer ((xs xs))
          (if (null? xs)
              'none
              (let inner ((n (car xs)))
                (cond ((= n 0) (outer (cdr xs)))
                      ((= n 3) (list 'three-in xs))
                      (else (inner (- n 1)))))))))

;; /**
;;  * What each of n closures made in a loop returns, each over its own turn's
;;  * binding.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (closures-per-turn n)
  (map (lambda (t) (t))
       (let loop ((i 0) (acc '())) (if (= i n) acc (loop (+ i 1) (cons (lambda () i) acc))))))

;; /**
;;  * The numbers below n in descending order, by a `do` whose value nothing
;;  * wants.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (logged n)
  (let ((log '()))
    (do ((i 0 (+ i 1))) ((= i n)) (set! log (cons i log)))
    log))

(define lifted-k #f)

;; /**
;;  * Nested value-position loops (lifted outer, inline inner) that capture a
;;  * continuation inside the inner loop and resume across both frames.
;;  * @returns {integer}
;;  */
(define (capture-in-lifted-loop)
  (+ 1000
     (let outer ((i 0) (acc 0))
       (if (= i 3)
           acc
           (let ((row (let inner ((j 0) (s 0))
                        (if (= j 2)
                            s
                            (inner (+ j 1)
                                   (+ s (if (and (= i 1) (= j 1))
                                            (call/cc (lambda (k) (set! lifted-k k) 7))
                                            1)))))))
             (outer (+ i 1) (+ acc row)))))))

;; /**
;;  * Re-enters `capture-in-lifted-loop`'s continuation twice after it returned.
;;  * @returns {list}
;;  */
(define (reenter-in-lifted-loop)
  (let ((runs 0) (results '()))
    (let ((r (capture-in-lifted-loop)))
      (set! results (cons r results))
      (set! runs (+ runs 1))
      (if (< runs 3) (lifted-k (* runs 100)) (reverse results)))))

;; /**
;;  * Deep recursion inside a lifted nested value-position loop, forcing stack
;;  * flush through both the lifted helper and its enclosing procedure.
;;  * @param {integer} n - The recursion depth.
;;  * @returns {integer}
;;  */
(define (deep-in-lifted-loop n)
  (+ 1
     (let outer ((i 0) (acc 0))
       (if (= i 2)
           acc
           (let ((row (let inner ((j 0) (s 0))
                        (if (= j 2) s (inner (+ j 1) (+ s (deep n)))))))
             (outer (+ i 1) (+ acc row)))))))

(test-group "Loops whose value is wanted"
  (test "the procedures are compiled under the tier"
        (list *tier-attached* *tier-attached* *tier-attached*)
        (map compiled? (list row-sums capture-in-loop where-three)))
  (test "a loop's value in an expression" 4 (length-plus-one '(a b c)))
  (test "a do, and a loop after it" 285 (sum-of-squares 10))
  (test "a loop inside another, which goes round after it" '(6 15 24)
        (row-sums (vector (vector 1 2 3) (vector 4 5 6) (vector 7 8 9))))
  (test "a way out that is a call" '(found 4) (first-match even? '(1 3 4 5)))
  (test "and none" '(found #f) (first-match even? '(1 3 5)))
  (test "a continuation taken inside one, re-entered twice" '(103 112 122) (reenter-in-loop))
  (test "a continuation taken as one leaves, re-entered twice" '(1002 1005 1010) (reenter-at-exit))
  (test "recursion beneath one 100,000 deep" 200001 (deep-in-loop 100000))
  (test "one inside another" 28 (doubled-powers '(1 2 3)))
  (test "a way out in a loop inside one" '((three-in (5 2))) (where-three '(1 5 2)))
  (test "and none" '(none) (where-three '(1 2)))
  (test "closures made in one keep each turn's binding" '(2 1 0) (closures-per-turn 3))
  (test "a do whose value nothing wants" '(4 3 2 1 0) (logged 5))
  (test "a continuation taken inside a lifted nested loop, re-entered twice" '(1012 1105 1205)
        (reenter-in-lifted-loop))
  (test "recursion beneath a lifted nested loop 50,000 deep" 200001
        (deep-in-lifted-loop 50000)))
