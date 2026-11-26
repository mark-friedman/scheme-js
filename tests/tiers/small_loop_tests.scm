;; small_loop_tests.scm -- loops over small integers, in either tier.
;;
;; Compiled code runs a loop whose body calls nothing but inlined primitives
;; first as a copy in which its integer variables are small integers, those
;; that fit in 32 bits: tested as it is entered and again at the head of every
;; iteration, and added, subtracted and compared with JavaScript's operators
;; alone, the sum or difference of two such integers being exact. When one is
;; no longer small the copy leaves, at the head of an iteration, where nothing
;; of it has run, and the ordinary loop goes on with the same values ("Loops
;; on raw doubles and small integers" in src/compiler/emit.scm). These check
;; that the answers are the interpreter's where that matters: a loop variable
;; leaving 32 bits upward and downward, an entry that is no small integer -- a
;; BigInt, a rational, an inexact -- a bound that is none, the vector loops of
;; benchmarks/r7rs/src/array1.scm, a counter in a loop on raw doubles and one
;; beside a complex number, and a frame saved and resumed in the other arm of
;; an `if` around the loop.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * The sum of i from n down to 0.
;;  * @param {number} n - Where to start.
;;  * @returns {number}
;;  */
(define (sum-down n)
  (let loop ((i n) (acc 0))
    (if (< i 0) acc (loop (- i 1) (+ i acc)))))

;; /**
;;  * `step` added once for each i from `from` up to `to`.
;;  * @param {number} from - The start.
;;  * @param {number} to - The bound.
;;  * @param {number} step - What is added each time.
;;  * @returns {number}
;;  */
(define (count-up from to step)
  (let loop ((i from) (acc 0))
    (if (>= i to) acc (loop (+ i 1) (+ acc step)))))

;; /**
;;  * How many times x doubles before it passes `limit`, outward from zero.
;;  * @param {integer} x - The start, not zero.
;;  * @param {integer} limit - The bound, on the side of zero x is.
;;  * @returns {integer}
;;  */
(define (doublings x limit)
  (let loop ((x x) (n 0))
    (if (if (> x 0) (> x limit) (< x limit)) n (loop (+ x x) (+ n 1)))))

;; /**
;;  * A vector of 0 to n - 1, as `create-x` in benchmarks/r7rs/src/array1.scm.
;;  * @param {integer} n - Its length.
;;  * @returns {vector}
;;  */
(define (fill n)
  (let ((v (make-vector n)))
    (do ((i 0 (+ i 1))) ((>= i n) v)
      (vector-set! v i i))))

;; /**
;;  * A copy of a vector, made from its end, as `create-y` there.
;;  * @param {vector} x - The vector.
;;  * @returns {vector}
;;  */
(define (copy-down x)
  (let* ((n (vector-length x)) (result (make-vector n)))
    (do ((i (- n 1) (- i 1))) ((< i 0) result)
      (vector-set! result i (vector-ref x i)))))

;; /**
;;  * How many steps z := z^2 + c takes to pass 4, up to 64, as `count` in
;;  * benchmarks/r7rs/src/mbrot.scm: the counter exact, z a double.
;;  * @param {number} c - The constant.
;;  * @returns {integer}
;;  */
(define (escape c)
  (let loop ((z 0.) (k 0))
    (if (= k 64) k (if (> z 4.) k (loop (+ (* z z) c) (+ k 1))))))

;; /**
;;  * `escape`, the bound given: a local bound outside the loop that it
;;  * compares a double with, which the copy does not test as it is entered.
;;  * @param {number} c - The constant.
;;  * @param {number} limit - The bound.
;;  * @returns {integer}
;;  */
(define (escape-past c limit)
  (let loop ((z 0.) (k 0))
    (if (= k 64) k (if (> z limit) k (loop (+ (* z z) c) (+ k 1))))))

;; /**
;;  * How many steps z := z^2 + z0 takes to pass `limit` in magnitude squared,
;;  * up to 64, as `count` in benchmarks/r7rs/src/mbrotZ.scm: the counter
;;  * exact, z complex, and the bound a flonum given to it -- a loop given no
;;  * copy, since the rest of its arithmetic is on other numbers.
;;  * @param {number} z0 - The constant.
;;  * @param {number} limit - The bound.
;;  * @returns {integer}
;;  */
(define (escape-complex z0 limit)
  (let loop ((z z0) (c 0))
    (if (= c 64)
        c
        (let ((zr (real-part z)) (zi (imag-part z)))
          (if (> (+ (* zr zr) (* zi zi)) limit) c (loop (+ (* z z) z0) (+ c 1)))))))

(define held #f)

;; /**
;;  * x, after saving the continuation that returns it, in `held`.
;;  * @param {*} x - The value.
;;  * @returns {*}
;;  */
(define (hold x) (call/cc (lambda (k) (set! held k) x)))

;; /**
;;  * One hundred, from a call.
;;  * @returns {integer}
;;  */
(define (one-hundred) 100)

;; /**
;;  * A sum over small integers in one arm; in the other, a call and then a
;;  * value whose continuation is saved, so that a frame of this procedure is
;;  * saved there and resumed.
;;  * @param {boolean} loop? - Which arm.
;;  * @param {integer} x - The value the other arm adds.
;;  * @returns {integer}
;;  */
(define (smalls-or-held loop? x)
  (if loop?
      (let loop ((i 10) (acc 0)) (if (< i 0) acc (loop (- i 1) (+ i acc))))
      (+ (one-hundred) (hold x))))

(sum-down 3)
(sum-down 3)
(count-up 0 3 1)
(count-up 0 3 1)
(doublings 1 10)
(doublings 1 10)
(fill 3)
(fill 3)
(copy-down (vector 1 2))
(copy-down (vector 1 2))
(escape .1)
(escape .1)
(escape-past .1 4.)
(escape-past .1 4.)
(escape-complex .5+.5i 16.)
(escape-complex .5+.5i 16.)
(smalls-or-held #t 0)
(smalls-or-held #t 0)

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

(test-group "loops over small integers"
  (test "the tier compiled them, and only in the run with it attached"
        *tier-attached*
        (and (compiled? sum-down) (compiled? count-up) (compiled? doublings) (compiled? fill)
             (compiled? copy-down) (compiled? escape) (compiled? escape-past)
             (compiled? escape-complex)
             (compiled? smalls-or-held)))
  (test "a sum" '(50005000 #t) (let ((s (sum-down 10000))) (list s (exact? s))))
  (test "an accumulator that leaves 32 bits" 10000000000 (count-up 0 100 100000000))
  (test "and one that leaves the safe integers" (* 100 (expt 2 52)) (count-up 0 100 (expt 2 52)))
  (test "a loop variable that leaves 32 bits upward" 31 (doublings 1 2147483647))
  (test "and downward" 32 (doublings -1 -2147483648))
  (test "from the largest small integer" 1 (doublings 2147483647 2147483647))
  (test "entered with a BigInt" 3 (count-up (expt 2 40) (+ (expt 2 40) 3) 1))
  (test "entered with a rational" '(3 #t) (let ((s (count-up 1/2 3 1))) (list s (exact? s))))
  (test "entered with an inexact" '(55. #f) (let ((s (sum-down 10.))) (list s (exact? s))))
  (test "an inexact step" 1.5 (count-up 0 3 .5))
  (test "a bound that is no small integer" '(3 3) (list (count-up 0 2.5 1) (count-up 0 5/2 1)))
  (test "a vector filled" #(0 1 2 3 4) (fill 5))
  (test "and copied from its end" #(0 1 2 3 4) (copy-down (fill 5)))
  (test "a long one" '(1000 999) (let ((v (copy-down (fill 1000)))) (list (vector-length v) (vector-ref v 999))))
  (test "a counter in a loop on raw doubles" '(64 3 1) (list (escape .1) (escape 1.) (escape 5.)))
  (test "and with a bound given, a flonum or exact" '(64 3 1 3 1)
        (list (escape-past .1 4.) (escape-past 1. 4.) (escape-past 5. 4.) (escape-past 1. 4) (escape-past 1. 1/2)))
  (test "a counter beside a complex number and a flonum bound" '(5 64 2 1)
        (list (escape-complex -1.-.5i 16.) (escape-complex .3+.5i 16.) (escape-complex 1.+1.i 16.)
              (escape-complex 1.+1.i 4)))
  (test "the loop in one arm, and in the other a frame saved and resumed" '(55 (101 110 120))
        (let ((sum (smalls-or-held #t 0))
              (results '()))
          (let ((r (smalls-or-held #f 1)))
            (set! results (cons r results))
            (if (< (length results) 3) (held (* (length results) 10))))
          (list sum (reverse results)))))
