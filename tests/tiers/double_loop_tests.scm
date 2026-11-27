;; double_loop_tests.scm -- loops over inexact reals, in either tier.
;;
;; A JavaScript number that is an integer is an exact integer, and an inexact
;; real whose value is an integer is boxed
;; (src/core/interpreter/number_representation.js). Compiled code runs a loop
;; whose variables stay inexact on raw doubles, boxing a value where it leaves
;; the loop, when its variables arrive inexact; otherwise, and in the
;; interpreter, the loop runs as written ("Loops on raw doubles" in
;; src/compiler/emit.scm). Either way the answers, and their exactness, are
;; the same: these check them where a raw double could be mistaken for an
;; exact integer -- a value that lands on an integer, -0.0, an exact entry
;; where an inexact one was expected -- and where the loop reads locals bound
;; outside it.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), and each procedure is called twice
;; before it is tested, since the tier compiles a procedure on its second call.

;; /**
;;  * The sum of i from n down to 0, kept in a double.
;;  * @param {number} n - Where to start.
;;  * @returns {number}
;;  */
(define (sum-down n)
  (let loop ((i n) (acc 0.))
    (if (< i 0.) acc (loop (- i 1.) (+ i acc)))))

;; /**
;;  * The same sum, its own exactness whatever the entry's.
;;  * @param {number} n - Where to start.
;;  * @returns {number}
;;  */
(define (sum-down-from n)
  (let loop ((i n) (acc 0))
    (if (< i 0) acc (loop (- i 1) (+ i acc)))))

;; /**
;;  * x doubled `times` times, counting exactly.
;;  * @param {number} x - The start.
;;  * @param {integer} times - How many times.
;;  * @returns {number}
;;  */
(define (double-up x times)
  (let loop ((x x) (n 0))
    (if (= n times) x (loop (* x 2) (+ n 1)))))

;; /**
;;  * Ten steps of the Mandelbrot iteration from (cr, ci), or fewer if it
;;  * leaves the circle of radius 2: the point reached and the steps taken. The
;;  * loop reads `cr` and `ci`, bound outside it.
;;  * @param {number} cr - The real part.
;;  * @param {number} ci - The imaginary part.
;;  * @returns {list}
;;  */
(define (iterate cr ci)
  (let loop ((zr cr) (zi ci) (c 0))
    (if (= c 10)
        (list zr zi c)
        (let ((zr2 (* zr zr)) (zi2 (* zi zi)))
          (if (> (+ zr2 zi2) 4.)
              (list zr zi c)
              (loop (+ (- zr2 zi2) cr) (+ (* 2. (* zr zi)) ci) (+ c 1)))))))

;; /**
;;  * How many steps of z*z + c, from 0, z takes to pass a limit given to the
;;  * loop, at most 64. The loop compares its double with the limit, bound
;;  * outside it, which may be exact.
;;  * @param {number} c - The constant.
;;  * @param {real} limit - The limit.
;;  * @returns {integer}
;;  */
(define (escape-past c limit)
  (let loop ((z 0.) (k 0))
    (if (= k 64) k (if (> z limit) k (loop (+ (* z z) c) (+ k 1))))))

;; /**
;;  * x, from 0. by halves, until it passes a bound given to the loop: the value
;;  * reached, the bound as it was given, and the steps taken.
;;  * @param {real} bound - The bound.
;;  * @returns {list}
;;  */
(define (halves-past bound)
  (let loop ((x 0.) (i 0))
    (if (> x bound) (list x bound i) (loop (+ x .5) (+ i 1)))))

(define (warm thunk) (thunk) (thunk))
(warm (lambda () (escape-past .25 4.)))
(warm (lambda () (halves-past 1.)))
(warm (lambda () (sum-down 3.)))
(warm (lambda () (sum-down-from 3)))
(warm (lambda () (double-up 1. 2)))
(warm (lambda () (iterate .25 .5)))

;; A loop on raw doubles in one arm, and in the other a call whose value is
;; kept across a call that captures a continuation, taken again: the fast form
;; saves the frame, and the resumable form, which has no copy of the loop on
;; raw doubles, restores it, so the two must name the value alike.
(define kept #f)

;; /**
;;  * Its argument, after capturing a continuation that returns from it again.
;;  * @param {*} x - The argument.
;;  * @returns {*}
;;  */
(define (keep x) (call/cc (lambda (k) (set! kept k) x)))

;; /**
;;  * One hundred.
;;  * @returns {integer}
;;  */
(define (hundred) 100)

;; /**
;;  * A sum of doubles, or one hundred plus what `keep` returns.
;;  * @param {boolean} doubles - Which.
;;  * @param {*} x - What `keep` is given.
;;  * @returns {number}
;;  */
(define (doubles-or-kept doubles x)
  (if doubles
      (let loop ((i 0.) (s 0.)) (if (> i 10.) s (loop (+ i 1.) (+ s i))))
      (+ (hundred) (keep x))))

(doubles-or-kept #t 0)
(doubles-or-kept #t 0)

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

(test-group "loops over inexact reals"
  (test "the tier compiled them, and only in the run with it attached"
        *tier-attached*
        (and (compiled? sum-down) (compiled? double-up) (compiled? iterate) (compiled? doubles-or-kept)
             (compiled? escape-past) (compiled? halves-past)))
  (test "a sum of integral doubles" 55. (sum-down 10.))
  (test "is inexact, though every value it passes through is an integer" #f (exact? (sum-down 10.)))
  (test "entered with a box, an inexact integer, or with a fraction"
        '(55. .5)
        (list (sum-down (+ 5. 5.)) (sum-down .5)))
  (test "the same loop counting exactly stays exact" '(55 #t)
        (let ((sum (sum-down-from 10))) (list sum (exact? sum))))
  (test "an exact entry where an inexact one was looked for stays exact" '(8 #t)
        (let ((x (double-up 1 3))) (list x (exact? x))))
  (test "an inexact entry doubled exactly is inexact" '(8. #f)
        (let ((x (double-up 1. 3))) (list x (exact? x))))
  (test "-0.0 keeps its sign" "-0.0" (number->string (double-up -0. 2)))
  (test "a rational entry" 8 (double-up 1/2 4))
  (test "a complex entry" (make-rectangular 0. 8.) (double-up (make-rectangular 0. 1.) 3))
  (test "a loop reading locals bound outside it"
        '((-0.26433754502456985 0.574329881136845 10) (1. 3. 1) (0. 0. 10))
        (list (iterate .25 .5) (iterate 1. 1.) (iterate 0. 0.)))
  (test "and exact locals bound outside it, which the inexact constant makes inexact"
        '(0. 0. 10)
        (iterate 0 0))
  (test "a limit given to the loop, compared with its double: exact, an inexact integer, a rational"
        '(13 13 13 64)
        (list (escape-past .3 4) (escape-past .3 4.) (escape-past .3 9/2) (escape-past .2 4)))
  (test "an exact bound the loop compares with stays exact after it" '((3.5 3 7) #t)
        (let ((r (halves-past 3))) (list r (exact? (cadr r)))))
  (test "an inexact integer bound stays inexact" '((3.5 3. 7) #f)
        (let ((r (halves-past 3.))) (list r (exact? (cadr r)))))
  (test "a rational bound, which no double holds exactly" '(4. 7/2 8) (halves-past 7/2))
  (test "a bignum bound" (list 0. (- (expt 10 30)) 0) (halves-past (- (expt 10 30))))
  (test "the loop in one arm, and in the other a frame saved and resumed" '(55. (101 110 120))
        (let ((sum (doubles-or-kept #t 0))
              (results '()))
          (let ((r (doubles-or-kept #f 1)))
            (set! results (cons r results))
            (if (< (length results) 3) (kept (* (length results) 10))))
          (list sum (reverse results)))))
