;; escape_tests.scm -- continuations used only to escape, in either tier.
;;
;; A `call/cc` whose receiver is a lambda written in place, and whose
;; continuation is only ever called -- never stored, returned or handed to a
;; procedure that might keep it -- is compiled as a region rather than a
;; capture (src/compiler/escape.scm): the continuation is an escape procedure
;; that answers the unwind sentinel, and the region takes it, with no frame
;; saved. These check that every way an escape can travel gives the
;; interpreter's answers: from the region's own body, from a procedure of the
;; program's handed the escape, from depth, past frames moved to the heap,
;; out of the winds and handlers entered inside the region, through `guard`,
;; from a JavaScript callback, after the region was re-entered by a
;; continuation captured inside it, and to an outer region from an inner one.
;;
;; The file runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js). A procedure that loops or makes a
;; procedure -- every one here that has a region makes its receiver -- is
;; compiled when it is bound; the others are called twice before they are
;; tested, since the tier compiles a procedure on its second call.

;; /**
;;  * Whether a procedure is compiled.
;;  * @param {procedure} procedure - The procedure.
;;  * @returns {boolean}
;;  */
(define (compiled? procedure)
  (eq? #t (js-ref procedure "$compiled")))

;; ---------------------------------------------------------------------------
;; Escapes from the region's own body
;; ---------------------------------------------------------------------------

;; /**
;;  * The first even element of a list, found by escaping from `for-each`,
;;  * which the compiler writes as a loop where the region is.
;;  * @param {list} items - The list.
;;  * @returns {*} The element, or #f.
;;  */
(define (first-even items)
  (call/cc
   (lambda (return)
     (for-each (lambda (x) (if (even? x) (return x))) items)
     #f)))

;; /**
;;  * Counts down in a loop inside a region in tail position, and escapes at
;;  * zero.
;;  * @param {integer} n - Where to start.
;;  * @returns {symbol}
;;  */
(define (count-down n)
  (call/cc (lambda (k) (let loop ((i n)) (if (= i 0) (k 'done) (loop (- i 1)))))))

;; /**
;;  * Escapes from an inner region to an outer one of the same procedure.
;;  * @param {integer} x - Added to what the outer region gives.
;;  * @returns {integer}
;;  */
(define (outer-from-inner x)
  (+ x (call/cc (lambda (outer) (+ 1 (call/cc (lambda (inner) (outer 5))))))))

;; /**
;;  * A continuation given two values.
;;  * @returns {list}
;;  */
(define (two-values)
  (call-with-values (lambda () (call/cc (lambda (k) (k 1 2)))) list))

;; /**
;;  * The sum of the even numbers below n, each found by an escape.
;;  * @param {integer} n - How many.
;;  * @returns {integer}
;;  */
(define (escapes n)
  (let loop ((i 0) (sum 0))
    (if (= i n)
        sum
        (loop (+ i 1) (+ sum (or (first-even (list 1 3 i 5)) 0))))))

;; ---------------------------------------------------------------------------
;; Escapes handed to procedures of the program's
;; ---------------------------------------------------------------------------

;; From the canonical suite's fibc: each continuation is passed on, through
;; `addc` and `fibc` again, and only ever called.
(define (addc x y k)
  (if (zero? y) (k x) (addc (+ x 1) (- y 1) k)))

(define (fibc x c)
  (if (zero? x)
      (c 0)
      (if (zero? (- x 1))
          (c 1)
          (addc (call/cc (lambda (c) (fibc (- x 1) c)))
                (call/cc (lambda (c) (fibc (- x 2) c)))
                c))))

;; /**
;;  * Whether a tree holds `stop`, found by a walk that escapes when it meets
;;  * it, its recursion as deep as the tree.
;;  * @param {*} tree - Pairs, and atoms.
;;  * @param {procedure} found - Called with `found` at `stop`.
;;  * @returns {boolean} #f, if `stop` was not met.
;;  */
(define (walk tree found)
  (cond ((pair? tree) (walk (car tree) found) (walk (cdr tree) found))
        ((eq? tree 'stop) (found 'found))
        (else #f)))

(define (search tree)
  (call/cc (lambda (k) (walk tree k) 'none)))

;; /**
;;  * A tree nested n deep down its cars, with `stop` at the bottom, or not.
;;  * @param {integer} n - How deep.
;;  * @param {*} bottom - What is at the bottom.
;;  * @returns {pair}
;;  */
(define (deep-tree n bottom)
  (let loop ((i 0) (tree (list bottom)))
    (if (= i n) tree (loop (+ i 1) (cons tree '())))))

;; ---------------------------------------------------------------------------
;; Winds and handlers entered inside a region
;; ---------------------------------------------------------------------------

(define wind-log '())
(define (note! x) (set! wind-log (cons x wind-log)))

;; /**
;;  * Escapes from a handler that a continuable raise called inside a wind,
;;  * which leaves the wind: its after-thunk runs on the way out.
;;  * @returns {list} The value escaped with, and the wind's log.
;;  */
(define (escape-from-continuable)
  (set! wind-log '())
  (let ((r (call/cc
            (lambda (k)
              (with-exception-handler
               (lambda (e) (k (list 'escaped e)))
               (lambda ()
                 (dynamic-wind (lambda () (note! 'in))
                               (lambda () (raise-continuable 'x))
                               (lambda () (note! 'out)))))))))
    (list r (reverse wind-log))))

(define p (make-parameter 1))

;; /**
;;  * Escapes from inside a `parameterize`, which the escape leaves.
;;  * @returns {list} What the parameter was inside, and is after.
;;  */
(define (escape-from-parameterize)
  (let ((inside (call/cc (lambda (k) (parameterize ((p 3)) (k (p)))))))
    (list inside (p))))

;; ---------------------------------------------------------------------------
;; guard
;; ---------------------------------------------------------------------------

;; /**
;;  * What a thunk returns, or a description of what it raised.
;;  * @param {procedure} thunk - The thunk.
;;  * @returns {*}
;;  */
(define (outcome thunk)
  (guard (e ((symbol? e) (list 'symbol e))
            ((string? e) => (lambda (is-string) (list 'string e is-string)))
            ((error-object? e) (list 'error (error-object-message e) (error-object-irritants e))))
    (thunk)))

(define (guarded-car x) (guard (e ((error-object? e) 'not-a-pair)) (car x)))

;; /**
;;  * A raise an inner guard's clauses do not take, which goes on to an outer
;;  * guard's.
;;  * @returns {list}
;;  */
(define (reraised)
  (guard (e ((string? e) (list 'outer e)))
    (guard (e ((number? e) (list 'inner e)))
      (raise "neither"))))

;; /**
;;  * A guard inside a wind inside a guard: the raise leaves the wind before
;;  * the inner guard's clause runs, and the inner guard re-raises.
;;  * @returns {list} The outer guard's value, and the wind's log.
;;  */
(define (guard-across-wind)
  (set! wind-log '())
  (let ((r (guard (e (#t (list 'outer e)))
             (dynamic-wind (lambda () (note! 'in))
                           (lambda ()
                             (guard (e ((number? e) 'not-this))
                               (raise 'through)))
                           (lambda () (note! 'out))))))
    (list r (reverse wind-log))))

;; /**
;;  * A guard whose body returns, n times.
;;  * @param {integer} n - How many.
;;  * @returns {integer} n.
;;  */
(define (many-guards n)
  (let loop ((i 0) (acc 0))
    (if (= i n) acc (loop (+ i 1) (+ acc (guard (e (#t 0)) 1))))))

;; /**
;;  * A guard at the bottom of a recursion deep enough that its frames move to
;;  * the heap, whose body raises.
;;  * @param {integer} n - How deep.
;;  * @returns {integer}
;;  */
(define (deep-guard n)
  (if (= n 0)
      (guard (e ((symbol? e) 0)) (raise 'bottom))
      (+ 1 (deep-guard (- n 1)))))

;; /**
;;  * A guard around a recursion deep enough that its frames move to the heap,
;;  * which raises at its bottom: the raise leaves every frame between.
;;  * @param {integer} n - How deep.
;;  * @returns {*}
;;  */
(define (raise-from-depth n)
  (define (down i) (if (= i 0) (raise 'deep) (+ 1 (down (- i 1)))))
  (guard (e ((symbol? e) (list 'caught e))) (down n)))

;; ---------------------------------------------------------------------------
;; A region re-entered
;; ---------------------------------------------------------------------------

(define saved #f)

;; /**
;;  * A region holding a continuation captured inside it, which is re-entered
;;  * after the region returned, twice; on the second the region escapes.
;;  * @returns {list} What the region gave each time.
;;  */
(define (reentered-region)
  (let ((count 0) (results '()))
    (let ((r (call/cc
              (lambda (k)
                (let ((v (call/cc (lambda (c) (set! saved c) 0))))
                  (if (= v 2) (k 'escaped-after-reentry) (+ v 10)))))))
      (set! results (cons r results))
      (set! count (+ count 1))
      (if (< count 3) (saved count) (reverse results)))))

;; ---------------------------------------------------------------------------
;; Continuations that are not only escapes
;; ---------------------------------------------------------------------------

(define kept #f)

;; /**
;;  * A continuation stored, so a capture: re-entered after it returned.
;;  * @returns {list}
;;  */
(define (stored-and-reentered)
  (let ((count 0) (results '()))
    (let ((r (call/cc (lambda (k) (set! kept k) 0))))
      (set! results (cons r results))
      (set! count (+ count 1))
      (if (< count 3) (kept count) (reverse results)))))

;; /**
;;  * A continuation returned from its receiver, then called.
;;  * @returns {list}
;;  */
(define (returned-continuation)
  (let ((r (call/cc (lambda (k) k))))
    (if (procedure? r) (r (list 'called-later)) r)))

;; A region in tail position whose receiver ends in a call of a procedure
;; that loops back to it: kept a capture, so that each call releases its
;; frame as R7RS requires of the receiver's tail call.
(define (spin n)
  (call/cc (lambda (k) (if (= n 0) 'spun (spin (- n 1))))))

(define (warm thunk) (thunk) (thunk))
(warm (lambda () (addc 1 1 (lambda (x) x))))
(warm (lambda () (walk '(a) (lambda (x) x))))
(warm (lambda () (outcome (lambda () 1))))
(warm (lambda () (deep-tree 2 'a)))

(test-group "Continuations used only to escape"
  (test "the procedures with regions are compiled under the tier"
        (list *tier-attached* *tier-attached* *tier-attached* *tier-attached*)
        (map compiled? (list first-even fibc search reentered-region)))
  (test "an escape from for-each" 4 (first-even '(1 3 4 5)))
  (test "and none" #f (first-even '(1 3 5)))
  (test "from a loop, the region in tail position" 'done (count-down 100))
  (test "to an outer region from an inner one" 15 (outer-from-inner 10))
  (test "with two values" '(1 2) (two-values))
  (test "a thousand escapes" 249500 (escapes 1000))
  (test "handed on through procedures of the program's, as fibc does" 55 (fibc 10 (lambda (n) n)))
  (test "from depth" 'found (search (deep-tree 100 'stop)))
  (test "a walk that meets nothing" 'none (search (deep-tree 100 'go)))
  (test "from a recursion deep enough to move its frames to the heap"
        'found (search (deep-tree 50000 'stop)))
  (test "from a handler a continuable raise called inside a wind, leaving it"
        '((escaped x) (in out)) (escape-from-continuable))
  (test "from inside parameterize, which it leaves" '(3 1) (escape-from-parameterize))
  (test "guard: a body that returns" 7 (outcome (lambda () 7)))
  (test "guard: a symbol raised" '(symbol boom) (outcome (lambda () (raise 'boom))))
  (test "guard: a => clause" '(string "s" #t) (outcome (lambda () (raise "s"))))
  (test "guard: an error" '(error "bad thing:" (1 2)) (outcome (lambda () (error "bad thing:" 1 2))))
  (test "guard: a primitive's error" 'not-a-pair (guarded-car 1))
  (test "guard: and a pair" 1 (guarded-car '(1)))
  (test "guard: what no clause takes is raised again" '(outer "neither") (reraised))
  (test "guard: across a wind, which the raise leaves first"
        '((outer through) (in out)) (guard-across-wind))
  (test "guard: a thousand that return" 1000 (many-guards 1000))
  (test "guard: at the bottom of a recursion moved to the heap" 30000 (deep-guard 30000))
  (test "guard: around a recursion moved to the heap that raises at its bottom"
        '(caught deep) (raise-from-depth 30000))
  (test "guard: from a JavaScript callback"
        '(escaped oops)
        (guard (e (#t (list 'escaped e)))
          (js-invoke (vector 1 2) "forEach" (lambda (x . rest) (raise 'oops)))))
  (test "a region re-entered by a continuation captured inside it, escaping"
        '(10 11 escaped-after-reentry) (reentered-region))
  (test "a continuation stored, re-entered" '(0 1 2) (stored-and-reentered))
  (test "a continuation returned, called" '(called-later) (returned-continuation))
  (test "a receiver's tail call releases its frame" 'spun (spin 100000)))
