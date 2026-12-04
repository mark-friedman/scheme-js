;; Loops, as the lowering finds them (src/compiler/ir.scm)
;;
;; Runs in the compiler's own environment. A tail call to the procedure that
;; contains it is tagged `local` or `global` on its `call` node, and the emitter
;; compiles it as a jump rather than a trip through the trampoline; a `letrec`
;; group that is a loop entered once is marked to be emitted inside the
;; procedure that enters it, in tail position or where its value is wanted. These check what the lowering decides,
;; from source run through the real analyzer (`analyze-lambda`, which the test
;; runner provides). What the emitter does with the tags, and that looped code
;; gives the interpreter's answers, is checked from JavaScript, where the
;; generated code can be run: tests/functional/loop_compilation_tests.js.

;; /**
;;  * The IR the lowering produces for a definition.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Its lambda's IR.
;;  * @throws If the lowering declined it, so a test cannot pass by accident on
;;  *   an empty result.
;;  */
(define (lowered-definition definition)
  (let ((result (lower-lambda (analyze-lambda definition))))
    (if (lowered-lambda? result)
        (lowered-ir result)
        (error "the lowering declined the definition" (lowering-failure-reason result)))))

;; /**
;;  * The loop tag on every tagged call in a definition, in walk order.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Symbols, `local` or `global`.
;;  */
(define (loop-tags definition)
  (filter-map call-loop (ir-find (tagged? 'call) (lowered-definition definition))))

;; /**
;;  * How many `letrec` groups in a definition are marked to be emitted inside
;;  * the procedure that enters them, in tail position.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {integer} The count.
;;  */
(define (inlined-loops definition)
  (count letrec-inline? (ir-find (tagged? 'letrec) (lowered-definition definition))))

;; /**
;;  * How many are marked to be emitted inside it where their value is wanted.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {integer} The count.
;;  */
(define (loops-placed-for-value definition)
  (count (lambda (node) (and (letrec-placed? node) (not (letrec-inline? node))))
         (ir-find (tagged? 'letrec) (lowered-definition definition))))

;; /**
;;  * How many are marked to be lifted as direct-parameter unit-level helpers.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {integer} The count.
;;  */
(define (lifted-loops definition)
  (count letrec-lifted? (ir-find (tagged? 'letrec) (lowered-definition definition))))

;; /**
;;  * Whether a definition's unit boxes nothing.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {boolean}
;;  */
(define (boxes-nothing? definition)
  (null? (plan-boxed (plan-lifting (lowered-definition definition)))))

;; A loop placed inside the procedure is its code, so an internal definition
;; only such a loop refers to is a local like any other; one a procedure
;; created inside the loop refers to is still boxed, as one a procedure
;; created anywhere else refers to.
(test-group "loops - what a placed loop refers to is not boxed for it"
  (test "a vector defined, then filled in a do loop" #t
        (boxes-nothing? '(define (f n)
                           (define v (make-vector n))
                           (do ((i 0 (+ i 1))) ((= i n) v) (vector-set! v i i)))))
  (test "a definition in a named let's own body" #t
        (boxes-nothing? '(define (f n)
                           (let loop ((i 0))
                             (define x (* i i))
                             (if (< i n) (loop (+ i 1)) x)))))
  (test "but one a procedure created in the loop refers to" #f
        (boxes-nothing? '(define (f n)
                           (define v (make-vector n))
                           (do ((i 0 (+ i 1))) ((= i n) v) (vector-set! v i (lambda () v))))))
  (test "and one a procedure created outside it refers to" #f
        (boxes-nothing? '(define (f n)
                           (define v (make-vector n))
                           (lambda () v)))))

(test-group "loops - tail calls to the procedure itself"
  (test "a top-level procedure calling itself in tail position" '(global)
        (loop-tags '(define (f n) (if (= n 0) 'done (f (- n 1))))))
  (test "a named let" '(local)
        (loop-tags '(define (sum n)
                      (let loop ((i 0) (acc 0)) (if (> i n) acc (loop (+ i 1) (+ acc i)))))))
  (test "a do loop" '(local)
        (loop-tags '(define (f n) (do ((i 0 (+ i 1)) (acc '() (cons i acc))) ((= i n) acc)))))
  ;; The call from `f` to `loop` is a tail call too, but not one from `loop` to
  ;; itself, so only the call inside `loop` is tagged.
  (test "an internally defined procedure calling itself" '(local)
        (loop-tags '(define (f n)
                      (define (loop i acc) (if (= i 0) acc (loop (- i 1) (+ acc i))))
                      (loop n 0)))))

;; A loop placed inside the procedure that enters it is that procedure's code,
;; so a tail call from its body to a loop around it -- the loop it was entered
;; from, or the procedure itself -- is a jump to that loop's head as much as
;; its own iterations are, as long as every loop between is placed inside too.
(test-group "loops - a tail call to a loop around the one it is in"
  (test "from an inlined loop to the loop it was entered from" '(local local)
        (loop-tags '(define (f n)
                      (let outer ((i 0))
                        (if (< i n)
                            (let inner ((j 0)) (if (< j i) (inner (+ j 1)) (outer (+ i 1))))
                            i)))))
  (test "and both loops are placed inside the procedure" 2
        (inlined-loops '(define (f n)
                          (let outer ((i 0))
                            (if (< i n)
                                (let inner ((j 0)) (if (< j i) (inner (+ j 1)) (outer (+ i 1))))
                                i)))))
  (test "to the top-level procedure around it" '(local global)
        (loop-tags '(define (f n)
                      (let loop ((i 0)) (if (< i n) (loop (+ i 1)) (if (> n 0) (f (- n 1)) 'done))))))
  (test "two loops out" '(local local local)
        (loop-tags '(define (f n)
                      (let a ((i 0))
                        (if (< i n)
                            (let b ((j 0))
                              (if (< j i)
                                  (let c ((k 0)) (if (< k j) (c (+ k 1)) (a (+ i 1))))
                                  (b (+ j 1))))
                            i)))))
  (test "and all three placed inside" 3
        (inlined-loops '(define (f n)
                          (let a ((i 0))
                            (if (< i n)
                                (let b ((j 0))
                                  (if (< j i)
                                      (let c ((k 0)) (if (< k j) (c (+ k 1)) (a (+ i 1))))
                                      (b (+ j 1))))
                                i))))))

(test-group "loops - calls to a loop around that are not jumps"
  ;; The inner loop's value is wanted, so the body of the outer loop goes on
  ;; after it, and its call to the outer loop is an ordinary call; so the outer
  ;; loop is not called only by jumps, and is not placed inside. The inner one
  ;; is, where its value is wanted.
  (test "from a loop that is not placed inside" '(local)
        (loop-tags '(define (f n)
                      (let outer ((i 0))
                        (if (< i n)
                            (+ 1 (let inner ((j 0)) (if (< j i) (inner (+ j 1)) (outer (+ i 1)))))
                            i)))))
  (test "the outer loop not placed inside, the inner one for its value" '(0 1)
        (let ((definition '(define (f n)
                             (let outer ((i 0))
                               (if (< i n)
                                   (+ 1 (let inner ((j 0)) (if (< j i) (inner (+ j 1)) (outer (+ i 1)))))
                                   i)))))
          (list (inlined-loops definition) (loops-placed-for-value definition))))
  (test "from a procedure made inside the inner loop" '(local)
        (loop-tags '(define (f g n)
                      (let outer ((i 0))
                        (if (< i n)
                            (let inner ((j 0)) (if (< j i) (inner (+ j 1)) (g (lambda () (outer (+ i 1))))))
                            i))))))

(test-group "loops - calls that look like loops and are not"
  (test "a call that is not in tail position" '()
        (loop-tags '(define (f n) (if (= n 0) 0 (+ 1 (f (- n 1)))))))
  (test "a self-call with the wrong number of arguments" '()
        (loop-tags '(define (f n) (if (= n 0) 0 (f n n)))))
  (test "a procedure with a rest parameter" '()
        (loop-tags '(define (f . xs) (if (null? xs) 0 (f)))))
  (test "a call to a sibling in a letrec group" '()
        (loop-tags '(define (f n)
                      (letrec ((e (lambda (n) (if (= n 0) #t (o (- n 1)))))
                               (o (lambda (n) (if (= n 0) #f (e (- n 1))))))
                        (e n)))))
  ;; The call is in tail position in the inner lambda, which is a different
  ;; procedure from `loop`: jumping to the top of the inner one would be wrong.
  (test "a call to the enclosing loop from a nested procedure" '()
        (loop-tags '(define (f g)
                      (let loop ((i 0)) (if (< i 3) (g (lambda () (loop (+ i 1)))) i)))))
  (test "a call to the global from a nested procedure" '()
        (loop-tags '(define (f g) (g (lambda () (f g))))))
  ;; A loop name that is ever assigned may not name this procedure when the
  ;; call happens.
  (test "a loop whose name is assigned" '()
        (loop-tags '(define (f)
                      (let loop ((i 0))
                        (if (< i 3) (begin (set! loop loop) (loop (+ i 1))) i))))))

;; A loop's own iterations can jump, but entering it still made a closure and
;; returned a `TailCall` -- on every call of a procedure like `assq`, whose
;; lists are usually two long, that entry was nearly the whole cost. A `letrec`
;; whose name is only ever called, entered once in tail position and otherwise
;; only by its own looping calls, can be the enclosing procedure's own loop.
(test-group "loops - emitted inside the procedure that enters them"
  (test "a named let in tail position" 1
        (inlined-loops '(define (sum n)
                          (let loop ((i 0) (acc 0)) (if (> i n) acc (loop (+ i 1) (+ acc i)))))))
  (test "a do loop" 1
        (inlined-loops '(define (f n) (do ((i 0 (+ i 1)) (acc '() (cons i acc))) ((= i n) acc)))))
  (test "the loop inside an assq" 1
        (inlined-loops '(define (my-assq x l)
                          (letrec ((loop (lambda (l)
                                           (cond ((null? l) #f)
                                                 ((eq? x (car (car l))) (car l))
                                                 (else (loop (cdr l)))))))
                            (loop l)))))
  (test "a loop entered from inside another inlined loop" 2
        (inlined-loops '(define (f n)
                          (let a ((i 0))
                            (if (< i n)
                                (a (+ i 1))
                                (let b ((j i)) (if (> j 0) (b (- j 1)) (list i j)))))))))

;; A loop whose value the code after it wants is placed inside too: each way
;; out of its body leaves the loop with its value, and the code after goes on.
;; Made as a procedure instead, a loop in another loop's body was made again at
;; every turn of the outer one.
(test-group "loops - emitted inside the procedure that enters them, for their value"
  (test "a loop whose value its caller wants" '(0 1)
        (let ((definition '(define (f n) (+ 1 (let loop ((i 0)) (if (< i n) (loop (+ i 1)) i))))))
          (list (inlined-loops definition) (loops-placed-for-value definition))))
  (test "a do loop with more of the body after it" 1
        (loops-placed-for-value '(define (f v n) (do ((i 0 (+ i 1))) ((= i n)) (vector-set! v i i)) v)))
  (test "a loop in another loop's body, which goes round after it" '(1 1)
        (let ((definition '(define (f m)
                             (let rows ((i 0) (acc '()))
                               (if (= i (vector-length m))
                                   acc
                                   (let ((s (let cols ((j 0) (s 0))
                                              (if (= j 3) s (cols (+ j 1) (+ s (vector-ref (vector-ref m i) j)))))))
                                     (rows (+ i 1) (cons s acc))))))))
          (list (inlined-loops definition) (loops-placed-for-value definition))))
  (test "and its own iterations are jumps" '(local local)
        (loop-tags '(define (f m)
                      (let rows ((i 0) (acc '()))
                        (if (= i 3)
                            acc
                            (let ((s (let cols ((j 0) (s 0)) (if (= j 3) s (cols (+ j 1) (+ s j))))))
                              (rows (+ i 1) (cons s acc)))))))))

(test-group "loops - nested value-position loops are lifted as flat helpers"
  (test "a value-position loop containing an inner loop is lifted while the inner loop stays inline"
        '(0 1 1)
        (let ((definition '(define (f n)
                             (let ((s (let outer ((i 0) (acc 0))
                                        (if (= i n)
                                            acc
                                            (outer (+ i 1)
                                                   (+ acc (let inner ((j 0) (k 0))
                                                            (if (= j i) k (inner (+ j 1) (+ k j))))))))))
                               (+ s 1)))))
          (list (inlined-loops definition)
                (loops-placed-for-value definition)
                (lifted-loops definition))))
  (test "a value-position loop containing a tail-position inner loop is lifted and inner jumps to outer"
        '(1 0 1)
        (let ((definition '(define (f xs)
                             (list (let outer ((xs xs))
                                     (if (null? xs)
                                         'none
                                         (let inner ((n (car xs)))
                                           (if (= n 0) (outer (cdr xs)) (inner (- n 1))))))))))
          (list (inlined-loops definition)
                (loops-placed-for-value definition)
                (lifted-loops definition))))
  (test "a leaf value-position loop is not lifted"
        0
        (lifted-loops '(define (f n) (+ 1 (let loop ((i 0)) (if (< i n) (loop (+ i 1)) i)))))))

(test-group "loops - not emitted inside the procedure that enters them"
  (test "a loop that escapes as a value" 0
        (inlined-loops '(define (f) (let loop ((i 0)) (if (< i 3) (loop (+ i 1)) loop)))))
  (test "a loop that recurses rather than iterates" 0
        (inlined-loops '(define (f n) (let loop ((i n)) (if (= i 0) 0 (+ 1 (loop (- i 1))))))))
  (test "nor for its value" 0
        (loops-placed-for-value '(define (f n) (list (let loop ((i n)) (if (= i 0) 0 (+ 1 (loop (- i 1)))))))))
  (test "a loop called from a nested procedure" 0
        (inlined-loops '(define (f g)
                          (let loop ((i 0)) (if (< i 3) (g (lambda () (loop (+ i 1)))) i)))))
  (test "a mutually recursive group" 0
        (inlined-loops '(define (f n)
                          (letrec ((e (lambda (n) (if (= n 0) #t (o (- n 1)))))
                                   (o (lambda (n) (if (= n 0) #f (e (- n 1))))))
                            (e n))))))
