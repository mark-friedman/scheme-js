;; A body's definitions as `letrec` groups (src/compiler/ir.scm, "A body's
;; definitions")
;;
;; Runs in the compiler's own environment. A body's definitions whose values
;; are lambdas, and whose names are never assigned, are bound as `letrec`
;; groups, one for each strongly connected component of which refers to which,
;; each just before the first of the body's other forms that needs it; the
;; others stay definitions. A body defining a name another body of the
;; procedure defined renames its own. These check what the lowering decides,
;; from source run through the real expander (`analyze-lambda`, which the test
;; runner provides); that the code gives the interpreter's answers is checked
;; in both tiers by tests/tiers/internal_definition_tests.scm.

;; /**
;;  * The IR the lowering produces for a definition.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Its lambda's IR.
;;  * @throws If the lowering declined it, so a test cannot pass by accident on
;;  *   an empty result.
;;  */
(define (lowered definition)
  (let ((result (lower-lambda (analyze-lambda definition))))
    (if (lowered-lambda? result)
        (lowered-ir result)
        (error "the lowering declined the definition" (lowering-failure-reason result)))))

;; /**
;;  * The names of each `letrec` group in a definition's IR, in walk order.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} A list of name lists.
;;  */
(define (groups definition)
  (map cadr (ir-find (tagged? 'letrec) (lowered definition))))

;; /**
;;  * The names a definition's IR still defines with `define` nodes.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Symbols.
;;  */
(define (still-defined definition)
  (map cadr (ir-find (tagged? 'define) (lowered definition))))

;; /**
;;  * How many `letrec` groups in a definition are loops placed inside the
;;  * procedure (`inline-loop?`), in tail position or for their value.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {integer}
;;  */
(define (placed-loops definition)
  (count letrec-placed? (ir-find (tagged? 'letrec) (lowered definition))))

;; /**
;;  * The locals a definition's code boxes.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Symbols.
;;  */
(define (boxed definition)
  (plan-boxed (plan-lifting (lowered definition))))

;; /**
;;  * Whether two lists of name lists hold the same lists, each list's names in
;;  * any order: a group's names are a set.
;;  * @param {list} a - Lists of symbols.
;;  * @param {list} b - Lists of symbols.
;;  * @returns {boolean}
;;  */
(define (same-groups? a b)
  (and (= (length a) (length b))
       (every (lambda (x y) (lset= eq? x y)) a b)))

(test-group "fixing letrec - strongly connected components"
  (test "a cycle, one that reaches it, and one alone" #t
        (same-groups? '((a b) (c) (d))
                      (strongly-connected-components
                       '(a b c d)
                       (lambda (node) (cdr (assq node '((a b) (b a) (c a) (d))))))))
  (test "a component after the one it reaches" '((d) (c))
        (strongly-connected-components '(c d) (lambda (node) (if (eq? node 'c) '(d) '()))))
  (test "components that reach nothing keep the order given" '((x) (y) (z))
        (strongly-connected-components '(x y z) (lambda (node) '())))
  (test "a node that reaches itself" '((s))
        (strongly-connected-components '(s) (lambda (node) '(s)))))

(test-group "fixing letrec - which definitions become groups"
  (test "a loop defined inside" '((loop))
        (groups '(define (f n)
                   (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc i))))
                   (loop 0 0))))
  (test "two that call each other are one group" #t
        (same-groups? '((ev? od?))
                      (groups '(define (f n)
                                 (define (ev? k) (if (= k 0) #t (od? (- k 1))))
                                 (define (od? k) (if (= k 0) #f (ev? (- k 1))))
                                 (ev? n)))))
  (test "a helper and the loop that calls it are two groups, the helper outside" '((square) (loop))
        (groups '(define (f n)
                   (define (square x) (* x x))
                   (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc (square i)))))
                   (loop 0 0))))
  (test "a helper defined after the loop that calls it is still outside" '((square) (loop))
        (groups '(define (f n)
                   (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc (square i)))))
                   (define (square x) (* x x))
                   (loop 0 0))))
  (test "a value that is not a lambda stays a definition" '(count)
        (still-defined '(define (f)
                          (define count 0)
                          (define (next!) (set! count (+ count 1)) count)
                          next!)))
  (test "a lambda assigned later stays a definition" '((g) ())
        (let ((definition '(define (f)
                             (define (g) 1)
                             (set! g (lambda () 2))
                             (g))))
          (list (still-defined definition) (groups definition))))
  (test "letrec* is a body of definitions" '((g))
        (groups '(define (f)
                   (letrec* ((a 1) (g (lambda () a)))
                     (g))))))

(test-group "fixing letrec - literals bound by let"
  (test "a literal never assigned is bound by let, and boxed by nothing" '(() ())
        (let ((definition '(define (f)
                             (define mask 7)
                             (define (g x) (+ x mask))
                             (g 1))))
          (list (still-defined definition) (boxed definition))))
  (test "a literal after the procedure that refers to it, called after both" '()
        (still-defined '(define (f)
                          (define (g) mask)
                          (define mask 7)
                          (g))))
  (test "a literal a value before it refers to stays a definition" '(v mask)
        (still-defined '(define (f)
                          (define v (list (lambda () mask)))
                          (define mask 7)
                          ((car v)))))
  (test "a literal assigned later stays a definition" '(n)
        (still-defined '(define (f)
                          (define n 0)
                          (set! n (+ n 1))
                          n))))

(test-group "fixing letrec - where groups are placed"
  (test "a group a definition before it needs is bound before that definition" #t
        (let ((ir (lowered '(define (f)
                              (define x (g))
                              (define (g) 1)
                              x))))
          ;; The body is the group, the definition of x inside it.
          (and (eq? (car ir) 'lambda)
               (eq? (car (lambda-body ir)) 'letrec)
               (equal? (cadr (lambda-body ir)) '(g))
               (pair? (ir-find (tagged? 'define) (cadddr (lambda-body ir)))))))
  (test "a loop entered by the body's tail call after an expression is placed" 1
        (placed-loops '(define (f n)
                         (display n)
                         (define (loop i) (if (= i 0) 0 (loop (- i 1))))
                         (loop n))))
  (test "a loop the body enters, with a helper beside it, is placed" 1
        (placed-loops '(define (f n)
                         (define (square x) (* x x))
                         (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc (square i)))))
                         (loop 0 0))))
  (test "a loop is placed though a procedure defined after it is called by nothing" 1
        (placed-loops '(define (f n)
                         (define (loop i) (if (= i 0) 0 (loop (- i 1))))
                         (define (unused) n)
                         (loop n))))
  (test "a procedure called by nothing is bound around the body, the loop around its call" '((unused) (loop))
        (groups '(define (f n)
                   (define (loop i) (if (= i 0) 0 (loop (- i 1))))
                   (define (unused) n)
                   (loop n))))
  (test "a loop and a helper defined inside box nothing" '()
        (boxed '(define (f n)
                  (define (square x) (* x x))
                  (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc (square i)))))
                  (loop 0 0)))))

(test-group "fixing letrec - the same name defined in two bodies"
  (test "a body inside a body renames its definition" #t
        (let ((names (apply append (groups '(define (f n)
                                              (define (step i) (* i 2))
                                              (define inner
                                                (let ()
                                                  (define (step i) (+ i 100))
                                                  (step n)))
                                              (list inner (step n)))))))
          (and (= (length names) 2)
               (not (eq? (car names) (cadr names)))
               (equal? (map (lambda (name) (written-name (symbol->string name))) names)
                       '("step" "step")))))
  (test "a body that alone defines a name keeps it" '((loop))
        (groups '(define (f n)
                   (define (loop i) (if (= i 0) 0 (loop (- i 1))))
                   (loop n)))))
