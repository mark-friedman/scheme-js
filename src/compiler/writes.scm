;;; Loops that write vectors: their copies on raw doubles, reading first.
;;;
;;; The innermost loop of `four1` in benchmarks/r7rs/src/fft.scm reads four
;;; elements of a vector of inexact reals, combines them with two reals bound
;;; outside the loop, and writes four elements back; its elements are boxes
;;; wherever they are integral, `0.0` among them, so its arithmetic went
;;; through the runtime's generic operations. The copy of a loop on raw
;;; doubles (`emit-loop-copy!` in emit.scm) can run it on doubles if it reads
;;; each element it computes with as a double -- leaving to the ordinary loop
;;; if the element is not an inexact real -- and boxes only what it writes.
;;;
;;; Leaving is sound only before the iteration has done anything that can be
;;; seen: the ordinary loop runs the iteration again from its head, with the
;;; copy's values. So this file rewrites the loop for its copy so that every
;;; such read comes before the iteration's first write:
;;;
;;; - A read of an element whose value is an operand of `+`, `-` or `*`
;;;   beside a real -- a local bound outside the loop or by a `let`, or an
;;;   inexact constant -- becomes a `let` binding a read of the element as a
;;;   raw double (`raw-read`), placed before the expression that reads it,
;;;   and before the first write where the loop writes. A local bound outside
;;;   the loop is tested inexact as the copy is entered: an exact one, an
;;;   index or a count beside elements that are exact too, would have the
;;;   copy leave at the read every time.
;;; - A read the loop makes after a write is moved above the writes only
;;;   where its index can never be the written one's: the indices are sums of
;;;   locals and constants, whose difference is a nonzero constant or a sum of
;;;   locals bound outside the loop, tested once as the copy is entered; a
;;;   read of another vector than the one written, where the two vectors are
;;;   not the same object, tested too.
;;; - A `let` bound to a sum of locals and constants is written into its uses,
;;;   so that an index computed from the loop's counter is a small integer as
;;;   the counter is (`small-depth` in emit.scm): `j` in `(let ((j (+ i mmax)))
;;;   ...)`.
;;; - A way out of the iteration through code the copy cannot run -- a call of
;;;   a procedure, a turn of a loop around this one -- becomes a leave, which
;;;   hands the iteration to the ordinary loop.
;;;
;;; The rewritten body is the copy's alone: the ordinary loop is as written.
;;; Its locals are the copy's to hold; each index read or moved, and each
;;; local of a test of indices, must be one the copy holds as a small integer,
;;; so that computing it earlier than the loop does cannot raise an error.

;; /**
;;  * A read of an element as a raw double, which the copy of a loop leaves at
;;  * unless the element is an inexact real (`with-double` in emit.scm).
;;  * @param {list} fn - The `vector-ref` call's operator node.
;;  * @param {list} vector - The vector's node, a local.
;;  * @param {list} index - The index's node.
;;  * @returns {list} A `call` IR node.
;;  */
(define (raw-read fn vector index)
  (list 'call (list 'raw-read fn) (list vector index) #f #f))

;; /**
;;  * Whether a node is a `raw-read`.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (raw-read? node)
  (and (eq? (car node) 'call) (eq? (car (cadr node)) 'raw-read)))

;; /**
;;  * Whether a body has a `raw-read`.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (raw-reads? node)
  (case (car node)
    ((if) (any raw-reads? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any raw-reads? (cadr node)))
    ((let) (or (raw-reads? (caddr node)) (raw-reads? (cadddr node))))
    ((call) (or (raw-read? node) (any raw-reads? (caddr node))))
    (else #f)))

;; /**
;;  * Whether a body has a leave, which hands an iteration to the ordinary
;;  * loop where the copy cannot run it.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (leave-in? node)
  (case (car node)
    ((leave) #t)
    ((if) (any leave-in? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any leave-in? (cadr node)))
    ((let) (or (leave-in? (caddr node)) (leave-in? (cadddr node))))
    ((call) (any leave-in? (caddr node)))
    (else #f)))

;; /**
;;  * The indices of the globals a body's `raw-read`s read vectors through,
;;  * whose bindings the copy needs intact, as it needs its operators'
;;  * (`operator-indices` in emit.scm): all but those nothing can change.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The indices, perhaps repeated.
;;  */
(define (read-operator-indices form node)
  (case (car node)
    ((if) (append-map (lambda (n) (read-operator-indices form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (read-operator-indices form n)) (cadr node)))
    ((let) (append (read-operator-indices form (caddr node)) (read-operator-indices form (cadddr node))))
    ((call)
     (append (append-map (lambda (n) (read-operator-indices form n)) (caddr node))
             (let ((fn (and (raw-read? node) (cadr (cadr node)))))
               (if (and fn (eq? (car fn) 'global) (not (memq (cadr fn) (unit-fixed (form-unit form)))))
                   (list (global-index (form-unit form) (cadr fn)))
                   '()))))
    (else '())))

;; /**
;;  * Emits a `raw-read`, the `let` binding it in the copy of a loop
;;  * (`with-double` in emit.scm): the element's double into the variable of
;;  * the copy's own that holds the local, or a break out of the copy, to the
;;  * ordinary loop, where the vector is not one, the index is not inside it,
;;  * or the element is not an inexact real. An exact element is left to the
;;  * ordinary loop rather than read as a double: arithmetic on it beside
;;  * another exact value is exact.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The `raw-read`.
;;  * @param {string} own - The variable that takes the double.
;;  * @returns {unspecified}
;;  */
(define (emit-raw-read! form node own)
  (let* ((args (caddr node))
         (vector (js (js-local form (cadr (car args)))))
         (index (cadr args))
         ;; An index of the copy's small integers is a JavaScript integer
         ;; (`small-depth` in emit.scm), so only its range is tested.
         (small (small-depth form index (form-smalls form)))
         (at (temp! form))
         (element (temp! form))
         (leave (list (list 'break (form-leave form)))))
    (emit! form (list 'assign (js at) (if small (emit-small form index) (emit-value! form index))))
    (emit! form (list 'guarded
                      (js "!(" (if small
                                   (js "Array.isArray(" vector ") && " at " >= 0 && " at " < "
                                       (property-object vector) ".length")
                                   (vector-index-test (list vector (js at))))
                          ")")
                      leave))
    (emit! form (list 'assign (js element) (js (property-object vector) "[" at "]")))
    (emit! form (list 'guarded
                      (js "typeof " element " === 'number' ? Number.isInteger(" element ") : !(" element
                          " instanceof R.Flonum)")
                      leave))
    ;; Under a unary `+`, a number to the engine, as the copy's doubles are
    ;; unboxed as it is entered (`emit-loop-copy!` in emit.scm).
    (emit! form (list 'assign (js own) (js "+(typeof " element " === 'number' ? " element " : " element ".value)")))))

;; ---------------------------------------------------------------------------
;; Sums of locals and constants
;; ---------------------------------------------------------------------------

;; /**
;;  * A sum of locals and a constant, `(constant . terms)`, each term `(local .
;;  * coefficient)` with a coefficient other than 0: an index, or the
;;  * difference of two.
;;  */

;; /**
;;  * The sum of locals and a constant a node is, where it is an exact integer
;;  * constant, a local, or `+` or `-` of two such nodes; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {pair|boolean}
;;  */
(define (linear-of form node)
  (case (car node)
    ((const) (and (exact-integer? (cadr node)) (cons (cadr node) '())))
    ((local) (cons 0 (list (cons (cadr node) 1))))
    ((call)
     (let ((op (and (not (call-loop node)) (inlined-operator form node)))
           (args (caddr node)))
       (and (memq op '(+ -))
            (= (length args) 2)
            (let ((a (linear-of form (car args)))
                  (b (linear-of form (cadr args))))
              (and a b (linear-plus a b (if (eq? op '+) 1 -1)))))))
    (else #f)))

;; /**
;;  * a + sign * b, of two sums of locals and constants.
;;  * @param {pair} a - A sum.
;;  * @param {pair} b - Another.
;;  * @param {integer} sign - 1 or -1.
;;  * @returns {pair}
;;  */
(define (linear-plus a b sign)
  (cons (+ (car a) (* sign (car b)))
        (fold (lambda (term terms)
                (let* ((old (assq (car term) terms))
                       (coefficient (+ (if old (cdr old) 0) (* sign (cdr term))))
                       (others (remove (lambda (t) (eq? (car t) (car term))) terms)))
                  (if (zero? coefficient) others (append others (list (cons (car term) coefficient))))))
              (cdr a)
              (cdr b))))

;; /**
;;  * Whether two sums are the same sum.
;;  * @param {pair} a - A sum.
;;  * @param {pair} b - Another.
;;  * @returns {boolean}
;;  */
(define (linear=? a b)
  (let ((difference (linear-plus a b -1)))
    (and (zero? (car difference)) (null? (cdr difference)))))

;; /**
;;  * The locals of a sum.
;;  * @param {pair} sum - The sum.
;;  * @returns {list}
;;  */
(define (linear-locals sum)
  (map car (cdr sum)))

;; ---------------------------------------------------------------------------
;; The rewrite
;; ---------------------------------------------------------------------------

;; /**
;;  * A local for an element the copy of a loop reads as a raw double, named
;;  * in the generated code for the vector -- `data_1` -- as the expander would
;;  * name it: its symbol has a space, which no name the expander makes or the
;;  * reader reads has, so it is no other local.
;;  * @param {form} form - The emission.
;;  * @param {symbol} vector - The vector's local.
;;  * @param {integer} n - Which of the loop's reads of the vector it is.
;;  * @returns {symbol} The read's local.
;;  */
(define (element-local! form vector n)
  (let* ((names (function-names (form-unit form) (form-ir form)))
         (suffix (number->string n))
         (symbol (string->symbol (string-append (symbol->string vector) " " suffix))))
    (unless (weak-table-ref (local-names-by-local names) symbol)
      (let ((name (untaken-name names (string-append (local-name names vector) "_" suffix))))
        (weak-table-set! (local-names-by-local names) symbol name)
        (weak-table-set! (local-names-taken names) (string->symbol name) #t)))
    symbol))

;; /**
;;  * Whether a node is a call with an effect: of a primitive the copy inlines
;;  * that does more than compute (`raw-pure-operators` in raw.scm), a
;;  * `vector-set!` among them.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (effect-call? form node)
  (and (eq? (car node) 'call)
       (not (call-loop node))
       (let ((op (inlined-operator form node)))
         (and op (not (memq op raw-pure-operators)) #t))))

;; /**
;;  * Whether a node has an effect anywhere in it (`effect-call?`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (has-effect? form node)
  (case (car node)
    ((if) (any (lambda (n) (has-effect? form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any (lambda (n) (has-effect? form n)) (cadr node)))
    ((let) (or (has-effect? form (caddr node)) (has-effect? form (cadddr node))))
    ((call) (or (effect-call? form node) (any (lambda (n) (has-effect? form n)) (caddr node))))
    (else #f)))

;; /**
;;  * A node in the place of another: in tail position if the other was, so
;;  * that a loop that ends with it still does.
;;  * @param {list} old - The node replaced.
;;  * @param {list} new - Its replacement, a local or a call.
;;  * @returns {list} The replacement.
;;  */
(define (in-place-of old new)
  (rebuilt old
           (case (car new)
             ((local) (list 'local (cadr new) (node-tail? old) (cadddr new)))
             ((call) (cons* 'call (cadr new) (caddr new) (node-tail? old) (cddddr new)))
             (else new))))

;; /**
;;  * The body of a loop with each `let` bound to a sum of locals and
;;  * constants written into its uses.
;;  * @param {form} form - The emission.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} Two values: the body, and the locals the sums written in
;;  *   read, perhaps repeated.
;;  */
(define (sums-written-in form body)
  (let ((read '()))
    (define (walk node sums)
      (case (car node)
        ((local) (let ((sum (assq (cadr node) sums)))
                   (if sum (in-place-of node (cdr sum)) node)))
        ((if) (rebuilt node (cons* 'if (walk (cadr node) sums) (walk (caddr node) sums)
                                   (walk (cadddr node) sums) (cddddr node))))
        ((seq) (rebuilt node (cons* 'seq (map (lambda (n) (walk n sums)) (cadr node)) (cddr node))))
        ((let)
         (let ((init (walk (caddr node) sums)))
           (if (and (memq (car init) '(call local))
                    (not (boxed-local? form (cadr node)))
                    (linear-of form init))
               (begin
                 (set! read (append (linear-locals (linear-of form init)) read))
                 (walk (cadddr node) (cons (cons (cadr node) init) sums)))
               (rebuilt node (cons* 'let (cadr node) init (walk (cadddr node) sums) (cddddr node))))))
        ((call) (rebuilt node (cons* 'call (cadr node) (map (lambda (n) (walk n sums)) (caddr node))
                                     (cdddr node))))
        (else node)))
    (let ((body (walk body '())))
      (values body read))))

;; /**
;;  * The body of a loop rewritten for its copy on raw doubles, reading first
;;  * (see the head of this file): for a loop that reads an element it
;;  * computes with, beside a real. Not for one that does nothing the copy
;;  * cannot whose rewriting would leave somewhere, which runs as it is better
;;  * than not at all.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} Three values: the body; the tests the copy needs on
;;  *   entry, each `(distinct vector vector)`, `(nonzero sum)` or `(inexact
;;  *   local)`; and the locals it must hold as small integers. Three #f
;;  *   where there is no such body.
;;  */
(define (reads-first-body form name params body)
  (let ((outer? (lambda (local)
                  (not (or (memq local params) (boxed-local? form local))))))
    ;; Whether a node does something an iteration cannot be run again after,
    ;; and whether the copy can run it. Named, rather than a closure at each
    ;; use: Kawa 3.1.1, compiling the compiler as the benchmark `sjscompiler`,
    ;; inlines `tail-sequence` into `tail` and emits bytecode the JVM rejects
    ;; for a closure over `form` passed to `list-index` there.
    (define (effect? node) (has-effect? form node))
    (define (copyable? node) (pure-loop-body? form node name))
    ;; Whether a node is an operand beside which an element read is worth
    ;; reading as a double: a real bound outside the loop, tested inexact on
    ;; entry, or by a `let`, or an inexact constant -- not the loop's
    ;; variables, which may be exact counters, nor another element, which
    ;; may be exact too.
    (define (real-beside? node)
      (case (car node)
        ((const) (let ((v (cadr node))) (and (real? v) (inexact? v))))
        ((local) (not (memq (cadr node) params)))
        (else #f)))
    ;; Whether a node reads an element of a vector bound outside the loop at
    ;; an index that is a sum of locals and constants.
    (define (element-read? node)
      (and (eq? (car node) 'call)
           (not (call-loop node))
           (eq? (inlined-operator form node) 'vector-ref)
           (= (length (caddr node)) 2)
           (eq? (car (car (caddr node))) 'local)
           (outer? (cadr (car (caddr node))))
           (linear-of form (cadr (caddr node)))
           #t))
    ;; Whether a body reads an element as a double anywhere.
    (define (double-reads? node)
      (case (car node)
        ((if) (any double-reads? (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (any double-reads? (cadr node)))
        ((let) (or (double-reads? (caddr node)) (double-reads? (cadddr node))))
        ((call)
         (or (pair? (read-operands node))
             (any double-reads? (caddr node))))
        (else #f)))
    ;; The operands of a call that are element reads to read as doubles.
    (define (read-operands node)
      (let ((args (caddr node))
            (op (and (not (call-loop node)) (inlined-operator form node))))
        (if (and op (double-arithmetic? op) (= (length args) 2))
            (filter (lambda (arg) arg)
                    (list (and (element-read? (car args)) (real-beside? (cadr args)) (car args))
                          (and (element-read? (cadr args)) (real-beside? (car args)) (cadr args))))
            '())))
    ;; The reads a node makes as doubles, as `replace-reads` finds them.
    (define (double-reads-in node)
      (case (car node)
        ((call)
         (let ((reading (read-operands node)))
           (append reading
                   (append-map double-reads-in
                               (filter (lambda (arg) (not (memq arg reading))) (caddr node))))))
        ((if) (append-map double-reads-in (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map double-reads-in (cadr node)))
        (else '())))
    (define pure (copyable? body))
    ;; The locals the body binds.
    (define bound
      (let walk ((node body))
        (case (car node)
          ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
          ((seq) (append-map walk (cadr node)))
          ((let) (cons (cadr node) (append (walk (caddr node)) (walk (cadddr node)))))
          ((call) (append-map walk (caddr node)))
          (else '()))))
    (cond
      ((not (double-reads? body))
       (values #f #f #f))
      (else
       (let*-values (((body summed) (sums-written-in form body)))
         (let ((tests '())
               (moved '())
               (count 0))
           ;; Notes a test the copy needs on entry.
           (define (test! test)
             (unless (member test tests) (set! tests (cons test tests))))
           ;; A read's local, new, and its binding.
           (define (new-read node)
             (set! count (+ count 1))
             (let* ((vector (car (caddr node)))
                    (local (element-local! form (cadr vector) count)))
               (cons local (raw-read (cadr node) vector (cadr (caddr node))))))
           ;; Reads in a node that has no effect, as the iteration does before
           ;; its first write, replaced by locals: `known` the reads bound
           ;; already on the way here, `(vector sum local)`. Answers the node,
           ;; the new bindings in order, and the reads now known.
           (define (replace-reads node known)
             (case (car node)
               ((call)
                (let ((reading (read-operands node)))
                  ;; The local bound outside the loop beside a read, tested.
                  (for-each (lambda (other)
                              (if (and (eq? (car other) 'local) (not (memq (cadr other) bound)))
                                  (test! (list 'inexact (cadr other)))))
                            (let ((args (caddr node)))
                              (if (null? reading)
                                  '()
                                  (append (if (memq (car args) reading) (list (cadr args)) '())
                                          (if (memq (cadr args) reading) (list (car args)) '())))))
                  (let loop ((args (caddr node)) (done '()) (bindings '()) (known known))
                    (if (null? args)
                        (values (rebuilt node (cons* 'call (cadr node) (reverse done) (cdddr node)))
                                bindings known)
                        (let ((arg (car args)))
                          (if (memq arg reading)
                              (let* ((vector (cadr (car (caddr arg))))
                                     (sum (linear-of form (cadr (caddr arg))))
                                     (hit (find (lambda (k) (and (eq? (car k) vector) (linear=? (cadr k) sum)))
                                                known)))
                                (set! moved (append (linear-locals sum) moved))
                                (if hit
                                    (loop (cdr args) (cons (list 'local (caddr hit) #f #f) done) bindings known)
                                    (let ((binding (new-read arg)))
                                      (loop (cdr args)
                                            (cons (list 'local (car binding) #f #f) done)
                                            (append bindings (list binding))
                                            (cons (list vector sum (car binding)) known)))))
                              (let*-values (((arg more known) (replace-reads arg known)))
                                (loop (cdr args) (cons arg done) (append bindings more) known))))))))
               ((if)
                (let*-values (((test b1 known) (replace-reads (cadr node) known))
                              ((then b2 known) (replace-reads (caddr node) known))
                              ((other b3 known) (replace-reads (cadddr node) known)))
                  (values (rebuilt node (cons* 'if test then other (cddddr node))) (append b1 b2 b3) known)))
               ((seq)
                (let loop ((exprs (cadr node)) (done '()) (bindings '()) (known known))
                  (if (null? exprs)
                      (values (rebuilt node (cons* 'seq (reverse done) (cddr node))) bindings known)
                      (let*-values (((expr more known) (replace-reads (car exprs) known)))
                        (loop (cdr exprs) (cons expr done) (append bindings more) known)))))
               ;; A read inside a `let` might use what it binds; it stays.
               (else (values node '() known))))
           ;; A node wrapped in `let`s binding reads, in tail position as it is.
           (define (with-reads bindings node)
             (fold-right (lambda (binding inner)
                           (list 'let (car binding) (cdr binding) inner (node-tail? node)
                                 (if (ir-callable? inner) #t #f)))
                         node
                         bindings))
           ;; Each statement of a sequence with its reads replaced, the reads
           ;; known, and the bindings made.
           (define (replace-all nodes known)
             (let loop ((nodes nodes) (done '()) (bindings '()) (known known))
               (if (null? nodes)
                   (values (reverse done) bindings known)
                   (let*-values (((node more known) (replace-reads (car nodes) known)))
                     (loop (cdr nodes) (cons node done) (append bindings more) known)))))
           ;; A node in tail position the iteration reaches before its first
           ;; write, rewritten; a leave where the copy cannot run it.
           (define (tail node known)
             (or (case (car node)
                   ((if)
                    (and (not (effect? (cadr node)))
                         (copyable? (cadr node))
                         (let*-values (((test bindings known) (replace-reads (cadr node) known)))
                           ;; In order: each branch numbers the reads it makes.
                           (let* ((then (tail (caddr node) known))
                                  (other (tail (cadddr node) known)))
                             (with-reads bindings (rebuilt node (cons* 'if test then other (cddddr node))))))))
                   ((let)
                    (and (not (effect? (caddr node)))
                         (copyable? (caddr node))
                         (let*-values (((init bindings known) (replace-reads (caddr node) known)))
                           (with-reads bindings
                                       (rebuilt node (cons* 'let (cadr node) init (tail (cadddr node) known)
                                                            (cddddr node)))))))
                   ((seq) (tail-sequence node known))
                   (else
                    (and (copyable? node)
                         (not (effect? node))
                         (let*-values (((node bindings known) (replace-reads node known)))
                           (with-reads bindings node)))))
                 (list 'leave)))
           ;; A sequence in tail position, before the iteration's first write.
           (define (tail-sequence node known)
             (let* ((exprs (cadr node))
                    (first-write (list-index effect? exprs)))
               (cond
                 ((null? exprs) node)
                 ((not first-write)
                  (and (every copyable? (drop-right exprs 1))
                       (let*-values (((before bindings known) (replace-all (drop-right exprs 1) known)))
                         (with-reads bindings
                                     (rebuilt node (cons* 'seq (append before (list (tail (last exprs) known)))
                                                          (cddr node)))))))
                 (else
                  (and (every copyable? exprs)
                       (let*-values (((before bindings known) (replace-all (take exprs first-write) known))
                                     ((after more) (writes-and-after (drop exprs first-write) known)))
                         (and after
                              (with-reads (append bindings more)
                                          (rebuilt node (cons* 'seq (append before after) (cddr node)))))))))))
           ;; The statements of a sequence from its first write, with the
           ;; reads they make bound before it: each a `vector-set!` of a
           ;; vector bound outside the loop or a statement with no effect, the
           ;; last, in tail position, with none. Each read must not meet a
           ;; write made before it (`test!`). Answers the statements and the
           ;; bindings, or #f and '().
           (define (writes-and-after exprs known)
             (let loop ((exprs exprs) (done '()) (bindings '()) (known known) (writes '()))
               (if (null? exprs)
                   (values (reverse done) bindings)
                   (let* ((expr (car exprs))
                          (write (and (effect-call? form expr) (write-of expr))))
                     (if (or (and (effect? expr)
                                  (not (and write
                                            (not (any effect? (caddr expr)))
                                            (pair? (cdr exprs)))))
                             ;; Each read, made now before every write, a
                             ;; read of an element read before too among
                             ;; them, must not meet the writes before it.
                             (not (every (lambda (read) (unmet? read writes)) (double-reads-in expr))))
                         (values #f '())
                         (let*-values (((expr more known) (replace-reads expr known)))
                           (loop (cdr exprs) (cons expr done) (append bindings more) known
                                 (if write (cons write writes) writes))))))))
           ;; A write's vector and index, `(vector . sum)`, for a `vector-set!`
           ;; of a vector bound outside the loop at a sum of locals; else #f.
           (define (write-of expr)
             (let ((args (caddr expr)))
               (and (eq? (inlined-operator form expr) 'vector-set!)
                    (= (length args) 3)
                    (eq? (car (car args)) 'local)
                    (outer? (cadr (car args)))
                    (let ((sum (linear-of form (cadr args))))
                      (and sum (cons (cadr (car args)) sum))))))
           ;; Whether a read can be moved above each of the writes, noting the
           ;; tests on entry that make it so.
           (define (unmet? read writes)
             (let ((vector (cadr (car (caddr read))))
                   (sum (linear-of form (cadr (caddr read)))))
               (every (lambda (write)
                        (if (eq? (car write) vector)
                            (let ((difference (linear-plus sum (cdr write) -1)))
                              (cond ((null? (cdr difference)) (not (zero? (car difference))))
                                    ((any (lambda (local) (not (outer? local))) (linear-locals difference)) #f)
                                    (else (set! moved (append (linear-locals difference) moved))
                                          (test! (list 'nonzero difference))
                                          #t)))
                            (begin (test! (list 'distinct vector (car write))) #t)))
                      writes)))
           (let ((rewritten (tail body '())))
             (if (and (looping-call-in? rewritten name) (not (and pure (leave-in? rewritten))))
                 (values rewritten (reverse tests) (append summed moved))
                 (values #f #f #f)))))))))

;; /**
;;  * Whether a body has a looping call of a loop, its own iteration.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} name - The loop's name.
;;  * @returns {boolean}
;;  */
(define (looping-call-in? node name)
  (case (car node)
    ((if) (any (lambda (n) (looping-call-in? n name)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any (lambda (n) (looping-call-in? n name)) (cadr node)))
    ((let) (or (looping-call-in? (caddr node) name) (looping-call-in? (cadddr node) name)))
    ((call) (or (and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                (any (lambda (n) (looping-call-in? n name)) (caddr node))))
    (else #f)))

;; /**
;;  * The JavaScript of a test the copy of a loop needs on entry
;;  * (`reads-first-body`).
;;  * @param {form} form - The emission.
;;  * @param {list} test - `(distinct vector vector)`, `(nonzero sum)` or
;;  *   `(inexact local)`.
;;  * @returns {list} The test.
;;  */
(define (entry-test-js form test)
  (case (car test)
    ((distinct) (js "(" (js-local form (cadr test)) " !== " (js-local form (caddr test)) ")"))
    ((inexact)
     (let ((v (js-local form (cadr test))))
       (js "((typeof " v " === 'number' && !Number.isInteger(" v ")) || " v " instanceof R.Flonum)")))
    (else
     ;; The sum with its first coefficient positive: `mmax !== 1` rather
     ;; than `-mmax !== -1`.
     (let* ((sum (cadr test))
            (sum (if (negative? (cdr (car (cdr sum)))) (linear-plus (cons 0 '()) sum -1) sum))
            (term (lambda (t)
                    (case (cdr t)
                      ((1) (js-local form (car t)))
                      ((-1) (js "-" (js-local form (car t))))
                      (else (js "(" (number->string (cdr t)) " * " (js-local form (car t)) ")"))))))
       (js "(" (fold (lambda (t text) (js text " + " (term t))) (term (car (cdr sum))) (cdr (cdr sum)))
           " !== " (number->string (- (car sum))) ")")))))
