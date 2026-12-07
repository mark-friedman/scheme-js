;;; Loops on complex numbers, held as pairs of raw doubles.
;;;
;;; A loop over an inexact complex number -- `count` in
;;; benchmarks/r7rs/src/mbrotZ.scm, which iterates z := z*z + z0 -- spends its
;;; time making a `Complex` for each product and each sum, through the
;;; runtime's generic arithmetic. The copy of a loop on raw doubles
;;; (`emit-loop-copy!` in emit.scm) can hold such a number as its two parts,
;;; each a raw double, as it holds an inexact real: entered when the number
;;; arrives an inexact complex, its parts read, and made a `Complex` again only
;;; as the copy leaves.
;;;
;;; This file rewrites the loop for that copy rather than teach the copy a
;;; second kind of value. Each local held so becomes two locals, its parts;
;;; `real-part` and `imag-part` of it become the part; and `+`, `-` and `*` of
;;; two such numbers become the arithmetic of their parts, as calls of
;;; JavaScript's operators (`raw-op`), in the order the runtime does them for
;;; two inexact complex numbers (`addComplex`, `subComplex` and `mulComplex` in
;;; runtime.js, `complexAdd` and `complexMul` in
;;; src/core/primitives/math.js), so that the copy computes the same doubles
;;; as the ordinary loop. The copy's own analysis then holds the parts raw.
;;;
;;; A loop's variable, or a local bound outside the loop, is held so only
;;; where each use of it is one of those: a part read, an operand of such
;;; arithmetic beside another such number, or the value passed back to the
;;; loop for a variable held so. Anything else -- the number returned,
;;; compared, bound by a `let`, or combined with a real, which the tower does
;;; differently -- keeps it a Scheme value.

;; /**
;;  * The largest number of nodes the parts of one expression on complex
;;  * numbers may take: each product writes each of its operands' parts twice,
;;  * so a product of products is four times the size, and a long chain of
;;  * them would write out the same arithmetic many times over.
;;  */
(define complex-parts-limit 64)

;; /**
;;  * The operator of a call that is arithmetic on two complex numbers held as
;;  * pairs of raw doubles, inlined where its operands are numbers: `+`, `-` or
;;  * `*` of two operands; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (complex-operator form node)
  (and (eq? (car node) 'call)
       (not (call-loop node))
       (= (length (caddr node)) 2)
       (let ((op (inlined-operator form node)))
         (and (memq op '(+ - *)) op))))

;; /**
;;  * The operator of a call that reads a part of a number, inlined:
;;  * `real-part` or `imag-part` of one operand; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (part-operator form node)
  (and (eq? (car node) 'call)
       (not (call-loop node))
       (= (length (caddr node)) 1)
       (let ((op (inlined-operator form node)))
         (and (memq op '(real-part imag-part)) op))))

;; /**
;;  * Whether a node is an inexact complex number held as two raw doubles,
;;  * where `complexes` are: such a local, or arithmetic of two such nodes.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} complexes - The locals held as pairs of raw doubles.
;;  * @returns {boolean}
;;  */
(define (complex-node? form node complexes)
  (case (car node)
    ((local) (and (memq (cadr node) complexes) #t))
    ((call) (and (complex-operator form node)
                 (every (lambda (arg) (complex-node? form arg complexes)) (caddr node))))
    (else #f)))

;; /**
;;  * The locals of `complexes` a loop's body uses other than as a pair of raw
;;  * doubles serves: as a Scheme value anywhere, and a variable of the loop
;;  * passed anything else by a looping call -- all of them, by a looping call
;;  * of another arity.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} complexes - The locals taken to be held so.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (complex-misuses form name params complexes body)
  (define (held? node) (complex-node? form node complexes))
  (let walk ((node body))
    (case (car node)
      ((local) (if (memq (cadr node) complexes) (list (cadr node)) '()))
      ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map walk (cadr node)))
      ((let) (append (walk (caddr node)) (walk (cadddr node))))
      ((call)
       (let ((args (caddr node)))
         (cond ((and (part-operator form node) (held? (car args))) '())
               ((and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                (if (= (length args) (length params))
                    (append-map (lambda (param arg)
                                  (cond ((not (memq param complexes)) (walk arg))
                                        ((held? arg) '())
                                        (else (cons param (walk arg)))))
                                params args)
                    (append (filter (lambda (param) (memq param complexes)) params)
                            (append-map walk args))))
               (else (append-map walk args)))))
      (else '()))))

;; /**
;;  * The locals a loop's body reads that are bound outside it: neither the
;;  * loop itself, its variables, nor bound by its `let`s.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} bound - The locals bound where it is.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (outer-locals node bound)
  (let walk ((node node) (bound bound))
    (case (car node)
      ((local) (if (memq (cadr node) bound) '() (list (cadr node))))
      ((if) (append-map (lambda (n) (walk n bound)) (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map (lambda (n) (walk n bound)) (cadr node)))
      ((let) (append (walk (caddr node) bound) (walk (cadddr node) (cons (cadr node) bound))))
      ((call) (append-map (lambda (n) (walk n bound)) (cons (cadr node) (caddr node))))
      (else '()))))

;; /**
;;  * The locals a loop's body uses as complex numbers: the operands of its
;;  * part reads and of its `+`, `-` and `*` of two operands that are locals.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (complex-operands form node)
  (case (car node)
    ((if) (append-map (lambda (n) (complex-operands form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (complex-operands form n)) (cadr node)))
    ((let) (append (complex-operands form (caddr node)) (complex-operands form (cadddr node))))
    ((call)
     (append (if (or (part-operator form node) (complex-operator form node))
                 (filter-map (lambda (arg) (and (eq? (car arg) 'local) (cadr arg))) (caddr node))
                 '())
             (append-map (lambda (n) (complex-operands form n)) (caddr node))))
    (else '())))

;; /**
;;  * The locals a loop's copy can hold as pairs of raw doubles: the greatest
;;  * set of the loop's variables and the locals bound outside it that it
;;  * reads, none boxed and each used as a complex number (`complex-operands`),
;;  * such that `complex-misuses` finds none of them misused. A variable whose
;;  * first value is a constant other than an inexact complex number is not
;;  * one: the copy would never be entered. Nor is one only passed back to the
;;  * loop as it is, which the copy keeps as the ordinary loop does, rather
;;  * than enter only when it is complex. None, unless one of the loop's
;;  * variables is held so.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} The locals.
;;  */
(define (complex-loop-locals form name params entries body)
  (let* ((constant-params (filter-map (lambda (param entry)
                                        (and (eq? (car entry) 'const)
                                             (let ((v (cadr entry)))
                                               (not (and (number? v) (not (real? v)) (inexact? v))))
                                             param))
                                      params entries))
         (used (complex-operands form body))
         (candidates (filter (lambda (local)
                               (and (memq local used)
                                    (not (or (memq local constant-params) (boxed-local? form local)))))
                             (delete-duplicates (append params (outer-locals body (cons name params))))))
         (held (let shrink ((complexes candidates))
                 (let ((misused (complex-misuses form name params complexes body)))
                   (if (null? misused)
                       complexes
                       (shrink (filter (lambda (local) (not (memq local misused))) complexes)))))))
    (if (any (lambda (param) (memq param held)) params) held '())))

;; /**
;;  * A call of JavaScript's arithmetic on two raw doubles, which the copy of a
;;  * loop on raw doubles takes as it takes the primitive's (`inlined-operator`
;;  * in emit.scm), but which calls no global.
;;  * @param {symbol} op - `+`, `-` or `*`.
;;  * @param {list} a - The first operand's IR node.
;;  * @param {list} b - The second's.
;;  * @returns {list} A `call` IR node.
;;  */
(define (raw-op op a b)
  (list 'call (list 'raw-op op) (list a b) #f #f))

;; /**
;;  * The parts of a node `complex-node?` accepts, as IR nodes of raw doubles.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The node.
;;  * @param {list} parts - Each local held so, and the locals of its parts.
;;  * @returns {list} Two values: the real part's node and the imaginary part's.
;;  */
(define (complex-parts form node parts)
  (case (car node)
    ((local)
     (let ((part (cdr (assq (cadr node) parts))))
       (values (list 'local (car part) #f #f) (list 'local (cdr part) #f #f))))
    (else
     (let*-values (((ar ai) (complex-parts form (car (caddr node)) parts))
                   ((br bi) (complex-parts form (cadr (caddr node)) parts)))
       (case (complex-operator form node)
         ((+) (values (raw-op '+ ar br) (raw-op '+ ai bi)))
         ((-) (values (raw-op '- ar br) (raw-op '- ai bi)))
         ;; (a+bi)(c+di) = (ac-bd) + (ad+bc)i, as `mulComplex` writes it.
         (else (values (raw-op '- (raw-op '* ar br) (raw-op '* ai bi))
                       (raw-op '+ (raw-op '* ar bi) (raw-op '* ai br)))))))))

;; /**
;;  * How many nodes an IR node of raw doubles has.
;;  * @param {list} node - The node.
;;  * @returns {integer}
;;  */
(define (parts-size node)
  (if (eq? (car node) 'call)
      (fold + 1 (map parts-size (caddr node)))
      1))

;; /**
;;  * A node rebuilt, with the source span of the one it replaces.
;;  * @param {list} old - The node replaced.
;;  * @param {list} new - Its replacement.
;;  * @returns {list} The replacement.
;;  */
(define (rebuilt old new)
  (let ((span (node-span old)))
    (if span (weak-table-set! node-spans new span))
    new))

;; /**
;;  * A part of a number, as a node of raw doubles, put where a call reading
;;  * that part was: in tail position if the call was, so that a loop that
;;  * ends with the part returns it.
;;  * @param {list} old - The call reading the part.
;;  * @param {list} part - The part's node (`complex-parts`).
;;  * @returns {list} The part's node, rebuilt.
;;  */
(define (part-in-place-of old part)
  (rebuilt old
           (if (eq? (car part) 'local)
               (list 'local (cadr part) (node-tail? old) (cadddr part))
               (cons* 'call (cadr part) (caddr part) (node-tail? old) (cddddr part)))))

;; /**
;;  * A local for a part of a number a local holds, named in the generated code
;;  * for it -- `z_re`, `z_im` -- as the expander would name it: its symbol has
;;  * a space, which no name the expander makes or the reader reads has, so it
;;  * is no other local.
;;  * @param {form} form - The emission.
;;  * @param {symbol} local - The local holding the number.
;;  * @param {string} part - "re" or "im".
;;  * @returns {symbol} The part's local.
;;  */
(define (part-local! form local part)
  (let* ((names (function-names (form-unit form) (form-ir form)))
         (symbol (string->symbol (string-append (symbol->string local) " " part))))
    (unless (weak-table-ref (local-names-by-local names) symbol)
      (let ((name (untaken-name names (string-append (local-name names local) "_" part))))
        (weak-table-set! (local-names-by-local names) symbol name)
        (weak-table-set! (local-names-taken names) (string->symbol name) #t)))
    symbol))

;; /**
;;  * A loop rewritten for its copy on raw doubles, each local in `complexes`
;;  * held as two: its parts (`part-local!`).
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} complexes - The locals held so (`complex-loop-locals`).
;;  * @param {list} body - The loop's body.
;;  * @returns {list} Four values: the loop's variables, each held so replaced
;;  *   by its parts; their first values' nodes, a part's its number's; the
;;  *   body; and each local held so with the locals of its parts -- or four
;;  *   #f where some expression's parts would pass `complex-parts-limit`.
;;  */
(define (split-complex-loop form name params entries complexes body)
  (let* ((parts (map (lambda (local) (cons local (cons (part-local! form local "re") (part-local! form local "im"))))
                     complexes))
         (too-large #f)
         ;; The parts of a number held so, checked for size.
         (split (lambda (node)
                  (let-values (((re im) (complex-parts form node parts)))
                    (if (> (+ (parts-size re) (parts-size im)) complex-parts-limit) (set! too-large #t))
                    (values re im))))
         (body
          (let walk ((node body))
            (case (car node)
              ((if) (rebuilt node (cons* 'if (walk (cadr node)) (walk (caddr node)) (walk (cadddr node))
                                         (cddddr node))))
              ((seq) (rebuilt node (cons* 'seq (map walk (cadr node)) (cddr node))))
              ((let) (rebuilt node (cons* 'let (cadr node) (walk (caddr node)) (walk (cadddr node))
                                          (cddddr node))))
              ((call)
               (let ((args (caddr node)))
                 (cond ((and (part-operator form node) (complex-node? form (car args) complexes))
                        (let-values (((re im) (split (car args))))
                          (part-in-place-of node (if (eq? (part-operator form node) 'real-part) re im))))
                       ((and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                        (rebuilt node
                                 (cons* 'call (cadr node)
                                        (append-map (lambda (param arg)
                                                      (if (memq param complexes)
                                                          (let-values (((re im) (split arg))) (list re im))
                                                          (list (walk arg))))
                                                    params args)
                                        (cdddr node))))
                       (else (rebuilt node (cons* 'call (cadr node) (map walk args) (cdddr node)))))))
              (else node)))))
    (if too-large
        (values #f #f #f #f)
        (values (append-map (lambda (param)
                              (let ((part (assq param parts)))
                                (if part (list (cadr part) (cddr part)) (list param))))
                            params)
                (append-map (lambda (param entry) (if (memq param complexes) (list entry entry) (list entry)))
                            params entries)
                body
                parts))))

;; /**
;;  * The indices of the globals a loop's body applies to read a part of a
;;  * number, which its copy with complex numbers held as their parts reads
;;  * as it does a local, and so needs intact as it does the arithmetic it does
;;  * on raw doubles (`operator-indices` in emit.scm): all but those nothing can
;;  * change (`unit-fixed`), which have no cell to test.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The indices, perhaps repeated.
;;  */
(define (part-operator-indices form node)
  (case (car node)
    ((if) (append-map (lambda (n) (part-operator-indices form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (part-operator-indices form n)) (cadr node)))
    ((let) (append (part-operator-indices form (caddr node)) (part-operator-indices form (cadddr node))))
    ((call)
     (append (append-map (lambda (n) (part-operator-indices form n)) (caddr node))
             (if (and (part-operator form node)
                      (not (memq (cadr (cadr node)) (unit-fixed (form-unit form)))))
                 (list (global-index (form-unit form) (cadr (cadr node))))
                 '())))
    (else '())))

;; /**
;;  * Emits the copy of a loop on raw doubles with its complex numbers held as
;;  * their parts (`emit-loop-copy!` in emit.scm), if it has any to hold so and
;;  * the copy's analysis holds every part raw.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @returns {boolean} Whether it emitted the copy.
;;  */
(define (emit-complex-loop-copy! form name params entries body)
  (let ((complexes (complex-loop-locals form name params entries body)))
    (and (pair? complexes)
         (let-values (((split-params split-entries split-body parts)
                       (split-complex-loop form name params entries complexes body)))
           (and split-params
                (let* ((part-locals (append-map (lambda (part) (list (cadr part) (cddr part))) parts))
                       ;; The parts of a number bound outside the loop are raw
                       ;; for as long as the copy runs, whatever the loop's
                       ;; variables need.
                       (outer (filter (lambda (local) (not (memq local split-params))) part-locals))
                       (doubles (double-fixed-point
                                 form split-params split-body
                                 (lset-union eq? (double-loop-variables form split-params split-entries split-body)
                                             outer))))
                  (and (every (lambda (local) (memq local doubles)) part-locals)
                       (let* ((smalls (small-loop-variables form split-params split-entries split-body doubles))
                              (reals (double-partners form split-params split-body doubles smalls)))
                         (emit-loop-copy! form name split-params doubles smalls reals split-body parts body '())
                         #t))))))))
