;; cp0.scm -- A procedure's core form simplified where its globals are known
;;
;; Before a procedure is lowered, each call of a library procedure that its
;; environment binds, for good, to the library's own (`usable-reference?` in
;; driver.scm) is rewritten as the library procedure's own code, written where
;; the call is, so that the lowering sees what the call does:
;;
;;   * `cadr` and each other composition of `car` and `cdr`
;;     (src/core/scheme/cxr.scm), as the composition: a call of a procedure
;;     becomes the calls of primitives it makes, which the emitter writes
;;     inline.
;;   * `map` and `for-each` of one list (src/core/scheme/list.scm), SRFI 1's
;;     `filter`, `filter-map`, `any`, `every` and `fold` of one list
;;     (src/extras/scheme/list_lib.scm), and SRFI 133's `vector-fold` of one
;;     vector (src/extras/scheme/vector_lib.scm), with a lambda written in
;;     place: as the library procedure's loop, with the lambda applied where
;;     the loop calls the procedure, which the lowering makes a `let`. No
;;     procedure is made for the lambda, and none is called for each element.
;;
;; A rewrite does what the library procedure does, in its order: the same
;; tests of the same values, `car` and `cdr` taken where it takes them, the
;; lambda applied where it applies its procedure, the same value at the end
;; and, for an argument it refuses, the same error, raised by the library
;; procedure itself, called with `car` standing for the lambda. Where the
;; procedure is called at two places, as `any` and `every` call it, the
;; second in tail position, the lambda is bound once, by a `let` around the
;; loop, and called at both, rather than its body written twice: a `let`, not
;; the loop's `letrec`, since a `letrec` binding is assigned after the
;; procedures are made and so is kept in a box, read at every call. The
;; library's test that its argument is a procedure is left out: a lambda
;; written in place is one, of the arity it is called with.
;;
;; Named after Chez Scheme's pass that simplifies so before its compiler's
;; others (Waddell and Dybvig, "Fast and Effective Procedure Inlining",
;; Static Analysis Symposium, 1997); this one rewrites only these library
;; procedures, and inlines nothing a program defines.

;; ---------------------------------------------------------------------------
;; The library procedures a rewrite takes a global for
;; ---------------------------------------------------------------------------

;; /**
;;  * A library procedure a global may hold: its name, the library that
;;  * defines it, as the library system keys it (`library-key-of` in ir.scm),
;;  * and the compiler's own import of it, which is what the global holds
;;  * where the libraries are compiled (`library-procedure?` in driver.scm).
;;  * @property {symbol} name - Its name in the library.
;;  * @property {string} key - The library's key, `srfi.1`.
;;  * @property {procedure} procedure - The compiler's import of it.
;;  */
(define-record-type known-procedure
  (make-known-procedure name key procedure)
  known-procedure?
  (name known-procedure-name)
  (key known-procedure-key)
  (procedure known-procedure-procedure))

;; /**
;;  * The compositions of `car` and `cdr` that (scheme core) defines, each as
;;  * the composition (src/core/scheme/cxr.scm).
;;  * @type {list} Known procedures.
;;  */
(define cxr-procedures
  (map (lambda (entry) (make-known-procedure (car entry) "scheme.core" (cdr entry)))
       (list (cons 'caar caar) (cons 'cadr cadr) (cons 'cdar cdar) (cons 'cddr cddr)
             (cons 'caaar caaar) (cons 'caadr caadr) (cons 'cadar cadar) (cons 'caddr caddr)
             (cons 'cdaar cdaar) (cons 'cdadr cdadr) (cons 'cddar cddar) (cons 'cdddr cdddr)
             (cons 'caaaar caaaar) (cons 'caaadr caaadr) (cons 'caadar caadar) (cons 'caaddr caaddr)
             (cons 'cadaar cadaar) (cons 'cadadr cadadr) (cons 'caddar caddar) (cons 'cadddr cadddr)
             (cons 'cdaaar cdaaar) (cons 'cdaadr cdaadr) (cons 'cdadar cdadar) (cons 'cdaddr cdaddr)
             (cons 'cddaar cddaar) (cons 'cddadr cddadr) (cons 'cdddar cdddar) (cons 'cddddr cddddr))))

;; /**
;;  * A library procedure rewritten, given a lambda written in place as its
;;  * first operand, as its loop.
;;  * @property {known-procedure} known - The procedure.
;;  * @property {integer} arity - How many parameters the lambda takes.
;;  * @property {integer} operands - How many operands follow the lambda.
;;  * @property {list} primitives - The primitives the loop calls, by name.
;;  * @property {procedure} loop - Makes the loop: given how to refer to a
;;  *   global (a name to a core form), the lambda's core form and the other
;;  *   operands' core forms, the core form that does what the call does.
;;  */
(define-record-type fusion
  (make-fusion known arity operands primitives loop)
  fusion?
  (known fusion-known)
  (arity fusion-arity)
  (operands fusion-operands)
  (primitives fusion-primitives)
  (loop fusion-loop))

;; ---------------------------------------------------------------------------
;; The loops
;; ---------------------------------------------------------------------------
;;
;; Each is the library procedure's code for one list or vector, as core
;; forms, with its locals named afresh (`fresh-local`), its globals named as
;; the call names the procedure (`refer`), and its procedure argument the
;; lambda. Its operands are bound first, in the order the call has them.
;; Each loop is a `letrec` of one lambda whose body is a single call of it,
;; any test before the first turn made outside: the shape the lowering
;; places inline in the procedure that enters it (`inline-loop?` in
;; ir.scm), rather than making it a closure at each call.

;; /**
;;  * A name for a local no other local has: the name, `_$` and a number from
;;  * the expander's own count, as the expander renames a local it binds
;;  * (`rename` in src/core/scheme/expander.scm).
;;  * @param {symbol} name - The name as written.
;;  * @returns {symbol}
;;  */
(define (fresh-local name)
  (string->symbol (string-append (symbol->string name) "_$" (number->string (%fresh-unique-id)))))

;; /**
;;  * `map` of one list (src/core/scheme/list.scm): the list tested to be a
;;  * pair or empty, else refused by `map` itself; the procedure applied to
;;  * each element from the first, the results gathered and reversed at the
;;  * end. An improper tail is refused by `cdr` where it is reached.
;;  */
(define (map-loop refer lam lst)
  (let ((list (fresh-local 'lst)) (loop (fresh-local 'loop)) (l (fresh-local 'l))
        (results (fresh-local 'results)))
    `(app (lambda (,list) #f "let"
            (if (app ,(refer 'pair?) ((var ,list)))
                (letrec (,loop)
                        ((lambda (,l ,results) #f "map"
                           (if (app ,(refer 'null?) ((var ,l)))
                               (app ,(refer 'reverse) ((var ,results)))
                               (app (var ,loop)
                                    ((app ,(refer 'cdr) ((var ,l)))
                                     (app ,(refer 'cons) ((app ,lam ((app ,(refer 'car) ((var ,l)))))
                                                          (var ,results))))))
                           (l results) #f))
                        (app (var ,loop) ((var ,list) (lit ())))
                        (loop))
                (if (app ,(refer 'null?) ((var ,list)))
                    (lit ())
                    (app ,(refer 'map) (,(refer 'car) (var ,list)))))
            (lst) #f)
          (,lst))))

;; /**
;;  * `for-each` of one list (src/core/scheme/list.scm): as `map-loop`, with
;;  * nothing gathered, its value at the end that of a one-armed `if`.
;;  */
(define (for-each-loop refer lam lst)
  (let ((list (fresh-local 'lst)) (loop (fresh-local 'loop)) (l (fresh-local 'l)))
    `(app (lambda (,list) #f "let"
            (if (app ,(refer 'pair?) ((var ,list)))
                (letrec (,loop)
                        ((lambda (,l) #f "for-each"
                           (if (app ,(refer 'null?) ((var ,l)))
                               (lit ,js-undefined)
                               (seq ((app ,lam ((app ,(refer 'car) ((var ,l)))))
                                     (app (var ,loop) ((app ,(refer 'cdr) ((var ,l))))))))
                           (l) #f))
                        (app (var ,loop) ((var ,list)))
                        (loop))
                (if (app ,(refer 'null?) ((var ,list)))
                    (lit ,js-undefined)
                    (app ,(refer 'for-each) (,(refer 'car) (var ,list)))))
            (lst) #f)
          (,lst))))

;; /**
;;  * SRFI 1's `filter` (src/extras/scheme/list_lib.scm): each element of
;;  * the pairs from the first that satisfies the predicate kept, taken by
;;  * `car` again to be kept; whatever ends the pairs ends the list.
;;  */
(define (filter-loop refer lam lst)
  (let ((loop (fresh-local 'loop)) (l (fresh-local 'l)) (acc (fresh-local 'acc)))
    `(letrec (,loop)
             ((lambda (,l ,acc) #f "filter"
                (if (app ,(refer 'pair?) ((var ,l)))
                    (if (app ,lam ((app ,(refer 'car) ((var ,l)))))
                        (app (var ,loop) ((app ,(refer 'cdr) ((var ,l)))
                                          (app ,(refer 'cons) ((app ,(refer 'car) ((var ,l))) (var ,acc)))))
                        (app (var ,loop) ((app ,(refer 'cdr) ((var ,l))) (var ,acc))))
                    (app ,(refer 'reverse) ((var ,acc))))
                (l acc) #f))
             (app (var ,loop) (,lst (lit ())))
             (loop))))

;; /**
;;  * SRFI 1's `filter-map` of one list (src/extras/scheme/list_lib.scm),
;;  * which applies the procedure to each element of the pairs from the first,
;;  * in order, and keeps the true results: done in one pass, each result
;;  * kept or not as it is made, rather than all gathered and then filtered.
;;  * The procedure is applied to the same elements in the same order, and the
;;  * list made is the one the two passes make.
;;  */
(define (filter-map-loop refer lam lst)
  (let ((loop (fresh-local 'loop)) (l (fresh-local 'l)) (acc (fresh-local 'acc))
        (y (fresh-local 'y)))
    `(letrec (,loop)
             ((lambda (,l ,acc) #f "filter-map"
                (if (app ,(refer 'pair?) ((var ,l)))
                    (app (lambda (,y) #f "let"
                           (app (var ,loop) ((app ,(refer 'cdr) ((var ,l)))
                                             (if (var ,y)
                                                 (app ,(refer 'cons) ((var ,y) (var ,acc)))
                                                 (var ,acc))))
                           (y) #f)
                         ((app ,lam ((app ,(refer 'car) ((var ,l)))))))
                    (app ,(refer 'reverse) ((var ,acc))))
                (l acc) #f))
             (app (var ,loop) (,lst (lit ())))
             (loop))))

;; /**
;;  * SRFI 1's `any` and `every` of one list (src/extras/scheme/list_lib.scm):
;;  * nothing applied to a list that is not a pair, whose answer is `none`;
;;  * else, for each pair whose `cdr` is a pair, the predicate applied to its
;;  * `car` and the answer settled if that is `settled?`, and for the last
;;  * pair, the answer the predicate's, applied in tail position.
;;  * @param {boolean} any? - Whether it is `any`, settled by a true value, or
;;  *   `every`, by #f.
;;  */
(define (any-or-every-loop any? refer lam lst)
  (let ((list (fresh-local 'lst)) (pred (fresh-local 'pred)) (loop (fresh-local 'loop))
        (l (fresh-local 'l)) (v (fresh-local 'v)))
    (let ((first `(app (var ,pred) ((app ,(refer 'car) ((var ,l))))))
          (rest `(app (var ,loop) ((app ,(refer 'cdr) ((var ,l)))))))
      `(app (lambda (,pred ,list) #f "let"
              (if (app ,(refer 'pair?) ((var ,list)))
                  (letrec (,loop)
                          ((lambda (,l) #f ,(if any? "any" "every")
                             (if (app ,(refer 'pair?) ((app ,(refer 'cdr) ((var ,l)))))
                                 ,(if any?
                                      `(app (lambda (,v) #f "let" (if (var ,v) (var ,v) ,rest) (v) #f) (,first))
                                      `(if ,first ,rest (lit #f)))
                                 (app (var ,pred) ((app ,(refer 'car) ((var ,l))))))
                             (l) #f))
                          (app (var ,loop) ((var ,list)))
                          (loop))
                  (lit ,(not any?)))
              (pred lst) #f)
            (,lam ,lst)))))

;; /**
;;  * SRFI 1's `fold` of one list (src/extras/scheme/list_lib.scm): the
;;  * procedure applied to each element of the pairs from the first and the
;;  * value so far, from the initial one.
;;  */
(define (fold-loop refer lam knil lst)
  (let ((init (fresh-local 'knil)) (list (fresh-local 'lst)) (loop (fresh-local 'loop))
        (l (fresh-local 'l)) (acc (fresh-local 'acc)))
    `(app (lambda (,init ,list) #f "let"
            (letrec (,loop)
                    ((lambda (,l ,acc) #f "fold"
                       (if (app ,(refer 'pair?) ((var ,l)))
                           (app (var ,loop) ((app ,(refer 'cdr) ((var ,l)))
                                             (app ,lam ((app ,(refer 'car) ((var ,l))) (var ,acc)))))
                           (var ,acc))
                       (l acc) #f))
                    (app (var ,loop) ((var ,list) (var ,init)))
                    (loop))
            (knil lst) #f)
          (,knil ,lst))))

;; /**
;;  * SRFI 133's `vector-fold` of one vector (src/extras/scheme/vector_lib.scm):
;;  * the vector tested, else refused by `vector-fold` itself; the procedure
;;  * applied to the state so far, from the initial one, and each element from
;;  * the first.
;;  */
(define (vector-fold-loop refer lam knil vec)
  (let ((init (fresh-local 'knil)) (vector (fresh-local 'vec)) (len (fresh-local 'len))
        (loop (fresh-local 'loop)) (i (fresh-local 'i)) (state (fresh-local 'state)))
    `(app (lambda (,init ,vector) #f "let"
            (if (app ,(refer 'vector?) ((var ,vector)))
                (app (lambda (,len) #f "let"
                       (letrec (,loop)
                               ((lambda (,i ,state) #f "vector-fold"
                                  (if (app ,(refer '=) ((var ,i) (var ,len)))
                                      (var ,state)
                                      (app (var ,loop)
                                           ((app ,(refer '+) ((var ,i) (lit 1)))
                                            (app ,lam ((var ,state) (app ,(refer 'vector-ref) ((var ,vector) (var ,i))))))))
                                  (i state) #f))
                               (app (var ,loop) ((lit 0) (var ,init)))
                               (loop))
                       (len) #f)
                     ((app ,(refer 'vector-length) ((var ,vector)))))
                (app ,(refer 'vector-fold) (,(refer 'car) (var ,init) (var ,vector))))
            (knil vec) #f)
          (,knil ,vec))))

;; /**
;;  * The library procedures rewritten as their loops.
;;  * @type {list} Fusions.
;;  */
(define fusions
  (list (make-fusion (make-known-procedure 'map "scheme.core" map) 1 1
                     '(pair? null? reverse cdr cons car) map-loop)
        (make-fusion (make-known-procedure 'for-each "scheme.core" for-each) 1 1
                     '(pair? null? car cdr) for-each-loop)
        (make-fusion (make-known-procedure 'filter "srfi.1" filter) 1 1
                     '(pair? car cdr cons reverse) filter-loop)
        (make-fusion (make-known-procedure 'filter-map "srfi.1" filter-map) 1 1
                     '(pair? cdr cons car reverse) filter-map-loop)
        (make-fusion (make-known-procedure 'any "srfi.1" any) 1 1
                     '(car pair? cdr) (cut any-or-every-loop #t <...>))
        (make-fusion (make-known-procedure 'every "srfi.1" every) 1 1
                     '(car pair? cdr) (cut any-or-every-loop #f <...>))
        (make-fusion (make-known-procedure 'fold "srfi.1" fold) 2 2
                     '(pair? cdr car) fold-loop)
        (make-fusion (make-known-procedure 'vector-fold "srfi.133" vector-fold) 2 2
                     '(vector? = + vector-ref vector-length car) vector-fold-loop)))

;; ---------------------------------------------------------------------------
;; The rewriting
;; ---------------------------------------------------------------------------

;; /**
;;  * A form made from another with the other's span, if it has one
;;  * (`core-span` in ir.scm), and, made from a lambda, noted as made from it
;;  * (`rewritten-lambdas` in ir.scm).
;;  * @param {list} original - The form it was made from.
;;  * @param {list} form - The form made.
;;  * @returns {list} The form made.
;;  */
(define (made-from original form)
  (let ((span (core-span original)))
    (when span (js-set! form "source" span))
    (when (and (eq? (ast-tag original) 'lambda) (eq? (ast-tag form) 'lambda))
      (weak-table-set! rewritten-lambdas form (original-core original)))
    form))

;; /**
;;  * Whether a reference to a global may name, where it is, a local instead:
;;  * a `var` whose name a body around it defines, which the expander leaves
;;  * as written (`defined-names` in ir.scm). A local it binds otherwise has a
;;  * name of its own, and `library-var` names a library's binding.
;;  * @param {list} ref - A `var` or `library-var` form.
;;  * @param {list} shadowed - The names defined by the bodies around it.
;;  * @returns {boolean}
;;  */
(define (shadowed-reference? ref shadowed)
  (and (eq? (ast-tag ref) 'var) (memq (ast-1 ref) shadowed) #t))

;; /**
;;  * How a rewrite of a call refers to a global: as the call refers to the
;;  * procedure it calls, by name where it is, or as the same library's
;;  * binding.
;;  * @param {list} operator - The call's operator, a `var` or `library-var`.
;;  * @returns {procedure} A name to a core form.
;;  */
(define (referrer operator)
  (if (eq? (ast-tag operator) 'var)
      (lambda (name) (list 'var name))
      (lambda (name) (list 'library-var name (ast-2 operator)))))

;; /**
;;  * The references a rewrite of a call takes for the procedures they name,
;;  * if each may be: its operator for the known procedure, and each primitive
;;  * the rewrite calls for the primitive, none naming a local and each so
;;  * where the procedure runs (`usable?`).
;;  * @param {list} operator - The call's operator.
;;  * @param {known-procedure} known - What the operator must hold.
;;  * @param {list} primitives - The primitives the rewrite calls, by name.
;;  * @param {list} shadowed - The names defined by the bodies around it.
;;  * @param {procedure} usable? - Given a reference and what it must hold,
;;  *   the known procedure or `primitive`, whether it holds it for good.
;;  * @returns {list|boolean} The references, or #f.
;;  */
(define (taken-references operator known primitives shadowed usable?)
  (let ((refs (cons operator (map (referrer operator) primitives))))
    (and (not (any (cut shadowed-reference? <> shadowed) refs))
         (usable? operator known)
         (every (cut usable? <> 'primitive) (cdr refs))
         refs)))

;; /**
;;  * A composition of `car` and `cdr` of an operand: `cadr` is the `car` of
;;  * the `cdr`, the letters applied from the right.
;;  * @param {symbol} name - The composition's name.
;;  * @param {procedure} refer - How to refer to `car` and `cdr`.
;;  * @param {list} operand - The operand's core form.
;;  * @returns {list} A core form.
;;  */
(define (composition name refer operand)
  (let* ((text (symbol->string name))
         (letters (string->list text 1 (- (string-length text) 1))))
    (fold-right (lambda (letter form)
                  (list 'app (refer (if (char=? letter #\a) 'car 'cdr)) (list form)))
                operand
                letters)))

;; /**
;;  * Whether a core form is a lambda written in place of a number of
;;  * required parameters, and no rest parameter.
;;  * @param {list} form - The core form.
;;  * @param {integer} arity - The number.
;;  * @returns {boolean}
;;  */
(define (lambda-of-arity? form arity)
  (and (eq? (ast-tag form) 'lambda)
       (not (ast-2 form))
       (= (length (ast-1 form)) arity)))

;; /**
;;  * The procedures this file rewrites calls of, by name: each name with the
;;  * composition of `car` and `cdr` it is (a known procedure) or its fusion.
;;  * Looked up at every call, so by `assq`.
;;  */
(define rewritable
  (append (map (lambda (known) (cons (known-procedure-name known) known)) cxr-procedures)
          (map (lambda (fusion) (cons (known-procedure-name (fusion-known fusion)) fusion)) fusions)))

;; /**
;;  * A call rewritten, its operator and operands simplified already, if its
;;  * operator names a procedure this file rewrites (`rewritable`) and every
;;  * reference the rewrite would take may be taken, and the references it
;;  * took.
;;  * @param {list} call - The `app` form.
;;  * @param {known-procedure|fusion} rewrite - What its operator's name is
;;  *   in `rewritable`.
;;  * @param {list} shadowed - The names defined by the bodies around it.
;;  * @param {procedure} usable? - As for `taken-references`.
;;  * @returns {values} The rewritten form and the references, or #f and ().
;;  */
(define (rewritten-call call rewrite shadowed usable?)
  (let ((operator (ast-1 call))
        (operands (ast-2 call)))
    (define (rewrite-cxr known)
      (let ((taken (and (= (length operands) 1)
                        (taken-references operator known '(car cdr) shadowed usable?))))
        (if taken
            (values (composition (known-procedure-name known) (referrer operator) (car operands)) taken)
            (values #f '()))))
    (define (fuse fusion)
      (let ((taken (and (= (length operands) (+ 1 (fusion-operands fusion)))
                        (lambda-of-arity? (car operands) (fusion-arity fusion))
                        (taken-references operator (fusion-known fusion) (fusion-primitives fusion)
                                          shadowed usable?))))
        (if taken
            (values (apply (fusion-loop fusion) (referrer operator) operands) taken)
            (values #f '()))))
    (if (fusion? rewrite) (fuse rewrite) (rewrite-cxr rewrite))))

;; /**
;;  * Core forms simplified (`simplified`), from the first, and the
;;  * references taken so far with theirs: the list itself, if none of them
;;  * changed.
;;  * @param {list} forms - The core forms.
;;  * @param {list} shadowed - The names defined by the bodies around them.
;;  * @param {procedure} usable? - As for `taken-references`.
;;  * @param {list} taken - The references taken so far.
;;  * @returns {values} The forms, and the references.
;;  */
(define (simplified-each forms shadowed usable? taken)
  (if (null? forms)
      (values forms taken)
      (let*-values (((first taken) (simplified (car forms) shadowed usable? taken))
                    ((rest taken) (simplified-each (cdr forms) shadowed usable? taken)))
        (values (if (and (eq? first (car forms)) (eq? rest (cdr forms))) forms (cons first rest))
                taken))))

;; /**
;;  * A body simplified, with the names it defines shadowing globals of
;;  * theirs throughout it.
;;  * @param {list} body - The body's core form.
;;  * @param {list} shadowed - The names defined by the bodies around it.
;;  * @param {procedure} usable? - As for `taken-references`.
;;  * @param {list} taken - The references taken so far.
;;  * @returns {values} The body, and the references.
;;  */
(define (simplified-body body shadowed usable? taken)
  (simplified body (append (defined-names (body-forms body)) shadowed) usable? taken))

;; /**
;;  * A core form simplified, and the references taken so far with those its
;;  * rewrites took: the form itself, if nothing in it was rewritten, else
;;  * one made from it (`made-from`) with its parts simplified.
;;  * @param {list} form - The core form.
;;  * @param {list} shadowed - The names defined by the bodies around it.
;;  * @param {procedure} usable? - As for `taken-references`.
;;  * @param {list} taken - The references taken so far.
;;  * @returns {values} The form, and the references.
;;  */
(define (simplified form shadowed usable? taken)
  ;; The form, or one made by `make` of its part simplified, `new`, if that
  ;; is not the part `old` it had.
  (define (rebuilt old new taken make)
    (values (if (eq? new old) form (made-from form (make new))) taken))
  (case (ast-tag form)
    ((if)
     (let-values (((parts taken) (simplified-each (cdr form) shadowed usable? taken)))
       (rebuilt (cdr form) parts taken (cut cons 'if <>))))
    ((seq)
     (let-values (((forms taken) (simplified-each (ast-1 form) shadowed usable? taken)))
       (rebuilt (ast-1 form) forms taken (cut list 'seq <>))))
    ((set define)
     (let-values (((value taken) (simplified (ast-2 form) shadowed usable? taken)))
       (rebuilt (ast-2 form) value taken (cut list (ast-tag form) (ast-1 form) <>))))
    ((library-set)
     (let-values (((value taken) (simplified (ast-3 form) shadowed usable? taken)))
       (rebuilt (ast-3 form) value taken (cut list 'library-set (ast-1 form) (ast-2 form) <>))))
    ;; (lambda params rest name body original-params original-rest)
    ((lambda)
     (let-values (((body taken) (simplified-body (ast-4 form) shadowed usable? taken)))
       (rebuilt (ast-4 form) body taken
                (lambda (body)
                  (cons* 'lambda (ast-1 form) (ast-2 form) (ast-3 form) body (list-tail form 5))))))
    ;; (letrec names inits body original-names)
    ((letrec)
     (let*-values (((inits taken) (simplified-each (ast-2 form) shadowed usable? taken))
                   ((body taken) (simplified-body (ast-3 form) shadowed usable? taken)))
       (values (if (and (eq? inits (ast-2 form)) (eq? body (ast-3 form)))
                   form
                   (made-from form (cons* 'letrec (ast-1 form) inits body (list-tail form 4))))
               taken)))
    ((app)
     (let*-values (((operator taken) (simplified (ast-1 form) shadowed usable? taken))
                   ((operands taken) (simplified-each (ast-2 form) shadowed usable? taken)))
       (let ((call (if (and (eq? operator (ast-1 form)) (eq? operands (ast-2 form)))
                       form
                       (made-from form (list 'app operator operands))))
             (rewrite (and (memq (ast-tag operator) '(var library-var))
                           (assq (ast-1 operator) rewritable))))
         (if rewrite
             (let-values (((rewritten rewrite-taken) (rewritten-call call (cdr rewrite) shadowed usable?)))
               (if rewritten
                   (values (made-from form rewritten) (append rewrite-taken taken))
                   (values call taken)))
             (values call taken)))))
    (else (values form taken))))

;; /**
;;  * A procedure's core form with each call this file rewrites rewritten, and
;;  * the references to globals the rewrites took for the procedures they
;;  * name, which must go on holding them: the operator of each call
;;  * rewritten, for its library procedure, and each primitive the rewrite
;;  * calls instead.
;;  * @param {list} node - A lambda's core form.
;;  * @param {procedure} usable? - Given a reference, a `var` or
;;  *   `library-var` form, and what it must hold, a known procedure or
;;  *   `primitive`, whether it holds it for good where the procedure runs.
;;  * @returns {values} The core form, and the references, each a `var` or
;;  *   `library-var` form, in no order and perhaps more than once.
;;  */
(define (simplify-core node usable?)
  (simplified node '() usable? '()))
