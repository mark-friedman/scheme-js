;;; hoot.scm -- what symbolic-rewriter.scm needs that R7RS-small lacks, for
;;; Hoot, which has no SRFI 2 or 26: its syntax-case, from its own libraries,
;;; since its (scheme base) has none, and (scheme cxr), since a transformer sees
;;; only the program's imports.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

(import (only (hoot syntax) syntax-case syntax) (only (hoot syntax-objects) datum->syntax syntax->datum)
        (scheme cxr))

;; and-let*:
;; Scheme-JS's, from src/extras/scheme/and_let.scm.

;; /**
;;  * Sequentially binds and guards a chain of clauses, short-circuiting to #f
;;  * as soon as any clause evaluates to #f. Without a body, returns the value
;;  * of the final claw (or #t when the claw list is empty).
;;  *
;;  * @syntax (and-let* (claw ...) body ...)
;;  * @returns {*} The last body expression's value, the last claw's value, or #f.
;;  */
(define-syntax and-let*
  (syntax-rules ()
    ((and-let* ())
     #t)
    ((and-let* () body1 body2 ...)
     (let () body1 body2 ...))
    ((and-let* ((var expr)))
     (let ((var expr)) var))
    ((and-let* ((expr)))
     expr)
    ((and-let* (var))
     var)
    ((and-let* ((var expr) claw ...) body ...)
     (let ((var expr))
       (if var
           (and-let* (claw ...) body ...)
           #f)))
    ((and-let* ((expr) claw ...) body ...)
     (if expr
         (and-let* (claw ...) body ...)
         #f))
    ((and-let* (var claw ...) body ...)
     (if var
         (and-let* (claw ...) body ...)
         #f))))

;; %srfi-26-cut cut:
;; Scheme-JS's, from src/extras/scheme/cut.scm.

;; /**
;;  * Rewrites `cut` slot-or-expr operands from left to right into parameter names
;;  * and call positions, re-evaluating non-slot expressions on each call.
;;  */
(define-syntax %srfi-26-cut
  (syntax-rules (<> <...>)
    ((%srfi-26-cut () ())
     (syntax-error "cut: empty cut expression"))
    ((%srfi-26-cut (slot-name ...) (proc arg ...))
     (lambda (slot-name ...) (proc arg ...)))
    ((%srfi-26-cut () () <...>)
     (syntax-error "cut: <...> requires a procedure expression"))
    ((%srfi-26-cut (slot-name ...) (proc arg ...) <...>)
     (lambda (slot-name ... . rest) (apply proc arg ... rest)))
    ((%srfi-26-cut (slot-name ...) (arg ...) <...> more . rest)
     (syntax-error "cut: <...> may only appear as the last argument"))
    ((%srfi-26-cut (slot-name ...) (arg ...) <> . rest)
     (%srfi-26-cut (slot-name ... x) (arg ... x) . rest))
    ((%srfi-26-cut (slot-name ...) (arg ...) expr . rest)
     (%srfi-26-cut (slot-name ...) (arg ... expr) . rest))))

;; /**
;;  * Creates a procedure specialized with fixed arguments and `<>` / `<...>` slots.
;;  * Non-slot expressions are evaluated each time the resulting procedure runs.
;;  *
;;  * @syntax (cut slot-or-expr ...)
;;  * @returns {procedure}
;;  */
(define-syntax cut
  (syntax-rules ()
    ((cut . slots-or-exprs)
     (%srfi-26-cut () () . slots-or-exprs))))

;; %match-cata-map, which a match with a catamorphism under an ellipsis calls:
;; Scheme-JS's, from src/extras/scheme/match.scm.

;; /**
;;  * Applies `proc` to each element at nesting depth `depth` (>= 1) within
;;  * nested proper list `data`, transposing `arity` return values into `arity`
;;  * parallel lists (nested `depth` levels deep) returned via `values`.
;;  *
;;  * Used by expanded `match` clauses for catamorphisms appearing inside one or
;;  * more ellipsis (`...`) levels.
;;  *
;;  * @param {procedure} proc - Catamorphism procedure returning `arity` values.
;;  * @param {*} data - Nested list of depth `depth`.
;;  * @param {integer} depth - Number of enclosing ellipsis levels (>= 1).
;;  * @param {integer} arity - Expected number of return values per element.
;;  * @returns {values} `arity` transposed nested lists.
;;  */
(define (%match-cata-map proc data depth arity)
  (define (empty-columns)
    (let loop ((n arity) (acc '()))
      (if (= n 0)
          acc
          (loop (- n 1) (cons '() acc)))))
  (define (prepend-columns vals cols)
    (if (null? vals)
        '()
        (cons (cons (car vals) (car cols))
              (prepend-columns (cdr vals) (cdr cols)))))
  (let walk ((xs data) (d depth))
    (if (null? xs)
        (apply values (empty-columns))
        (let loop ((rest xs) (cols (empty-columns)))
          (if (null? rest)
              (apply values (map reverse cols))
              (call-with-values
                (lambda ()
                  (if (= d 1)
                      (proc (car rest))
                      (walk (car rest) (- d 1))))
                (lambda vals
                  (unless (= (length vals) arity)
                    (error "match: catamorphism returned wrong number of values"
                           arity (length vals)))
                  (loop (cdr rest) (prepend-columns vals cols)))))))))

;; match:
;; Scheme-JS's, from src/extras/scheme/match.scm, which expands a use with a
;; procedure, expand-match, that Scheme-JS calls from an explicit-renaming
;; macro. Here the procedure is called from a syntax-case macro, given the use as a datum and answering one, with its names
;; left as they are rather than renamed: the program binds none of those the
;; expansion uses, and its temporaries are numbered. Every Scheme so runs the
;; same expansion of each match as Scheme-JS.
(define-syntax match
  (let ()
    (define (syntax-object? x) #f)
    ;; /**
    ;;  * Expands `(match expr clause ...)` into hygienic nested conditional tests,
    ;;  * binding plain pattern variables before evaluating guards and invoking
    ;;  * catamorphisms only after structural checks and guards succeed.
    ;;  */
    (define (expand-match form rename compare)
      (define kw-unquote (rename 'unquote))
      (define kw-unquote-splicing (rename 'unquote-splicing))
      (define kw-ellipsis (rename '...))
      (define kw-wild (rename '_))
      (define kw-guard (rename 'guard))
      (define kw-arrow (rename '->))
      (define kw-let (rename 'let))
      (define kw-let* (rename 'let*))
      (define kw-lambda (rename 'lambda))
      (define kw-if (rename 'if))
      (define kw-and (rename 'and))
      (define kw-begin (rename 'begin))
      (define kw-pair? (rename 'pair?))
      (define kw-car (rename 'car))
      (define kw-cdr (rename 'cdr))
      (define kw-null? (rename 'null?))
      (define kw-eq? (rename 'eq?))
      (define kw-eqv? (rename 'eqv?))
      (define kw-equal? (rename 'equal?))
      (define kw-vector? (rename 'vector?))
      (define kw-vector-length (rename 'vector-length))
      (define kw-vector-ref (rename 'vector-ref))
      (define kw-vector->list (rename 'vector->list))
      (define kw-list? (rename 'list?))
      (define kw-length (rename 'length))
      (define kw-reverse (rename 'reverse))
      (define kw-cons (rename 'cons))
      (define kw-apply (rename 'apply))
      (define kw-call-with-values (rename 'call-with-values))
      (define kw-error (rename 'error))
      (define kw-quote (rename 'quote))
      (define kw-- (rename '-))
      (define kw->= (rename '>=))
      (define kw-> (rename '>))
      (define kw-= (rename '=))
      (define fn-cata-map (rename '%match-cata-map))

      (define temp-counter 0)
      (define (fresh-temp prefix)
        (let ((id (rename (string->symbol
                           (string-append prefix "_" (number->string temp-counter))))))
          (set! temp-counter (+ temp-counter 1))
          id))

      (define (kw=? x target)
        (and (or (symbol? x) (syntax-object? x))
             (compare x target)))

      (define (wild? x)
        (kw=? x kw-wild))

      (define (split-arrow items)
        (let loop ((xs items) (before '()))
          (cond ((null? xs) #f)
                ((kw=? (car xs) kw-arrow)
                 (list (reverse before) (cdr xs)))
                (else (loop (cdr xs) (cons (car xs) before))))))

      (define (proper-list-of-vars? xs)
        (cond ((null? xs) #t)
              ((pair? xs)
               (and (or (symbol? (car xs)) (syntax-object? (car xs)))
                    (proper-list-of-vars? (cdr xs))))
              (else #f)))

      ;; A cata record is `(list op-expr-or-#f out-vars temp-var depth)`.
      (define (make-cata op-expr out-vars temp-var depth)
        (list op-expr out-vars temp-var depth))
      (define (cata-op c) (car c))
      (define (cata-vars c) (cadr c))
      (define (cata-temp c) (caddr c))
      (define (cata-depth c) (cadddr c))

      ;; Validates and registers every user-visible pattern variable in a clause so
      ;; non-linear duplicate variables are caught at macro-expansion time.
      (define (check-unique-var! v seen)
        (unless (wild? v)
          (when (memq v seen)
            (error "match: duplicate pattern variable" v))))

      (define (register-vars vs seen)
        (let loop ((xs vs) (s seen))
          (if (null? xs)
              s
              (let ((v (car xs)))
                (check-unique-var! v s)
                (loop (cdr xs) (if (wild? v) s (cons v s)))))))

      ;; Parses `pat` at ellipsis depth `depth`, returning:
      ;;   `(values node bound-vars catas seen uses-implicit?)`
      ;; where `bound-vars` are identifiers bound structurally (`temp` vars for
      ;; catas + user pattern variables from `,x`), used by ellipsis loop accumulators.
      (define (parse-pattern pat depth seen)
        (cond
          ((null? pat)
           (values (list 'null) '() '() seen #f))
          ((and (pair? pat) (kw=? (car pat) kw-unquote))
           (unless (and (pair? (cdr pat)) (null? (cddr pat)))
             (error "match: malformed unquote pattern" pat))
           (let ((inner (cadr pat)))
             (cond
               ((or (symbol? inner) (syntax-object? inner))
                (if (wild? inner)
                    (values (list 'wild) '() '() seen #f)
                    (let ((seen2 (register-vars (list inner) seen)))
                      (values (list 'var inner) (list inner) '() seen2 #f))))
               ((pair? inner)
                (let ((arrow-parts (split-arrow inner)))
                  (cond
                    (arrow-parts
                     (let ((ops (car arrow-parts))
                           (vars (cadr arrow-parts)))
                       (unless (and (pair? ops) (null? (cdr ops)))
                         (error "match: explicit catamorphism requires one operator expression before ->" pat))
                       (unless (proper-list-of-vars? vars)
                         (error "match: catamorphism targets must be identifiers" pat))
                       (let* ((tmp (fresh-temp "cata"))
                              (seen2 (register-vars vars seen))
                              (cata (make-cata (car ops) vars tmp depth)))
                         (values (list 'var tmp) (list tmp) (list cata) seen2 #f))))
                    ((proper-list-of-vars? inner)
                     (let* ((tmp (fresh-temp "cata"))
                            (seen2 (register-vars inner seen))
                            (cata (make-cata #f inner tmp depth)))
                       (values (list 'var tmp) (list tmp) (list cata) seen2 #t)))
                    (else
                     (error "match: malformed catamorphism pattern" pat)))))
               (else
                (error "match: invalid unquote pattern" pat)))))
          ((and (pair? pat) (kw=? (car pat) kw-unquote-splicing))
           (error "match: unquote-splicing is not a valid pattern form" pat))
          ((pair? pat)
           (if (and (pair? (cdr pat)) (kw=? (cadr pat) kw-ellipsis))
               (parse-ellipsis-list (car pat) (cddr pat) depth seen pat)
               (call-with-values
                 (lambda () (parse-pattern (car pat) depth seen))
                 (lambda (head-node head-vars head-catas seen1 imp1?)
                   (call-with-values
                     (lambda () (parse-pattern (cdr pat) depth seen1))
                     (lambda (tail-node tail-vars tail-catas seen2 imp2?)
                       (values (list 'pair head-node tail-node)
                               (append head-vars tail-vars)
                               (append head-catas tail-catas)
                               seen2
                               (or imp1? imp2?))))))))
          ((vector? pat)
           (let ((elems (vector->list pat)))
             (if (contains-ellipsis? elems)
                 (call-with-values
                   (lambda () (parse-list-pattern elems depth seen pat))
                   (lambda (list-node vars catas seen2 imp?)
                     (values (list 'vector-list list-node) vars catas seen2 imp?)))
                 (let loop ((xs elems) (nodes '()) (vars '()) (catas '()) (s seen) (imp? #f))
                   (if (null? xs)
                       (values (list 'vector-fixed (reverse nodes))
                               vars catas s imp?)
                       (call-with-values
                         (lambda () (parse-pattern (car xs) depth s))
                         (lambda (n v c s2 i2?)
                           (loop (cdr xs)
                                 (cons n nodes)
                                 (append vars v)
                                 (append catas c)
                                 s2
                                 (or imp? i2?)))))))))
          ((symbol? pat)
           (values (list 'const kw-eq? pat) '() '() seen #f))
          ((syntax-object? pat)
           (values (list 'const kw-eq? (syntax->datum pat)) '() '() seen #f))
          ((boolean? pat)
           (values (list 'const kw-eq? pat) '() '() seen #f))
          ((or (number? pat) (char? pat))
           (values (list 'const kw-eqv? pat) '() '() seen #f))
          ((or (string? pat) (bytevector? pat))
           (values (list 'const kw-equal? pat) '() '() seen #f))
          (else
           (error "match: unsupported literal in pattern" pat))))

      (define (contains-ellipsis? elems)
        (cond ((null? elems) #f)
              ((kw=? (car elems) kw-ellipsis) #t)
              (else (contains-ellipsis? (cdr elems)))))

      (define (parse-list-pattern elems depth seen whole-pat)
        (if (and (pair? elems) (pair? (cdr elems)) (kw=? (cadr elems) kw-ellipsis))
            (parse-ellipsis-list (car elems) (cddr elems) depth seen whole-pat)
            (parse-pattern elems depth seen)))

      (define (parse-ellipsis-list head tail depth seen whole-pat)
        (when (kw=? head kw-ellipsis)
          (error "match: misplaced ellipsis in pattern" whole-pat))
        (unless (list? tail)
          (error "match: ellipsis tail must be a proper list" whole-pat))
        (call-with-values
          (lambda () (parse-pattern head (+ depth 1) seen))
          (lambda (head-node head-vars head-catas seen1 imp1?)
            (let loop ((xs tail) (nodes '()) (vars head-vars) (catas head-catas) (s seen1) (imp? imp1?))
              (cond ((null? xs)
                     (values (list 'ellipsis head-node head-vars (reverse nodes))
                             vars catas s imp?))
                    ((kw=? (car xs) kw-ellipsis)
                     (error "match: multiple ellipses at the same nesting level" whole-pat))
                    (else
                     (call-with-values
                       (lambda () (parse-pattern (car xs) depth s))
                       (lambda (n v c s2 i2?)
                         (loop (cdr xs)
                               (cons n nodes)
                               (append vars v)
                               (append catas c)
                               s2
                               (or imp? i2?))))))))))

      ;; Emits code matching `target-expr` against parsed `node`, invoking
      ;; `(on-fail)` on mismatch and passing control to `(on-ok)` once matched.
      (define (compile-node node target-expr on-fail on-ok)
        (let ((kind (car node)))
          (cond
            ((eq? kind 'wild) (on-ok))
            ((eq? kind 'var)
             (list kw-let (list (list (cadr node) target-expr)) (on-ok)))
            ((eq? kind 'null)
             (list kw-if (list kw-null? target-expr) (on-ok) (on-fail)))
            ((eq? kind 'const)
             (let ((pred (cadr node))
                   (datum (caddr node)))
               (list kw-if (list pred target-expr (list kw-quote datum)) (on-ok) (on-fail))))
            ((eq? kind 'pair)
             (let ((head-node (cadr node))
                   (tail-node (caddr node))
                   (p (fresh-temp "p")))
               (list kw-let (list (list p target-expr))
                     (list kw-if (list kw-pair? p)
                           (compile-node head-node (list kw-car p) on-fail
                                         (lambda ()
                                           (compile-node tail-node (list kw-cdr p) on-fail on-ok)))
                           (on-fail)))))
            ((eq? kind 'vector-list)
             (let ((v (fresh-temp "v")))
               (list kw-let (list (list v target-expr))
                     (list kw-if (list kw-vector? v)
                           (compile-node (cadr node) (list kw-vector->list v) on-fail on-ok)
                           (on-fail)))))
            ((eq? kind 'vector-fixed)
             (let* ((elem-nodes (cadr node))
                    (n (length elem-nodes))
                    (v (fresh-temp "v")))
               (define (match-elems nodes idx)
                 (if (null? nodes)
                     (on-ok)
                     (compile-node (car nodes) (list kw-vector-ref v idx) on-fail
                                   (lambda () (match-elems (cdr nodes) (+ idx 1))))))
               (list kw-let (list (list v target-expr))
                     (list kw-if (list kw-and (list kw-vector? v)
                                       (list kw-= (list kw-vector-length v) n))
                           (match-elems elem-nodes 0)
                           (on-fail)))))
            ((eq? kind 'ellipsis)
             (compile-ellipsis (cadr node) (caddr node) (cadddr node) target-expr on-fail on-ok))
            (else
             (error "match: unknown internal pattern node" node)))))

      (define (compile-ellipsis head-node head-vars tail-nodes target-expr on-fail on-ok)
        (let* ((lst (fresh-temp "lst"))
               (rem (fresh-temp "rem"))
               (loop-id (fresh-temp "eloop"))
               (cnt (fresh-temp "cnt"))
               (acc-vars (map (lambda (v) (fresh-temp "acc")) head-vars))
               (suffix-len (length tail-nodes)))
          (define (match-suffix nodes tail-expr)
            (if (null? nodes)
                (on-ok)
                (compile-node (car nodes) (list kw-car tail-expr) on-fail
                              (lambda ()
                                (match-suffix (cdr nodes) (list kw-cdr tail-expr))))))
          (define (rebind-reversed vars accs body)
            (if (null? vars)
                body
                (list kw-let
                      (map (lambda (v a) (list v (list kw-reverse a))) vars accs)
                      body)))
          (list kw-let (list (list lst target-expr))
                (list kw-if
                      (if (= suffix-len 0)
                          (list kw-list? lst)
                          (list kw-and (list kw-list? lst)
                                (list kw->= (list kw-length lst) suffix-len)))
                      (list kw-let loop-id
                            (append
                             (list (list rem lst)
                                   (list cnt (if (= suffix-len 0)
                                                 (list kw-length lst)
                                                 (list kw-- (list kw-length lst) suffix-len))))
                             (map (lambda (a) (list a (list kw-quote '()))) acc-vars))
                            (list kw-if (list kw-> cnt 0)
                                  (compile-node
                                   head-node
                                   (list kw-car rem)
                                   on-fail
                                   (lambda ()
                                     (cons loop-id
                                           (append
                                            (list (list kw-cdr rem) (list kw-- cnt 1))
                                            (map (lambda (v a) (list kw-cons v a))
                                                 head-vars acc-vars)))))
                                  (rebind-reversed head-vars acc-vars
                                                   (match-suffix tail-nodes rem))))
                      (on-fail)))))

      ;; Wraps `body-expr` so every deferred catamorphism runs in order AFTER
      ;; guards pass.
      (define (wrap-catas catas loop-id body-expr)
        (if (null? catas)
            body-expr
            (let* ((c (car catas))
                   (op-expr (cata-op c))
                   (vars (cata-vars c))
                   (tmp (cata-temp c))
                   (depth (cata-depth c))
                   (rest-code (wrap-catas (cdr catas) loop-id body-expr))
                   (fn-expr (if op-expr op-expr loop-id))
                   (arity (length vars))
                   (formals (map (lambda (v) (if (wild? v) (fresh-temp "ign") v)) vars)))
              (cond
                ((= depth 0)
                 (if (= arity 1)
                     (list kw-let (list (list (car formals) (list fn-expr tmp)))
                           rest-code)
                     (let ((fn-id (if (or (not op-expr) (symbol? op-expr) (syntax-object? op-expr))
                                      fn-expr
                                      (fresh-temp "fn"))))
                       (let ((call-form
                              (list kw-call-with-values
                                    (list kw-lambda '() (list fn-id tmp))
                                    (list kw-lambda formals rest-code))))
                         (if (eq? fn-id fn-expr)
                             call-form
                             (list kw-let (list (list fn-id fn-expr)) call-form))))))
                (else
                 (list kw-call-with-values
                       (list kw-lambda '() (list fn-cata-map fn-expr tmp depth arity))
                       (list kw-lambda formals rest-code)))))))

      ;; Parses and compiles a single `(pat ...)` clause.
      ;; Returns `(values clause-compiler-fn uses-implicit?)`. The clause compiler
      ;; makes the clause's code from the code of the clauses after it, as
      ;; `(let clause ((first #t)) (if first <the clause> <the next clause>))`, a
      ;; failure anywhere in the clause being `(clause #f)`. The next clause is not
      ;; made a thunk: a loop entered once is placed inside its procedure by the
      ;; compiler, so a failure is a jump to the next clause and a match makes no
      ;; closure. A clause that cannot fail is its code alone, and the clauses
      ;; after it are never reached.
      (define (prepare-clause clause)
        (unless (and (pair? clause) (pair? (cdr clause)))
          (error "match: malformed clause" clause))
        (let* ((pat (car clause))
               (second (cadr clause))
               (has-guard? (and (pair? second) (kw=? (car second) kw-guard)))
               (guards (if has-guard? (cdr second) '()))
               (body-forms (if has-guard? (cddr clause) (cdr clause))))
          (when (null? body-forms)
            (error "match: clause requires a body" clause))
          (call-with-values
            (lambda () (parse-pattern pat 0 '()))
            (lambda (node _vars catas _seen imp?)
              (values
               (lambda (val-id loop-id next-clause-expr)
                 (let* ((retry-id (fresh-temp "clause"))
                        (first-id (fresh-temp "first"))
                        (fails? #f)
                        (call-fail (lambda () (set! fails? #t) (list retry-id #f)))
                        (body-expr (cons kw-let (cons '() body-forms)))
                        (after-match (wrap-catas catas loop-id body-expr))
                        (guarded-body
                         (if (null? guards)
                             after-match
                             (list kw-if
                                   (if (null? (cdr guards))
                                       (car guards)
                                       (cons kw-and guards))
                                   after-match
                                   (call-fail))))
                        (code (compile-node node val-id call-fail (lambda () guarded-body))))
                   (if fails?
                       (list kw-let retry-id (list (list first-id #t))
                             (list kw-if first-id code next-clause-expr))
                       code)))
               imp?)))))

      ;; Main macro entry validation & assembly
      (unless (and (pair? form) (pair? (cdr form)))
        (error "match: expected expression and clauses" form))
      (let* ((input-expr (cadr form))
             (raw-clauses (cddr form))
             (val-id (fresh-temp "val"))
             (loop-id (fresh-temp "match_loop")))
        (let loop ((cs raw-clauses) (compiled '()) (any-imp? #f))
          (if (null? cs)
              (let* ((base-fail (list kw-error "match: no matching clause" val-id))
                     (chain (let fold-clauses ((fns compiled) (acc base-fail))
                              (if (null? fns)
                                  acc
                                  (fold-clauses (cdr fns) ((car fns) val-id loop-id acc))))))
                (if any-imp?
                    (list kw-let loop-id (list (list val-id input-expr)) chain)
                    (list kw-let (list (list val-id input-expr)) chain)))
              (call-with-values
                (lambda () (prepare-clause (car cs)))
                (lambda (fn imp?)
                  (loop (cdr cs) (cons fn compiled) (or any-imp? imp?))))))))
    (lambda (stx)
      (syntax-case stx ()
        ((k . clauses)
         (datum->syntax (syntax k)
                        (expand-match (syntax->datum stx) (lambda (name) name) eq?)))))))
