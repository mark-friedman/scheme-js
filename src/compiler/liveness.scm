;;; liveness.scm -- which locals are live where a suspended frame will resume.
;;;
;;; When a continuation is captured beneath a compiled procedure, the procedure
;;; saves its locals into a frame and its resumable form restores them later.
;;; Saving every local at every suspension point is quadratic -- a procedure
;;; with n locals and n call sites writes n^2 names -- and measured, frame
;;; literals were once 57% of all generated code in the benchmark corpus. A
;;; frame only needs what can still be read after it resumes, and this works
;;; that out per block of the resumable form, with ordinary backward liveness.
;;;
;;; It runs over the twin's statements rather than over the IR because what a
;;; frame must save includes values the IR has no name for: in
;;; `(list (one) (capturer))` the result of `(one)` sits in a temporary while
;;; `(capturer)` runs, and is live across it. The statements are data
;;; (`emit.scm`), with every local an expression reads marked as a symbol, so
;;; reads and writes are read off them directly.
;;;
;;; Getting it wrong one way loses a value on resume; the other way saves a
;;; name unnecessarily. A guarded jump -- the statements a tail call to the
;;; procedure's own global runs when the global still holds it, then a jump to
;;; its head -- is a path of its own: what it assigns is dead above it only on
;;; that path, and what it reads is live, and the path past it joins the
;;; other. Counted as reads, its assignments made the copies a loop's jump
;;; takes of its arguments live at every call before it.

;; ---------------------------------------------------------------------------
;; Sets of locals, as bits
;; ---------------------------------------------------------------------------

;; Each set is an exact integer with a bit for each local in it (SRFI 151), so
;; that a union, or what is left once a local is written, is one operation
;; whatever the sets' sizes. As lists, those were most of the analysis: a large
;; procedure has hundreds of locals live across its call sites, and a list's
;; union tests each member of one set against the whole of the other.

;; /**
;;  * The bit each local of one analysis has, numbered as they are met.
;;  * @property {weak-table} bits - Each local's bit.
;;  * @property {integer} count - How many locals are numbered.
;;  * @property {list} locals - The locals, the last numbered first.
;;  */
(define-record-type numbering
  (make-numbering bits count locals)
  numbering?
  (bits numbering-bits)
  (count numbering-count set-numbering-count!)
  (locals numbering-locals set-numbering-locals!))

;; /**
;;  * A local's bit, numbering it if it has none yet.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @param {symbol} local - The local.
;;  * @returns {integer} Its bit's index.
;;  */
(define (local-bit numbering local)
  (or (weak-table-ref (numbering-bits numbering) local)
      (let ((k (numbering-count numbering)))
        (weak-table-set! (numbering-bits numbering) local k)
        (set-numbering-count! numbering (+ k 1))
        (set-numbering-locals! numbering (cons local (numbering-locals numbering)))
        k)))

;; /**
;;  * The set of some locals.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @param {list} locals - The locals, possibly with repeats.
;;  * @returns {integer} The set.
;;  */
(define (set-of numbering locals)
  (fold (lambda (local set) (bitwise-ior set (arithmetic-shift 1 (local-bit numbering local))))
        0 locals))

;; /**
;;  * What a statement does to the set of live locals, going backwards -- its
;;  * transfer function: the
;;  * locals still live above it are those live below it that it does not
;;  * write, with those it reads, and with those live where it spills a frame.
;;  * A guarded statement's are those live below it, those its test reads, and
;;  * those live above its own statements, which go on to the block they jump
;;  * to, or past it if they do not jump.
;;  * @property {integer} keeps - Every local but the one it writes.
;;  * @property {integer} reads - The locals it reads.
;;  * @property {integer|boolean} spill - The block it spills a frame for, or #f.
;;  * @property {list|boolean} inner - A guarded statement's statements'
;;  *   transfers, the last first; #f for any other statement.
;;  * @property {integer|symbol|boolean} jump - Where a guarded statement's
;;  *   statements go: the block they jump to, `ends` if they return, or #f
;;  *   if they go on past it.
;;  */
(define-record-type transfer
  (make-transfer keeps reads spill inner jump)
  transfer?
  (keeps transfer-keeps)
  (reads transfer-reads)
  (spill transfer-spill)
  (inner transfer-inner)
  (jump transfer-jump))

;; /**
;;  * A statement's transfer.
;;  * @param {list} st - The statement.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @returns {transfer}
;;  */
(define (statement-transfer st numbering)
  (let ((def (statement-def st)))
    (make-transfer (if def (bitwise-not (arithmetic-shift 1 (local-bit numbering def))) -1)
                   (set-of numbering (statement-reads st))
                   (statement-spill st)
                   (and (eq? (car st) 'guarded)
                        (reverse (map (lambda (inner) (statement-transfer inner numbering)) (caddr st))))
                   (and (eq? (car st) 'guarded) (pair? (caddr st))
                        (let ((last (list-ref (caddr st) (- (length (caddr st)) 1))))
                          (case (car last)
                            ((goto) (cadr last))
                            ((return tail) 'ends)
                            (else #f)))))))

;; ---------------------------------------------------------------------------
;; The analysis
;; ---------------------------------------------------------------------------

;; /**
;;  * What the analysis found: the locals live on entry to each block.
;;  * @property {numbering} numbering - Each local's bit.
;;  * @property {vector} live - For each block, the set live on entry.
;;  */
(define-record-type liveness
  (make-liveness numbering live)
  liveness?
  (numbering liveness-numbering)
  (live liveness-live))

;; /**
;;  * The locals live on entry to each block of a resumable form.
;;  *
;;  * Every symbol a statement names is followed, not only the frame's slots: a
;;  * nested procedure's statements also name its factory's parameters, which
;;  * are never written here, so they are live everywhere and harmless, and the
;;  * caller asks only about the slots when it builds each frame (`live-among`).
;;  *
;;  * @param {list} blocks - Each block's statements, in block order; a block's
;;  *   position is the `$pc` that selects it.
;;  * @returns {liveness} What is live on entry to each block.
;;  */
(define (live-in blocks)
  (let* ((numbering (make-numbering (make-weak-table) 0 '()))
         ;; Each block's transfers, last statement first, for going backwards.
         (code (list->vector
                 (map (lambda (stmts)
                        (reverse (map (lambda (st) (statement-transfer st numbering)) stmts)))
                      blocks)))
         (n (vector-length code))
         (successors (list->vector
                       (map (lambda (stmts i)
                              (filter (lambda (s) (< s n)) (block-successors stmts i)))
                            blocks (iota n))))
         (live (make-vector n 0)))
    ;; Standard backward dataflow. Each set only grows, so one that has not
    ;; changed is at its fixed point, and visiting the blocks last-first makes
    ;; one pass nearly always enough, because the twin mostly jumps forward.
    (let sweep ()
      (let ((changed
             (fold (lambda (i changed)
                     (let ((entry (block-entry (vector-ref code i)
                                               (fold (lambda (s set) (bitwise-ior (vector-ref live s) set))
                                                     0 (vector-ref successors i))
                                               live)))
                       (if (= entry (vector-ref live i))
                           changed
                           (begin (vector-set! live i entry) #t))))
                   #f
                   (reverse (iota n)))))
        (if changed (sweep) (make-liveness numbering live))))))

;; /**
;;  * The locals live on entry to a block, given those live on its exit.
;;  * @param {list} transfers - The block's transfers, last statement first.
;;  * @param {integer} exit - Locals live on exit.
;;  * @param {vector} live - Live-in sets so far, for what a spill reads.
;;  * @returns {integer} Locals live on entry.
;;  */
(define (block-entry transfers exit live)
  (fold (lambda (transfer current)
          (if (transfer-inner transfer)
              (let ((jump (transfer-jump transfer)))
                (bitwise-ior current
                             (transfer-reads transfer)
                             (block-entry (transfer-inner transfer)
                                          (cond ((eq? jump 'ends) 0)
                                                (jump (vector-ref live jump))
                                                (else current))
                                          live)))
              (bitwise-ior (bitwise-and current (transfer-keeps transfer))
                           (transfer-reads transfer)
                           (let ((n (transfer-spill transfer))) (if n (vector-ref live n) 0)))))
        exit
        transfers))

;; /**
;;  * Those of some locals that are live on entry to a block, in their order.
;;  * @param {liveness} liveness - The analysis.
;;  * @param {integer} block - The block.
;;  * @param {list} locals - The locals asked about.
;;  * @returns {list} The live ones.
;;  */
(define (live-among liveness block locals)
  (members (numbered-locals (liveness-numbering liveness) locals)
           (vector-ref (liveness-live liveness) block)))

;; /**
;;  * Some locals with their bits, for asking of many sets which of those
;;  * locals each holds (`members`): each local's bit is looked up once, not
;;  * once for every set, which for a frame at each of a procedure's call sites
;;  * was a lookup for every pair of a call site and a local.
;;  * @param {numbering} numbering - The analysis's numbering.
;;  * @param {list} locals - The locals.
;;  * @returns {list} Pairs (local . bit), in the locals' order, of those
;;  *   numbered: a local never numbered is in no set.
;;  */
(define (numbered-locals numbering locals)
  (filter-map (lambda (local)
                (let ((bit (weak-table-ref (numbering-bits numbering) local)))
                  (and bit (cons local bit))))
              locals))

;; /**
;;  * Those of some numbered locals that a set holds, in their order.
;;  * @param {list} numbered - Pairs (local . bit), from `numbered-locals`.
;;  * @param {integer} set - The set.
;;  * @returns {list} The locals.
;;  */
(define (members numbered set)
  (filter-map (lambda (entry) (and (bit-set? (cdr entry) set) (car entry))) numbered))

;; /**
;;  * Every local live on entry to a block, in the order they were numbered.
;;  * @param {liveness} liveness - The analysis.
;;  * @param {integer} block - The block.
;;  * @returns {list} The live locals.
;;  */
(define (live-locals liveness block)
  (live-among liveness block (reverse (numbering-locals (liveness-numbering liveness)))))

;; /**
;;  * The local a statement certainly writes: the target of an assignment that
;;  * is a local on its own. A write through a box reads the box.
;;  * @param {list} st - A statement.
;;  * @returns {symbol|boolean} The local, or #f.
;;  */
(define (statement-def st)
  (and (eq? (car st) 'assign)
       (let ((target (cadr st)))
         (and (null? (cdr target)) (symbol? (car target)) (car target)))))

;; /**
;;  * The locals a statement reads.
;;  * @param {list} st - A statement.
;;  * @returns {list} The locals, possibly with repeats.
;;  */
(define (statement-reads st)
  (case (car st)
    ((assign) (append (if (statement-def st) '() (expr-locals (cadr st)))
                      (expr-locals (caddr st))))
    ((eval return raw) (expr-locals (cadr st)))
    ((branch switch-branch) (expr-locals (cadr st)))
    ((spill) (if (cadr st) (expr-locals (cadr st)) '()))
    ;; Its own statements are a path of their own (`statement-transfer`).
    ((guarded) (expr-locals (cadr st)))
    ((tail) (append (expr-locals (cadr st)) (append-map expr-locals (caddr st))))
    (else '())))

;; /**
;;  * The block a statement spills a frame for, whose live-in set it reads:
;;  * the frame is the only way those values reach the code after a capture.
;;  * @param {list} st - A statement.
;;  * @returns {integer|boolean} The resume block, or #f.
;;  */
(define (statement-spill st)
  (and (eq? (car st) 'spill) (caddr st)))

;; /**
;;  * The blocks control goes on to from a block's end: where its last
;;  * statement jumps, none if it returns -- a tail call returns whichever way
;;  * it is made -- and otherwise the next block, which it falls through to. A
;;  * guarded jump inside the block goes where it goes on its own path
;;  * (`statement-transfer`), not from the block's end.
;;  * @param {list} stmts - The block's statements.
;;  * @param {integer} index - The block's own number.
;;  * @returns {list} Successor block numbers.
;;  */
(define (block-successors stmts index)
  (let ((last (and (pair? stmts) (list-ref stmts (- (length stmts) 1)))))
    (case (and last (car last))
      ((goto) (list (cadr last)))
      ((branch) (delete-duplicates (list (caddr last) (cadddr last)) eqv?))
      ((switch-branch) (delete-duplicates (cons (cadddr last) (map cdr (caddr last))) eqv?))
      ((return tail) '())
      (else (list (+ index 1))))))

;; ---------------------------------------------------------------------------
;; What the fast form's frames save
;; ---------------------------------------------------------------------------
;;
;; The fast form decides for itself what each of its frames saves, without the
;; resumable form, so that the resumable form need not be generated before the
;; procedure runs: the tier makes it only when one of the procedure's frames is
;; first resumed (`late-twin` in emit.scm), and generating it was half of what
;; compiling cost. A frame saved where the procedure suspends holds what is
;; live just after the call it suspended at, but the value that call returns,
;; which the resumable form takes from the resume: the code after the call is
;; the same in both forms, so what it reads is the same.
;;
;; The fast form's statements are structured, not blocks: a JavaScript `if`
;; with its arms, a `guarded` statement's conditional ones, and the loops and
;; labelled blocks a `break` or `continue` leaves, each open and close a
;; statement of its own in the list they are in (emit.scm). So the analysis
;; follows the structure backwards: an `if` joins what its arms need, a
;; `break` needs what is live after the block or loop it leaves, a `continue`
;; what is live at its loop's head, which is found by going round the loop
;; until nothing more is live there. A statement inside a `guarded` one kills
;; only on its own path, which joins the path past it.

;; /**
;;  * The statements of a list with each loop and labelled block made one
;;  * statement holding its own: `(loop label body)` and `(block label body)`,
;;  * and so within the arms of an `if` and a `guarded` statement.
;;  * @param {list} statements - Statements, with open and close statements.
;;  * @returns {list} The statements, nested.
;;  */
(define (nested-statements statements)
  (let-values (((nested rest) (nest-until-close statements)))
    (if (pair? rest) (error "liveness: a close with nothing open" rest))
    nested))

;; /**
;;  * Nested statements up to the close of what is open, and the statements
;;  * after that close.
;;  * @param {list} statements - Statements.
;;  * @returns {list} Two values: the nested statements, and the rest, which
;;  *   begins after the close, or is '() at the end of the list.
;;  */
(define (nest-until-close statements)
  (let walk ((sts statements) (out '()))
    (if (null? sts)
        (values (reverse out) '())
        (let ((st (car sts)))
          (case (car st)
            ((close) (values (reverse out) (cons st (cdr sts))))
            ((open-loop open-block)
             (let-values (((body rest) (nest-until-close (cdr sts))))
               (if (null? rest) (error "liveness: a loop or block never closed" (cadr st)))
               (walk (cdr rest)
                     (cons (list (if (eq? (car st) 'open-loop) 'loop 'block) (cadr st) body) out))))
            ((if) (walk (cdr sts) (cons (list 'if (cadr st) (nested-statements (caddr st))
                                              (nested-statements (cadddr st)))
                                        out)))
            ((switch)
             (walk (cdr sts)
                   (cons (list 'switch (cadr st)
                               (map (lambda (c) (cons (car c) (nested-statements (cdr c)))) (caddr st))
                               (nested-statements (cadddr st)))
                         out)))
            ((guarded) (walk (cdr sts) (cons (list 'guarded (cadr st) (nested-statements (caddr st))) out)))
            (else (walk (cdr sts) (cons st out))))))))

;; /**
;;  * What each suspension point of a fast form saves.
;;  * @param {list} statements - The fast form's statements, as it emitted
;;  *   them, its suspension points `(suspend result site resumed)`.
;;  * @param {boolean} loops? - Whether its body is a loop of its own, `$loop`,
;;  *   which a tail call to itself continues.
;;  * @param {list} slots - The locals a frame can hold, in their order.
;;  * @param {list} aliases - Pairs (symbol . local): a symbol an expression
;;  *   names that reads the local, as the rest parameter made a list where it
;;  *   is first used is named (`rest-list` in emit.scm).
;;  * @returns {list} Pairs (site . locals), the locals among `slots` live
;;  *   just after the site but for the value it resumes with, in their order.
;;  */
(define (fast-frames statements loops? slots aliases)
  (let* ((numbering (make-numbering (make-weak-table) 0 '()))
         ;; What each site saves, by its number, or #f for a number not met.
         (sites (make-vector (+ (last-site statements) 1) #f))
         (reads (lambda (expr)
                  (set-of numbering (map (lambda (s) (cond ((assq s aliases) => cdr) (else s)))
                                         (expr-locals expr)))))
         (body (nested-statements statements)))
    (define (bit local) (arithmetic-shift 1 (local-bit numbering local)))
    ;; What is live before statements, given what is live after them and the
    ;; loops and blocks around them, each (label leave . head), `head` #f for
    ;; a block.
    (define (before statements after around)
      (fold (lambda (st live) (transfer st live around)) after (reverse statements)))
    (define (transfer st live around)
      (case (car st)
        ((assign)
         (let ((target (cadr st)))
           (if (and (null? (cdr target)) (symbol? (car target)))
               (bitwise-ior (bitwise-and live (bitwise-not (bit (car target)))) (reads (caddr st)))
               (bitwise-ior live (reads target) (reads (caddr st))))))
        ((eval raw) (bitwise-ior live (reads (cadr st))))
        ((return) (reads (cadr st)))
        ;; Without a closure: written as a fold over `(lambda (arg set) ...)`,
        ;; Kawa 3.1.1, compiling the compiler as the benchmark `sjscompiler`,
        ;; inlines the closure into `before`'s and emits bytecode the JVM
        ;; rejects.
        ((tail) (apply bitwise-ior (reads (cadr st)) (map reads (caddr st))))
        ((break) (cadr (label-of (cadr st) around)))
        ((continue) (cddr (label-of (cadr st) around)))
        ((if) (bitwise-ior (reads (cadr st))
                           (before (caddr st) live around)
                           (before (cadddr st) live around)))
        ((switch)
         (let loop ((cases (caddr st))
                    (acc (bitwise-ior (reads (cadr st)) (before (cadddr st) live around))))
           (if (null? cases)
               acc
               (loop (cdr cases) (bitwise-ior acc (before (cdar cases) live around))))))
        ((guarded) (bitwise-ior (reads (cadr st)) live (before (caddr st) live around)))
        ((block) (before (caddr st) live (cons (cons* (cadr st) live #f) around)))
        ((loop) (loop-head-of st live around))
        ((suspend)
         (let* ((resumed (cadddr st))
                (frame (if resumed (bitwise-and live (bitwise-not (bit resumed))) live))
                (site (caddr st)))
           (vector-set! sites site (bitwise-ior frame (or (vector-ref sites site) 0)))
           (if (cadr st) (bitwise-ior live (reads (cadr st))) frame)))
        (else live)))
    ;; What is live at a loop's head: what its body needs, going round again
    ;; at its end and at each `continue`, found by going round until it grows
    ;; no more. Every set only grows, so it ends.
    (define (loop-head label statements after around start)
      (let round ((head start))
        (let ((next (before statements head (cons (cons* label after head) around))))
          (if (= next head) head (round next)))))
    ;; A loop statement's head. A loop inside another is met again at each
    ;; round of the outer one: given what it was given last time, it answers
    ;; as it did, and given more, it starts from its last head, which what is
    ;; live there can only have grown past. Gone round afresh each time, a
    ;; loop nested n deep would be gone round 2^n times or more.
    (define (loop-head-of st after around)
      (let* ((given (cons after (map cdr around)))
             (last (weak-table-ref heads st)))
        (if (and last (equal? (car last) given))
            (cdr last)
            (let ((head (loop-head (cadr st) (caddr st) after around (if last (cdr last) 0))))
              (weak-table-set! heads st (cons given head))
              head))))
    (define heads (make-weak-table))
    (define (label-of label around)
      (or (assoc label around) (error "liveness: a jump to no loop or block around it" label)))
    (if loops?
        (loop-head "$loop" body 0 '() 0)
        (before body 0 '()))
    (let ((numbered (numbered-locals numbering slots)))
      (filter-map (lambda (site)
                    (let ((set (vector-ref sites site)))
                      (and set (cons site (members numbered set)))))
                  (iota (vector-length sites))))))

;; /**
;;  * The highest number of a suspension point among statements, in the arms
;;  * of an `if` and a `guarded` statement too; 0 if there is none.
;;  * @param {list} statements - Statements.
;;  * @returns {integer}
;;  */
(define (last-site statements)
  (fold (lambda (st n)
          (case (car st)
            ((suspend) (max n (caddr st)))
            ((if) (max n (last-site (caddr st)) (last-site (cadddr st))))
            ((switch)
             (fold (lambda (c m) (max m (last-site (cdr c))))
                   (max n (last-site (cadddr st)))
                   (caddr st)))
            ((guarded) (max n (last-site (caddr st))))
            (else n)))
        0
        statements))
