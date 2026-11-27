;; Liveness for frame spills (src/compiler/liveness.scm)
;;
;; Runs in the compiler's own environment, where `live-in` is defined. Blocks
;; are lists of statements in the emitter's data form (see emit.scm): locals
;; are symbols, and everything else in an expression is text.

;; /**
;;  * The names live on entry to a block, sorted, as one string.
;;  * @param {list} blocks - The blocks.
;;  * @param {integer} i - Which block.
;;  * @returns {string} The names, comma-separated.
;;  */
(define (live-at blocks i)
  (define (insert s sorted)
    (cond ((null? sorted) (list s))
          ((string<? s (car sorted)) (cons s sorted))
          (else (cons (car sorted) (insert s (cdr sorted))))))
  (string-join (fold insert '() (map symbol->string (live-locals (live-in blocks) i))) ","))

(test-group "liveness - within a block"
  (test "a read makes a variable live" "a"
        (live-at '(((return (a)))) 0))
  (test "an assignment ends liveness above it" ""
        (live-at '(((assign (x) ("1")) (return (x)))) 0))
  (test "the value assigned is read before the assignment happens" "b"
        (live-at '(((assign (x) ("f(" b ")")) (return (x)))) 0))
  (test "reading and assigning in one statement keeps it live" "x"
        (live-at '(((assign (x) ("g(" x ")")) (return (x)))) 0))
  ;; An assigned Scheme local is held in a one-element array, and `x[0] = v`
  ;; needs `x` -- treating it as a definition would drop the box from a frame.
  (test "writing through a box is a read of the box" "x"
        (live-at '(((assign (x "[0]") ("5")) (return ("1")))) 0))
  (test "text in an expression is not a local" ""
        (live-at '(((return ("R.step(K[0], E)")))) 0))
  ;; Locals are marked in the data, so the name of one inside a string literal
  ;; is only text -- where scanning the emitted text used to count it as read.
  (test "a local's name inside a string literal is not a read" ""
        (live-at '(((return ("\"a\"")))) 0)))

(test-group "liveness - across blocks"
  (test "both branches of a jump contribute" "a,b,c"
        (live-at '(((branch (c) 1 2)) ((return (a))) ((return (b)))) 0))
  (test "a return ends the block" "a"
        (live-at '(((return (a))) ((return (b)))) 0))
  (test "a block without a jump falls through" "z"
        (live-at '(((assign (y) ("h()"))) ((return (y " + " z)))) 0))
  (test "a statement that may return does not end the block" "a,b"
        (live-at '(((spill (a) 1)) ((return (b)))) 0))
  ;; A variable defined on one branch and not the other is still live above
  ;; the branch, because the other path may reach the read.
  (test "a definition on only one branch does not kill" "c,x"
        (live-at '(((branch (c) 1 2))
                   ((assign (x) ("1")) (goto 3))
                   ((goto 3))
                   ((return (x))))
                 0))
  (test "a cycle reaches a fixed point" "c,y"
        (live-at '(((goto 1))
                   ((assign (x) (y)) (branch (c) 0 2))
                   ((return (x))))
                 0))
  (test "an assignment inside a guarded jump is not a definition" "c,x"
        (live-at '(((guarded (c) ((assign (x) ("1")) (goto 1))) (return (x))) ((return ("0")))) 0))
  ;; A loop's jump copies its arguments into temporaries and assigns them to
  ;; its variables: counted as reads, the copies were live at every call
  ;; before the jump, and saved in every frame there.
  (test "but kills on the guarded path, which goes on to the block it jumps to" "a,b,c"
        (live-at '(((guarded (c) ((assign (x) (a)) (goto 1))) (return (b))) ((return (x)))) 0))
  (test "and a guarded path that returns needs only what it reads" "a,c,y"
        (live-at '(((guarded (c) ((assign (x) (a)) (return (x)))) (return (y)))) 0))
  (test "a tail call reads its callee and its arguments" "a,b,f"
        (live-at '(((tail (f) ((a) (b " + 1"))))) 0))
  (test "and ends the block, since it returns either way" "f"
        (live-at '(((tail (f) ())) ((return (z)))) 0)))

;; The frame saved at a suspension point is exactly what is live at the block
;; it resumes at. A capture has no ordinary edge to that block -- it spills and
;; returns -- so the spill *reads* the block's live set. Get this wrong and a
;; variable read only after a capture is judged dead before it: resume at an
;; earlier call site, run forward into the capture, and it spills `undefined`.
(test-group "liveness - the spill"
  (let ((assigned-first '(((assign (x) ("1")) (assign (y) ("2")) (spill #f 1) (return ("R.UNWIND")))
                          ((assign ($t1) ("$r")) (return (x)))))
        (not-assigned '(((assign (y) ("2")) (spill #f 1) (return ("R.UNWIND")))
                        ((assign ($t1) ("$r")) (return (x))))))
    (test "a spill needs what its resume block reads" "x" (live-at assigned-first 1))
    (test "a variable set before the spill is not live above it" "" (live-at assigned-first 0))
    (test "a variable read only after a capture is live before it" "x" (live-at not-assigned 0))))

;; What the fast form's frames save (`fast-frames`): its statements are
;; structured, a JavaScript `if`, `guarded` statements, and loops and labelled
;; blocks opened and closed by statements of their own, and a suspension point
;; `(suspend result site resumed)` saves what is live after it but the value
;; it resumes with.

;; /**
;;  * The locals a fast form saves at each of its suspension points, as
;;  * (site . "names"), the names sorted and comma-separated.
;;  * @param {list} statements - The fast form's statements.
;;  * @param {boolean} loops? - Whether its body is the loop `$loop`.
;;  * @param {list} slots - The locals a frame can hold.
;;  * @returns {list}
;;  */
(define (frames-at statements loops? slots . aliases)
  (define (insert s sorted)
    (cond ((null? sorted) (list s))
          ((string<? s (car sorted)) (cons s sorted))
          (else (cons (car sorted) (insert s (cdr sorted))))))
  (map (lambda (frame)
         (cons (car frame) (string-join (fold insert '() (map symbol->string (cdr frame))) ",")))
       (sort-frames (fast-frames statements loops? slots (if (pair? aliases) (car aliases) '())))))

;; /**
;;  * Frames ordered by site.
;;  * @param {list} frames - (site . locals) pairs.
;;  * @returns {list}
;;  */
(define (sort-frames frames)
  (let insert-all ((frames frames) (sorted '()))
    (if (null? frames)
        sorted
        (insert-all (cdr frames)
                    (let insert ((s sorted))
                      (cond ((null? s) (list (car frames)))
                            ((< (caar frames) (caar s)) (cons (car frames) s))
                            (else (cons (car s) (insert (cdr s))))))))))

(define all-slots '(a b c x y $t0 $t1 $t2 rest))

(test-group "the fast form's frames - in a line"
  (test "a local read after the call is saved, the call's value is not" '((1 . "a"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0) (return ($t0 " + " a))) #f all-slots))
  (test "one assigned after the call before it is read is not" '((1 . ""))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0) (assign (a) ("1")) (return (a))) #f all-slots))
  (test "one read only before the call is not" '((1 . ""))
        (frames-at '((eval (a)) (assign ($t0) ("f()")) (suspend ($t0) 1 $t0) (return ($t0))) #f all-slots))
  (test "a capture saves what the code after it reads, but its value" '((1 . "b"))
        (frames-at '((eval ("R.capture(" a ")")) (suspend #f 1 $t1) (return ($t1 " + " b))) #f all-slots))
  (test "only locals a frame can hold" '((1 . "a"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0) (return (a " + " free))) #f all-slots))
  (test "a symbol that reads a local is that local" '((1 . "rest"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0) (return (|(rest ??= R.listFrom(rest$raw))|)))
                   #f all-slots '((|(rest ??= R.listFrom(rest$raw))| . rest)))))

(test-group "the fast form's frames - branches"
  (test "each arm of an if adds what it reads" '((1 . "a,b,c"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0)
                     (if (c) ((return (a))) ((return (b)))))
                   #f all-slots))
  (test "an arm that assigns kills only on its own path" '((1 . "a,c"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0)
                     (if (c) ((assign (a) ("1"))) ())
                     (return (a)))
                   #f all-slots))
  (test "a guarded statement's assignment kills only on its path" '((1 . "a,c"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0)
                     (guarded (c) ((assign (a) ("1"))))
                     (return (a)))
                   #f all-slots))
  (test "a tail call reads its callee and arguments, and ends the path" '((1 . "a,b"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0) (tail (a) ((b))) (return (c))) #f all-slots)))

(test-group "the fast form's frames - loops and blocks"
  (test "a loop's next turn reads what its head reads" '((1 . "a,x"))
        (frames-at '((open-loop "$loop1")
                     (assign ($t0) ("f(" x ")")) (suspend ($t0) 1 $t0)
                     (if ($t0) ((return (a))) ((assign (y) ($t0 " - 1")) (continue "$loop1")))
                     (close))
                   #f all-slots))
  (test "and one it assigns before going round is not" '((1 . "a"))
        (frames-at '((open-loop "$loop1")
                     (assign ($t0) ("f(" x ")")) (suspend ($t0) 1 $t0)
                     (if ($t0) ((return (a))) ((assign (x) ($t0 " - 1")) (continue "$loop1")))
                     (close))
                   #f all-slots))
  (test "a break reads what follows the loop" '((1 . "b"))
        (frames-at '((open-loop "$loop1")
                     (assign ($t0) ("f()")) (suspend ($t0) 1 $t0)
                     (if ($t0) ((break "$loop1")) ((continue "$loop1")))
                     (close)
                     (return (b)))
                   #f all-slots))
  (test "and a labelled block's what follows the block, beside the way past the break" '((1 . "a,b,c"))
        (frames-at '((open-block "$leave1")
                     (assign ($t0) ("f()")) (suspend ($t0) 1 $t0)
                     (guarded (c) ((break "$leave1")))
                     (return (a))
                     (close)
                     (return (b)))
                   #f all-slots))
  (test "the procedure's own loop, when a tail call to itself goes round it" '((1 . "a,b"))
        (frames-at '((assign ($t0) ("f(" a ")")) (suspend ($t0) 1 $t0)
                     (if ($t0) ((return (b))) ((assign (b) ($t0)) (continue "$loop"))))
                   #t all-slots))
  (test "a value read on the turn after next reaches the head through two rounds" '((1 . "a,b,c"))
        (frames-at '((open-loop "$loop1")
                     (assign ($t0) ("f()")) (suspend ($t0) 1 $t0)
                     (if (c) ((return (a))) ((assign (a) (b)) (continue "$loop1")))
                     (close))
                   #f all-slots))
  (test "a loop inside a loop" '((1 . "a,b,y"))
        (frames-at '((open-loop "$loop1")
                     (open-loop "$loop2")
                     (assign ($t0) ("f(" y ")")) (suspend ($t0) 1 $t0)
                     (if ($t0) ((break "$loop2")) ((continue "$loop2")))
                     (close)
                     (if (a) ((return (b))) ((continue "$loop1")))
                     (close))
                   #f all-slots))
  (test "a frame for each site" '((1 . "a,b") (2 . "b"))
        (frames-at '((assign ($t0) ("f()")) (suspend ($t0) 1 $t0)
                     (assign ($t1) ("g(" a ")")) (suspend ($t1) 2 $t1)
                     (return ($t1 " + " b)))
                   #f all-slots)))

(test-group "which locals a set holds"
  (let ((numbering (make-numbering (make-weak-table) 0 '())))
    (let ((set (set-of numbering '(b a))))
      (set-of numbering '(c))
      (test "each local numbered, with its bit, in the order given" '((a . 1) (c . 2) (b . 0))
            (numbered-locals numbering '(a c b never)))
      (test "those a set holds, in the order given" '(a b)
            (members (numbered-locals numbering '(a c b never)) set))
      (test "and of another set, from the same lookups" '(c)
            (members (numbered-locals numbering '(a c b never)) (set-of numbering '(c))))
      (test "a local never numbered is in no set" '()
            (members (numbered-locals numbering '(never)) -1)))))
