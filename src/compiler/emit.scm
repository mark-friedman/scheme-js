;;; emit.scm -- JavaScript for a lowered procedure.
;;;
;;; ## Two forms of every procedure
;;;
;;; A compiled procedure runs as straight-line JavaScript -- the *fast form*:
;;; ordinary `if`s, a non-tail call as a JavaScript call, a tail call made as a
;;; JavaScript call too while the stack allows and otherwise returned to the
;;; trampoline as a `TailCall`. One live Scheme frame is one JavaScript frame,
;;; which is what lets a debugger show a Scheme stack.
;;;
;;; A JavaScript function cannot be resumed part-way through, and Scheme needs
;;; exactly that when a continuation captured beneath a compiled frame is
;;; invoked. So each procedure is also emitted as its *resumable form*, the
;;; twin: the same body as a state machine,
;;;
;;;     function name$r($pc, $f, $r) {
;;;       let a, $t1, ...;
;;;       ({ a, $t1, ... } = $f);
;;;       for (;;) switch ($pc) {
;;;         case 0: ...            // ordinary entry
;;;         case 1: $t3 = $r; ...  // resumed just after call site 1
;;;       }
;;;     }
;;;
;;; in which every branch and every call ends a block, so every point the
;;; procedure can be suspended at begins one. When a callee reports a capture,
;;; the fast form saves its live locals and the block to resume at, and
;;; returns; the twin later restores them, with the value the call returned
;;; as `$r`, and carries on. The arrangement is
;;; Marshall's, after Pettyjohn et al.: a capture is signalled by *returning* a
;;; distinguished value rather than throwing, which costs orders of magnitude
;;; less on a JavaScript engine.
;;;
;;; The two forms differ only in control flow -- `if`, calls, captures, loop
;;; heads -- so one emitter produces both, with a mode. Everything else is the
;;; same code, and that is what keeps them agreeing: the fast form spills
;;; locals by name into a frame the twin restores by name, so both must give
;;; every value the same name, and they do because they allocate names in the
;;; same order.
;;;
;;; ## Statements are data
;;;
;;; The emitter builds statements as tagged lists and renders them to text
;;; last. An expression is a list of parts: a string is JavaScript text, and a
;;; symbol is a local the frame can hold -- not a temporary the expression
;;; writes and reads itself, which is text (`scratch!`). So which locals a
;;; statement reads is in the data, and the liveness that decides what a frame
;;; saves reads it there rather than scanning text -- where a local's name
;;; inside a string literal used to count as a read.
;;;
;;;   (assign target expr)     target = expr;   (a symbol target defines it)
;;;   (eval expr)              expr;
;;;   (return expr)            return expr;
;;;   (raw expr)               a statement written out whole, such as a loop
;;;   (text string)            a fixed line: a loop label, a closing brace
;;;   (if test then else)      a JavaScript if, in the fast form only
;;;   (goto n)                 $pc = n; continue;
;;;   (branch test n m)        to block n if test is not #f, else to m
;;;   (spill result n)         if result is the unwind sentinel, save the frame
;;;                            to resume at block n and return; with result #f,
;;;                            unconditionally
;;;   (guarded test stmts)     if (test) { stmts }, for a guarded loop jump and
;;;                            for what ends a call (`settle-call!`)
;;;   (suspend result n resumed) the fast form's spill at its site n, into its
;;;                            twin's block n, `resumed` the local the value it
;;;                            resumes with goes into
;;;   (tail callee args entry) a tail call, made directly to the callee's raw
;;;                            entry, which `entry` holds, or returned to the
;;;                            trampoline; it returns either way
;;;
;;; and, in the fast form only, the loops and labelled blocks its statements
;;; are in, which the analysis of what its frames save follows:
;;;
;;;   (open-loop label)        label: for (;;) {
;;;   (open-block label)       label: {
;;;   (close)                  }, closing the innermost of them
;;;   (break label [prefix])   prefix break label;
;;;   (continue label)         continue label;
;;;
;;; ## Nested procedures
;;;
;;; Every nested lambda is emitted once, at the top of the unit, as a factory
;;; over its free variables (`lift.scm`), and created by calling it. Both forms
;;; of a parent ask for the same node and get the same factory.

;; ---------------------------------------------------------------------------
;; Locals' names
;; ---------------------------------------------------------------------------
;;
;; A Scheme local is named in the JavaScript as it was written, as near as
;; JavaScript allows, since a debugger shows the generated code's variables:
;; `items`, `found_p` and `list_to_vector`, not `items_$12`. The expander's
;; number is dropped, and a character JavaScript does not allow in an
;; identifier is spelled with a word, or with its code.
;;
;; A name only has to be unique in the JavaScript function it is a variable
;; of, and each procedure the unit lifts is a function of its own, emitted
;; beside its parent as a factory rather than inside it: a nested procedure's
;; `x` and its parent's are both `x`, each shown in its own frame. Inside one
;; function, though, two locals spelled alike -- `x` bound twice, or `a-b`
;; beside `a_b` -- must be told apart, since a frame saved while both are live
;; holds both, by name; the later one bound gets a suffix, `x_2`. A function's
;; locals are named in the order the source binds them (`local-names-for`),
;; before any code is generated, so a parameter keeps its name when the body
;; binds it again, and a factory's free variables keep theirs. Each function's
;; names are kept in the unit (`function-names`).
;;
;; The emitter's own names are kept apart from them. They begin with `$` --
;; temporaries, the runtime values a unit declares, its functions and labels
;; -- or are a capital and digits -- the runtime `R`, the environment `E`, the
;; constants `K`, a global's cell and accessors `C0`, `G0`, `P0` and `W0`. No
;; local's name has a `$`, and one that would be a capital and digits, a word
;; JavaScript reserves, or a global the code names gets a trailing `_`.

;; /**
;;  * The JavaScript names of one unit's locals. A local is named wherever the
;;  * code reads it, so its name is worked out once and kept.
;;  * @property {weak-table} by-local - Each local's name, by the local.
;;  * @property {weak-table} taken - The names given, each as a symbol.
;;  */
(define-record-type local-names
  (make-local-names* by-local taken)
  local-names?
  (by-local local-names-by-local)
  (taken local-names-taken))

;; /**
;;  * The names of a unit's locals, none given yet.
;;  * @returns {local-names}
;;  */
(define (make-local-names) (make-local-names* (make-weak-table) (make-weak-table)))

;; /**
;;  * A local's JavaScript name in a unit: the one it was given, or a new one.
;;  * @param {local-names} names - The unit's names.
;;  * @param {symbol} local - The local, as the expander renamed it.
;;  * @returns {string} A JavaScript identifier.
;;  */
(define (local-name names local)
  (or (weak-table-ref (local-names-by-local names) local)
      (let ((name (untaken-name names (readable-name local))))
        (weak-table-set! (local-names-by-local names) local name)
        (weak-table-set! (local-names-taken names) (string->symbol name) #t)
        name)))

;; /**
;;  * A name not yet given in a unit: the one wanted, or the first of it with a
;;  * suffix, `_2`, `_3`, that is not.
;;  * @param {local-names} names - The unit's names.
;;  * @param {string} wanted - The name wanted.
;;  * @returns {string}
;;  */
(define (untaken-name names wanted)
  (let try ((n 1))
    (let ((name (if (= n 1) wanted (string-append wanted "_" (number->string n)))))
      (if (weak-table-ref (local-names-taken names) (string->symbol name))
          (try (+ n 1))
          name))))

;; /**
;;  * A local's name as written, as a JavaScript identifier: the expander's
;;  * numbers dropped, its characters spelled as JavaScript allows, `_` before
;;  * a leading digit, and `_` after a name the emitter's code or JavaScript
;;  * already has a use for.
;;  * @param {symbol} local - The local.
;;  * @returns {string}
;;  */
(define (readable-name local)
  (let* ((spelled (spell-identifier (written-name (symbol->string local))))
         (name (if (or (string=? spelled "") (char-numeric? (string-ref spelled 0)))
                   (string-append "_" spelled)
                   spelled)))
    (if (or (member name javascript-words) (emitter-name? name))
        (string-append name "_")
        name)))

;; /**
;;  * A name as it was written, without the numbers the expander appends to a
;;  * local it renames (`x_$12`), once for each time it renamed it.
;;  * @param {string} s - The name.
;;  * @returns {string}
;;  */
(define (written-name s)
  (let ((at (string-contains-right s "_$")))
    (if (and at
             (< (+ at 2) (string-length s))
             (string-every char-numeric? s (+ at 2)))
        (written-name (substring s 0 at))
        s)))

;; /**
;;  * Text as the characters of a JavaScript identifier: an ASCII letter, digit
;;  * or `_` kept, `->` as `_to_`, and any other character as a word
;;  * (`character-words`) or as `_` and its code in hex.
;;  * @param {string} s - The text.
;;  * @returns {string}
;;  */
(define (spell-identifier s)
  (let spell ((chars (string->list s)) (pieces '()))
    (cond ((null? chars) (string-concatenate-reverse pieces))
          ((and (char=? (car chars) #\-) (pair? (cdr chars)) (char=? (cadr chars) #\>))
           (spell (cddr chars) (cons "_to_" pieces)))
          (else (spell (cdr chars) (cons (spell-character (car chars)) pieces))))))

;; /**
;;  * The words the characters common in Scheme names are spelled with: `?` as
;;  * `_p`, as Lisp has long named a predicate, `-` and `/` as `_`, and `%`,
;;  * which begins the names the system makes for itself, as `_`.
;;  */
(define character-words
  '((#\- . "_") (#\? . "_p") (#\! . "_bang") (#\* . "_star") (#\+ . "_plus")
    (#\< . "_lt") (#\> . "_gt") (#\= . "_eq") (#\/ . "_") (#\% . "_")))

;; /**
;;  * A character as part of a JavaScript identifier.
;;  * @param {char} c - The character.
;;  * @returns {string}
;;  */
(define (spell-character c)
  (cond ((and (< (char->integer c) 128)
              (or (char-alphabetic? c) (char-numeric? c) (char=? c #\_)))
         (string c))
        ((assv c character-words) => cdr)
        (else (string-append "_" (number->string (char->integer c) 16)))))

;; /**
;;  * The names a local cannot have: the words JavaScript reserves, those
;;  * strict code cannot bind, and the globals generated code names --
;;  * `undefined` for an unspecified value, `arguments` to check a call's
;;  * arity, `Number` for the infinities and the checks of integers, `Error`
;;  * and `Array`. A global the emitter comes to name belongs here.
;;  */
(define javascript-words
  '("await" "break" "case" "catch" "class" "const" "continue" "debugger" "default" "delete"
    "do" "else" "enum" "export" "extends" "false" "finally" "for" "function" "if"
    "implements" "import" "in" "instanceof" "interface" "let" "new" "null" "package"
    "private" "protected" "public" "return" "static" "super" "switch" "this" "throw"
    "true" "try" "typeof" "var" "void" "while" "with" "yield"
    "arguments" "eval"
    "undefined" "Array" "Error" "Number"
    ;; A frame's constructor stores each local it saves as
    ;; `this.name = name` (`frame-constructors`), which, for this name,
    ;; would set the frame's prototype instead.
    "__proto__"))

;; /**
;;  * Whether a name has the shape of the emitter's own short names: a capital
;;  * and digits, or a capital alone.
;;  * @param {string} name - The name.
;;  * @returns {boolean}
;;  */
(define (emitter-name? name)
  (and (char-upper-case? (string-ref name 0))
       (< (char->integer (string-ref name 0)) 128)
       (string-every char-numeric? name 1)))

;; /**
;;  * The names of the locals of the function a procedure of a unit is emitted
;;  * as, worked out the first time they are asked for.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node: the unit's own, or
;;  *   one it lifts.
;;  * @returns {local-names}
;;  */
(define (function-names u lam)
  (or (weak-table-ref (unit-names u) lam)
      (let ((names (local-names-for u lam)))
        (weak-table-set! (unit-names u) lam names)
        names)))

;; /**
;;  * The names of a procedure's function's locals, given in the order the
;;  * source binds them: what its factory takes -- its free variables, and the
;;  * name it binds itself by -- then its parameters, then what its body binds,
;;  * each binding before what is inside it. A local the lowering made, which
;;  * none of these binds, is named where the code first reads it.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @returns {local-names}
;;  */
(define (local-names-for u lam)
  (let ((names (make-local-names))
        (plan (unit-plan u)))
    (for-each (lambda (local) (local-name names local))
              (append (plan-free-of plan lam)
                      (plan-self-of plan lam)
                      (parameters-in-order lam)
                      (bound-in-order (lambda-body lam))))
    names))

;; /**
;;  * A lambda's parameters, its rest parameter last.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} The names.
;;  */
(define (parameters-in-order lam)
  (if (lambda-rest lam)
      (append (lambda-params lam) (list (lambda-rest lam)))
      (lambda-params lam)))

;; /**
;;  * The locals a subtree binds in the function it is emitted in, each binding
;;  * before what is inside it. A loop emitted inline is part of that function,
;;  * its parameters among its locals, and its name never a variable; any other
;;  * nested procedure is a function of its own.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The locals.
;;  */
(define (bound-in-order node)
  (define (inside node) (append-map bound-in-order (ir-children node)))
  (case (car node)
    ((lambda) '())
    ((let define) (cons (cadr node) (inside node)))
    ((letrec)
     (cond ((letrec-placed? node)
            (let ((lam (car (caddr node))))
              (append (parameters-in-order lam)
                      (bound-in-order (lambda-body lam))
                      (bound-in-order (cadddr node)))))
           ((letrec-lifted? node) (bound-in-order (cadddr node)))
           (else (append (cadr node) (inside node)))))
    (else (inside node))))

;; /**
;;  * A local's JavaScript name in the function an emission makes.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed Scheme local.
;;  * @returns {string} A JavaScript identifier.
;;  */
;; Inside the copy of a loop, a local the copy holds raw or small has a
;; variable of the copy's own (`copy-variable!`).
(define (js-name form name)
  (let ((own (assq name (form-own form))))
    (if own
        (cdr own)
        (local-name (function-names (form-unit form) (form-ir form)) name))))

;; /**
;;  * The symbol that stands for a Scheme local in an expression.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed Scheme local.
;;  * @returns {symbol} Its JavaScript name, as a symbol.
;;  */
(define (js-local form name) (string->symbol (js-name form name)))

;; ---------------------------------------------------------------------------
;; JavaScript text
;; ---------------------------------------------------------------------------


;; /**
;;  * A string as a JavaScript string literal, escaped as `JSON.stringify` does.
;;  * Its characters are taken as `string->list` gives them: a string's
;;  * positions count UTF-16 code units, so walking them would meet a character
;;  * beyond the basic plane twice, the second time as half of it. Half of a
;;  * surrogate pair alone, which text cannot hold, is written as its escape.
;;  * @param {string} s - The string.
;;  * @returns {string} The literal.
;;  */
(define (js-string s)
  (let ((out (open-output-string)))
    (write-char #\" out)
    (for-each
      (lambda (c)
        (let ((code (char->integer c)))
          (cond ((char=? c #\") (write-string "\\\"" out))
                ((char=? c #\\) (write-string "\\\\" out))
                ((= code 8) (write-string "\\b" out))
                ((= code 9) (write-string "\\t" out))
                ((= code 10) (write-string "\\n" out))
                ((= code 12) (write-string "\\f" out))
                ((= code 13) (write-string "\\r" out))
                ((< code 32)
                 (write-string "\\u00" out)
                 (if (< code 16) (write-char #\0 out))
                 (write-string (number->string code 16) out))
                ((<= #xD800 code #xDFFF)
                 (write-string "\\u" out)
                 (write-string (number->string code 16) out))
                (else (write-char c out)))))
      (string->list s))
    (write-char #\" out)
    (get-output-string out)))

;; /**
;;  * A flonum as a JavaScript number literal. Scheme writes an integral flonum
;;  * as `1.0`, which JavaScript reads the same, but JavaScript's own spelling
;;  * drops the `.0`, and that is kept. The infinities and NaN have no literal.
;;  * @param {number} x - An inexact real.
;;  * @returns {string} A JavaScript expression.
;;  */
(define (js-number x)
  (cond ((not (= x x)) "Number(\"NaN\")")
        ((= x (/ 1. 0)) "Number(\"Infinity\")")
        ((= x (/ -1. 0)) "Number(\"-Infinity\")")
        (else (let* ((s (number->string x))
                     (n (string-length s)))
                (if (and (> n 2) (string=? (substring s (- n 2) n) ".0"))
                    (substring s 0 (- n 2))
                    s)))))

;; ---------------------------------------------------------------------------
;; Expressions and statements
;; ---------------------------------------------------------------------------

;; /**
;;  * Builds an expression from parts: strings, locals as symbols, integers,
;;  * and other expressions, which are spliced in.
;;  * @param {...*} parts - The parts.
;;  * @returns {list} The expression.
;;  */
(define (js . parts)
  (append-map (lambda (part)
                (cond ((or (string? part) (symbol? part)) (list part))
                      ((number? part) (list (number->string part)))
                      (else part)))
              parts))

;; /**
;;  * An expression rendered as JavaScript text.
;;  * @param {list} expr - The expression.
;;  * @returns {string} Its text.
;;  */
(define (expr->string expr)
  (apply string-append
         (map (lambda (part) (if (symbol? part) (symbol->string part) part)) expr)))

;; /**
;;  * The locals an expression reads.
;;  * @param {list} expr - The expression.
;;  * @returns {list} The symbols in it.
;;  */
(define (expr-locals expr) (filter symbol? expr))

;; /**
;;  * Whether an expression is a literal or a lone variable -- something that
;;  * can be written twice without evaluating anything twice.
;;  * @param {list} expr - The expression.
;;  * @returns {boolean}
;;  */
(define (repeatable? expr)
  (and (pair? expr)
       (null? (cdr expr))
       (or (symbol? (car expr)) (literal-text? (car expr)))))

;; /**
;;  * Whether an expression is a literal, or a temporary: something no parameter
;;  * assignment can change, so a loop's jump can assign it without first
;;  * copying it aside.
;;  * @param {list} expr - The expression.
;;  * @returns {boolean}
;;  */
(define (settled? expr)
  (and (pair? expr)
       (null? (cdr expr))
       (if (symbol? (car expr))
           (temporary? (car expr))
           (or (literal-text? (car expr)) (string=? (car expr) "undefined")))))

;; /**
;;  * Whether a symbol names one of this emitter's temporaries, `$t` or, of the
;;  * fast form's alone, `$u` (`unshared-temp!`), and digits.
;;  * @param {symbol} sym - A local.
;;  * @returns {boolean}
;;  */
(define (temporary? sym)
  (let ((s (symbol->string sym)))
    (and (> (string-length s) 2)
         (member (substring s 0 2) '("$t" "$u"))
         (string-every char-numeric? (substring s 2 (string-length s))))))

;; /**
;;  * Whether text is a literal the emitter writes inline: an exact integer, a
;;  * `null`/`true`/`false`, or a reference into the constant pool.
;;  * @param {string} s - The text.
;;  * @returns {boolean}
;;  */
(define (literal-text? s)
  (define (digits? str) (and (> (string-length str) 0) (string-every char-numeric? str)))
  (let ((n (string-length s)))
    (or (member s '("null" "true" "false"))
        (let* ((unsigned (if (and (> n 0) (char=? (string-ref s 0) #\-)) (substring s 1 n) s))
               (m (string-length unsigned)))
          (or (digits? unsigned)
              (and (> m 1) (char=? (string-ref unsigned (- m 1)) #\n)
                   (digits? (substring unsigned 0 (- m 1))))))
        (and (> n 3)
             (string=? (substring s 0 2) "K[")
             (char=? (string-ref s (- n 1)) #\])
             (digits? (substring s 2 (- n 1)))))))

;; /**
;;  * A statement as a line of JavaScript: any but the fast form's `if`, whose
;;  * branches are lines of their own (`statement-lines`).
;;  * @param {form} form - The emission it belongs to, which names the
;;  *   procedure and says what a spill saves.
;;  * @param {list} st - The statement.
;;  * @returns {string} Its text.
;;  */
(define (render-statement form st)
  (let ((expr (lambda (e) (expr->string e)))
        (unwind (lambda () (runtime form '$UNWIND))))
    (case (car st)
      ((assign) (string-append (expr (cadr st)) " = " (expr (caddr st)) ";"))
      ((eval) (string-append (expr (cadr st)) ";"))
      ((return) (string-append "return " (expr (cadr st)) ";"))
      ((raw) (expr (cadr st)))
      ((text) (cadr st))
      ((open-loop) (string-append (cadr st) ": for (;;) {"))
      ((open-block) (string-append (cadr st) ": {"))
      ((close) "}")
      ((break) (string-append (if (pair? (cddr st)) (caddr st) "") "break " (cadr st) ";"))
      ((continue) (string-append "continue " (cadr st) ";"))
      ((goto) (goto-text (cadr st)))
      ((branch) (string-append "if (" (expr (cadr st)) " !== false) { "
                               (goto-text (caddr st)) " } " (goto-text (cadddr st))))
      ((switch-branch)
       (string-append "switch (" (expr (cadr st)) ") { "
                      (string-join
                        (map (lambda (c)
                               (string-append
                                 (string-join (map (lambda (l) (string-append "case " l ":")) (car c)) " ")
                                 " " (goto-text (cdr c))))
                             (caddr st))
                        " ")
                      " default: " (goto-text (cadddr st)) " }"))
      ((spill)
       (let ((reify (string-append "R.reify(" (form-name form) ", "
                                   (number->string (caddr st)) ", "
                                   (frame-object form (form-frame form (caddr st))) ");")))
         (if (cadr st)
             (string-append "if (" (expr (cadr st)) " === " (unwind) ") { " reify " return " (unwind) "; }")
             reify)))
      ((guarded) (string-append "if (" (expr (cadr st)) ") { "
                                (string-join (map (lambda (s) (render-statement form s)) (caddr st)) " ")
                                " }"))
      ((suspend)
       (let ((spill (string-append "R.reify(" (form-name form) "$r, " (number->string (caddr st))
                                   ", " (frame-object form (form-frame form (caddr st))) "); return " (unwind) ";")))
         (if (cadr st)
             (string-append "if (" (expr (cadr st)) " === " (unwind) ") { " spill " }")
             spill)))
      ((tail)
       (let* ((callee (expr (cadr st)))
              (entry (expr (cadddr st)))
              (arglist (string-join (map expr (caddr st)) ", "))
              (fallback (string-append "return " (runtime form '$tailCall) "(" callee ", [" arglist "]);")))
         ;; The resumable form runs only when a continuation is resumed, so it
         ;; always takes the fallback, which halves what direct calls add to
         ;; the generated code.
         ;;
         ;; The entry is called directly if it takes Scheme values: its mark
         ;; is `true`, a primitive's or a unit's procedure's, or its lambda's
         ;; descriptor, a nested procedure's, and nothing else has one. Tested
         ;; against undefined, not for truth: V8 tests the truth of a value
         ;; that is sometimes an object more slowly, and a chain of three
         ;; tail calls took 8.9 ns against 7.9 so.
         (if (twin? form)
             fallback
             (string-append "if ($d > 0 && (" entry " = " callee "?.[" (runtime form '$RAW) "] ?? " callee
                            ")?.[" (runtime form '$PRIM) "] !== undefined) { "
                            (runtime form '$stack) ".room = $d; return " entry "(" arglist "); } "
                            fallback))))
      (else (error "emit: unknown statement" st)))))

;; /**
;;  * An estimate of the stack a procedure's frame takes, in slots: one for each
;;  * local and parameter, and the fixed part of a V8 interpreter frame -- return
;;  * address, frame pointer, context, function, argument count, bytecode and
;;  * its offset, and the receiver. A frame the optimizing compiler has built is
;;  * smaller, so this overestimates hot code, which errs the safe way. It is
;;  * what a procedure takes from the room it is entered with (see `depth-entry`).
;;  * @param {form} form - The emission, after every local has been declared.
;;  * @returns {integer} Slots.
;;  */
(define (frame-size form)
  (let ((ir (form-ir form)))
    (+ (length (form-declared form))
       (length (lambda-params ir))
       (if (lifted-loop-lambda? ir) (length (plan-free-of (plan-of form) ir)) 0)
       (if (lambda-rest ir) 1 0)
       8)))

;; /**
;;  * The lines that begin a procedure which calls anything: the room it leaves,
;;  * `$d`, and in the fast form the test that moves compiled frames to the heap.
;;  *
;;  * Compiled frames live on the JavaScript stack, which holds a few thousand of
;;  * them, where the interpreter's live on the heap. So how much more stack the
;;  * compiled frames above the nearest interpreter frame may take is kept, in
;;  * slots (see `frame-size`), in `R.stack.room`: each call site stores the room
;;  * its procedure leaves before calling, and a procedure entered takes its own
;;  * frame from what it finds there. A fast form entered with no room left does
;;  * not run: it returns the unwind sentinel with itself and its arguments
;;  * recorded as a pending call (`R.flush`), each compiled frame beneath it saves
;;  * itself on the way out as it would for a continuation capture, and the
;;  * interpreter puts the saved frames on its heap stack and makes the call from
;;  * there, with the JavaScript stack empty again -- if the interpreter is there
;;  * to do it, which `R.stack.flushable` says; see `compiledStack` in
;;  * `src/core/interpreter/unwind.js`. A procedure entered with the whole room,
;;  * `R.stack.limit`, runs whatever it needs: moving no frames, a move would
;;  * call it again with the same room, and one whose frame and arguments are
;;  * more than that -- a rest parameter given a long list by `apply` -- moved
;;  * and was called again forever. The test is at entry rather than at each
;;  * call site because a procedure is entered once and may call from many
;;  * places: the arguments recorded for the call are its parameters.
;;  *
;;  * Room is stored before a call rather than taken before and given back
;;  * after, so returning restores nothing and an exception that skips the code
;;  * after a call cannot leave it wrong: the next call site stores it again.
;;  * Counting that way, on every call, measured at 1-4% on programs made of
;;  * calls, against 5-12% for taking and giving back, testing at each call. A procedure that calls
;;  * nothing cannot deepen the stack and gets none of it.
;;  *
;;  * The resumable form is entered only by the interpreter, directly above its
;;  * frames, so it keeps room for its callees but never moves its frames.
;;  *
;;  * @param {form} form - The emission, after its body.
;;  * @param {list} args - The fast form's arguments, as JavaScript text.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (depth-entry form args)
  (let* ((rest (lambda-rest (form-ir form)))
         ;; Arguments arrive on the stack, and a rest parameter's can be any
         ;; number: `apply` spreading a long list is the case.
         (spread (if (and rest (not (twin? form))) (string-append " - " (js-name form rest) "$raw.length") ""))
         (depth (lambda ()
                  (string-append "const $d = " (runtime form '$stack) ".room - "
                                 (number->string (frame-size form)) spread ";"))))
    (cond ((not (form-depth form)) '())
          ((and (eq? (form-depth form) 'call) (not (twin? form)))
           (let ((stack (runtime form '$stack)))
             (list (depth)
                   ;; Only when frames are beneath it: entered with the
                   ;; whole room, a move would call it again with no more.
                   (string-append "if ($d < 0 && " stack ".flushable && " stack ".room < " stack ".limit) return "
                                  (runtime form '$flush) "(" (procedure-value-name form)
                                  ", [" (string-join args ", ") "]);"))))
          (else (list (depth))))))

(define (goto-text n) (string-append "$pc = " (number->string n) "; continue;"))

;; /**
;;  * The frame a suspended procedure saves, as a JavaScript expression: an
;;  * object made by the unit's constructor for the locals it saves
;;  * (`frame-constructor`).
;;  *
;;  * Not an object literal. V8 keeps statistics by the place each literal is
;;  * made, and allocates in the old generation what is made where most objects
;;  * have lived through a collection. Once the system has loaded, a frame saved
;;  * at a capture often has -- a collection comes while a continuation is
;;  * kept -- so V8 took the places saving frames for long-lived and allocated
;;  * every frame made there where only a full collection frees it: `ctak`,
;;  * `fibc` and `puzzle` ran 1.3-1.5 times as long as they do with no system
;;  * beneath. An object a constructor makes carries no such statistics.
;;  * @param {form} form - The emission.
;;  * @param {list} slots - The locals it saves, as JavaScript names.
;;  * @returns {string} The expression.
;;  */
(define (frame-object form slots)
  (let ((lazy (and (form-lazy-rest form) (js-local form (form-lazy-rest form)))))
    (string-append "new " (frame-constructor (form-unit form) slots) "("
                   (string-join (map (lambda (slot)
                                       ;; The frame holds the rest parameter as the list
                                       ;; the resumable form reads.
                                       (if (eq? slot lazy)
                                           (expr->string (rest-list form))
                                           (symbol->string slot)))
                                     slots)
                                ", ")
                   ")")))

;; /**
;;  * The name of a unit's constructor for frames that save some locals,
;;  * declared once for each set of locals a frame of the unit saves
;;  * (`frame-constructors`).
;;  * @param {unit} u - The unit.
;;  * @param {list} slots - The locals, as JavaScript names, in order.
;;  * @returns {string} The constructor's name, `$S` and its number.
;;  */
(define (frame-constructor u slots)
  (let ((shapes (unit-frame-shapes u)))
    (string-append "$S" (number->string
                          (cond ((member slots shapes) => (lambda (tail) (- (length tail) 1)))
                                (else (set-unit-frame-shapes! u (cons slots shapes))
                                      (length shapes)))))))

;; /**
;;  * The declarations of a unit's frame constructors, one for each set of
;;  * locals a frame of the unit saves, each storing what it is given.
;;  *
;;  * Functions, not classes: the unit's code declares them every time it
;;  * runs, and V8 makes a function's prototype only when it is first asked
;;  * for, where a class's is made with it. Declared as classes, the libraries'
;;  * two thousand added 7 ms to the command line's start; as functions, 2.
;;  * @param {unit} u - The unit, after its code has been generated.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (frame-constructors u)
  (let ((shapes (reverse (unit-frame-shapes u))))
    (map (lambda (slots i)
           (let ((names (map symbol->string slots)))
             (string-append "function $S" (number->string i) "("
                            (string-join names ", ") ") {"
                            (string-concatenate
                              (map (lambda (n) (string-append " this." n " = " n ";")) names))
                            " }")))
         shapes (iota (length shapes)))))

;; ---------------------------------------------------------------------------
;; Lines
;; ---------------------------------------------------------------------------
;;
;; A procedure is rendered as a list of items, each a line or a group of them:
;;
;;   string            a line
;;   (text . span)     a line the source map maps to `span`
;;   #(prefix items)   items, each line of them indented by `prefix`
;;   scoped-items      items in a block of the function they are in
;;   ranged-items      items that are a function, a factory or the unit
;;
;; The function, the factory and the unit around a procedure each wrap the
;; items inside rather than indenting every line again, and the unit's text is
;; written once, at the end (`render-items`), which also lists the span of
;; each line it writes, for the source map (`sourcemap.scm`), and the ranges
;; the scoped and ranged items make, for its scopes (`scopes.scm`).

;; /**
;;  * A statement's items: one line, but for the fast form's `if`, whose
;;  * branches are lines of their own, indented; in the block the statement is
;;  * in, if it is in one.
;;  * @param {form} form - The emission.
;;  * @param {list} st - The statement.
;;  * @returns {list}
;;  */
(define (statement-lines form st)
  (let ((lines (cond
                 ((eq? (car st) 'if)
                  (list (spanned (string-append "if (" (expr->string (cadr st))
                                                (if (boolean-test? form (cadr st)) ") {" " !== false) {"))
                                 (statement-span st))
                        (vector "  " (append-map (lambda (s) (statement-lines form s)) (caddr st)))
                        "} else {"
                        (vector "  " (append-map (lambda (s) (statement-lines form s)) (cadddr st)))
                        "}"))
                 ((eq? (car st) 'switch)
                  (append (list (spanned (string-append "switch (" (expr->string (cadr st)) ") {")
                                         (statement-span st)))
                          (append-map
                            (lambda (c)
                              (let* ((stmts (cdr c))
                                     (ends? (and (pair? stmts)
                                                 (memq (car (last stmts)) '(return tail break continue))))
                                     (body (append-map (lambda (s) (statement-lines form s)) stmts)))
                                (append (map (lambda (l) (string-append "  case " l ":")) (car c))
                                        (list "  {"
                                              (vector "    " (if ends? body (append body (list "break;"))))
                                              "  }"))))
                            (caddr st))
                          (list "  default: {"
                                (vector "    " (append-map (lambda (s) (statement-lines form s)) (cadddr st)))
                                "  }"
                                "}")))
                 (else (list (spanned (render-statement form st) (statement-span st))))))
        (scope (statement-scope st)))
    (if scope (list (make-scoped-items scope lines)) lines)))

;; /**
;;  * Whether an `if`'s test is a temporary the copy of a loop gave an inlined
;;  * comparison's value (`emit-inline!`): a JavaScript boolean, which the `if`
;;  * tests as it is rather than against `false`. They mean the same, since a
;;  * Scheme boolean is JavaScript's, but JavaScriptCore did not fuse a
;;  * comparison with a test of it against `false`, and ran `sum` in
;;  * benchmarks/r7rs/src twice as long so, in Safari as on the shell; V8 runs
;;  * both alike. Another expansion's value may not be a boolean: one guarded
;;  * on its primitive's binding calls whatever the name is bound to when it is
;;  * not.
;;  * @param {form} form - The emission.
;;  * @param {list} test - The test's expression.
;;  * @returns {boolean}
;;  */
(define (boolean-test? form test)
  (and (pair? test) (null? (cdr test)) (symbol? (car test))
       (memq (car test) (form-booleans form)) #t))

;; /**
;;  * A line, with its span if it has one.
;;  * @param {string} text - The line.
;;  * @param {object|boolean} span - Its span, or #f.
;;  * @returns {string|pair}
;;  */
(define (spanned text span) (if span (cons text span) text))

;; /**
;;  * What rendering items has written so far.
;;  * @property {string|boolean} text - The text, #f until the first line.
;;  * @property {list} spans - Each line's span, most recent first.
;;  * @property {integer} line - How many lines have been written.
;;  * @property {list} open - The ranges open, innermost first (`open-range`
;;  *   in scopes.scm).
;;  * @property {list} ranges - The outermost ranges finished, most recent
;;  *   first.
;;  * @property {original-scope|boolean|symbol} scope - The scope of the last
;;  *   line written, as `enter-scope` takes it, or `unknown` once a range has
;;  *   opened or closed since: most lines are in the scope of the line before,
;;  *   and need nothing opened or closed.
;;  */
(define-record-type rendering
  (make-rendering text spans line open ranges scope)
  rendering?
  (text rendering-text)
  (spans rendering-spans)
  (line rendering-line)
  (open rendering-open)
  (ranges rendering-ranges)
  (scope rendering-scope))

;; /**
;;  * Items as text, and the span of each line, in order: #f for a line with
;;  * none. The text is appended to line by line, which a JavaScript engine
;;  * does as a rope, joined once when the code is read; a string port, which
;;  * checks its port at each write, made rendering a unit a third dearer.
;;  * A scoped or ranged group's lines are rendered as any group's, and make no
;;  * range: a unit with scopes is rendered by `render-items-with-ranges`,
;;  * whose rendering of a line, a record where this conses a pair, made
;;  * generating every unit 4% dearer.
;;  * @param {list} items - The items.
;;  * @returns {list} (text spans ranges), the ranges none.
;;  */
(define (render-items items)
  ;; The accumulator is (text . spans), the text #f until the first line and
  ;; the spans most recent first.
  (define (add acc indent text span)
    (cons (if (car acc) (string-append (car acc) "\n" indent text) (string-append indent text))
          (cons span (cdr acc))))
  (define (walk items indent acc)
    (fold (lambda (item acc)
            (cond ((string? item) (add acc indent item #f))
                  ((pair? item) (add acc indent (car item) (cdr item)))
                  ((vector? item) (walk (vector-ref item 1) (string-append indent (vector-ref item 0)) acc))
                  (else (walk (group-items item) indent acc))))
          acc
          items))
  (let ((acc (walk items "" (cons #f '()))))
    (list (or (car acc) "") (reverse (cdr acc)) '())))

;; /**
;;  * `render-items`, with the ranges its scoped and ranged items make.
;;  * @param {list} items - The items.
;;  * @returns {list} (text spans ranges).
;;  */
(define (render-items-with-ranges items)
  (define (line r indent text span scope)
    (let ((r (if (eq? scope (rendering-scope r)) r (enter-scope r scope))))
      (make-rendering (if (rendering-text r)
                          (string-append (rendering-text r) "\n" indent text)
                          (string-append indent text))
                      (cons span (rendering-spans r)) (+ (rendering-line r) 1)
                      (rendering-open r) (rendering-ranges r) scope)))
  ;; `scope` is the innermost scope the lines are in, or #f for the scope of
  ;; the function they are in.
  (define (walk items indent scope r)
    (fold (lambda (item r)
            (cond ((string? item) (line r indent item #f scope))
                  ((pair? item) (line r indent (car item) (cdr item) scope))
                  ((vector? item) (walk (vector-ref item 1) (string-append indent (vector-ref item 0)) scope r))
                  ((scoped-items? item) (walk (scoped-items-items item) indent (scoped-items-scope item) r))
                  (else
                   (let* ((start (cons (rendering-line r) (+ (string-length indent) (ranged-items-column item))))
                          (inside (walk (ranged-items-items item) indent #f (open-ranged (enter-scope r #f) item start))))
                     (close-ranges inside (+ (open-blocks inside) (length (ranged-items-scopes item))))))))
          r
          items))
  (let ((r (walk items "" #f (make-rendering #f '() 0 '() '() 'unknown))))
    (list (or (rendering-text r) "") (reverse (rendering-spans r)) (reverse (rendering-ranges r)))))

;; /**
;;  * How many of the ranges open are blocks of the function they are in.
;;  * @param {rendering} r - The rendering.
;;  * @returns {integer}
;;  */
(define (open-blocks r)
  (length (take-while open-range-block? (rendering-open r))))

;; /**
;;  * The rendering with the ranges of a function, a factory or the unit
;;  * opened.
;;  * @param {rendering} r - The rendering.
;;  * @param {ranged-items} item - The items.
;;  * @param {pair} start - Where in the next line they begin, (line . column).
;;  * @returns {rendering}
;;  */
(define (open-ranged r item start)
  (let open ((scopes (ranged-items-scopes item)) (r r))
    (if (null? scopes)
        r
        (open (cdr scopes)
              (opening r (car scopes) (ranged-items-binder item)
                       (and (null? (cdr scopes)) (ranged-items-frame? item)) #f start)))))

;; /**
;;  * The rendering with a range opened.
;;  * @param {rendering} r - The rendering.
;;  * @param {original-scope} scope - The scope it is.
;;  * @param {procedure} binder - The JavaScript reading a local there.
;;  * @param {boolean} frame? - Whether it is a frame.
;;  * @param {boolean} block? - Whether it is a block of a function.
;;  * @param {pair} start - Where it begins, (line . column).
;;  * @returns {rendering}
;;  */
(define (opening r scope binder frame? block? start)
  (make-rendering (rendering-text r) (rendering-spans r) (rendering-line r)
                  (cons (make-open-range scope binder frame? block? start '()) (rendering-open r))
                  (rendering-ranges r) 'unknown))

;; /**
;;  * The rendering with the innermost ranges open closed, at the next line.
;;  * @param {rendering} r - The rendering.
;;  * @param {integer} n - How many.
;;  * @returns {rendering}
;;  */
(define (close-ranges r n)
  (if (zero? n)
      r
      (let* ((range (finished-range (car (rendering-open r)) (rendering-line r)))
             (outer (cdr (rendering-open r))))
        (close-ranges
          (make-rendering (rendering-text r) (rendering-spans r) (rendering-line r)
                          (if (null? outer) '() (cons (open-range-adding (car outer) range) (cdr outer)))
                          (if (null? outer) (cons range (rendering-ranges r)) (rendering-ranges r))
                          'unknown)
          (- n 1)))))

;; /**
;;  * The rendering with the blocks open those a line in a scope is in: those
;;  * of the blocks open it is still in kept, the others closed, and those it
;;  * enters opened, each with the function's binder.
;;  * @param {rendering} r - The rendering.
;;  * @param {original-scope|boolean} scope - The line's innermost scope, or
;;  *   #f for the function's.
;;  * @returns {rendering}
;;  */
(define (enter-scope r scope)
  (let* ((open (rendering-open r))
         (blocks (reverse (take-while open-range-block? open)))
         (function (find (lambda (o) (not (open-range-block? o))) open))
         (wanted (if function (blocks-between scope (open-range-scope function)) '()))
         (kept (let count ((blocks blocks) (wanted wanted) (n 0))
                 (if (and (pair? blocks) (pair? wanted) (eq? (open-range-scope (car blocks)) (car wanted)))
                     (count (cdr blocks) (cdr wanted) (+ n 1))
                     n))))
    (fold (lambda (block r) (opening r block (open-range-binder function) #f #t (cons (rendering-line r) 0)))
          (close-ranges r (- (length blocks) kept))
          (drop wanted kept))))

;; ---------------------------------------------------------------------------
;; The unit
;; ---------------------------------------------------------------------------

;; /**
;;  * What every procedure in one compilation unit shares: the lifting plan,
;;  * how each global is reached -- each a library's own binding, by the key
;;  * the lowering gave it, from the library's environment (`library-global-key`
;;  * in ir.scm) -- the constant pool, the factories emitted so
;;  * far, where each call site resumes, the runtime values its code names
;;  * (see `runtime`), each of its functions' locals' names (see
;;  * `function-names`), whether each procedure its code makes can be made
;;  * an interpreted closure again (see `way-back`), the scopes of its
;;  * Scheme, or #f if its source map is to have none (see scopes.scm), and its
;;  * globals that hold a record's constructor, predicate, accessor or
;;  * modifier, as (global kind . what) (see "Records").
;;  *
;;  * A call site's resume block and saved locals are decided by the twin,
;;  * which is generated first, and read by the fast form, which has to spill
;;  * into exactly the frame the twin restores.
;;  */
(define-record-type unit
  (make-unit plan globals library-globals global-indices guarded fixed constants factories emitted sites
             runtime names ways-back? source-scopes records unbacked? frame-shapes late assigned)
  unit?
  (plan unit-plan)
  (globals unit-globals)
  (library-globals unit-library-globals)
  (global-indices unit-global-indices)
  (guarded unit-guarded)
  (fixed unit-fixed)
  (constants unit-constants set-unit-constants!)
  (factories unit-factories set-unit-factories!)
  (emitted unit-emitted set-unit-emitted!)
  ;; The number each fast form gave each of its suspension points, by the
  ;; call or capture node, which the twin resumes it at (`note-fast-sites!`).
  (sites unit-sites)
  (runtime unit-runtime set-unit-runtime!)
  (names unit-names)
  (ways-back? unit-ways-back?)
  (source-scopes unit-source-scopes)
  (records unit-records)
  ;; Whether a procedure of code generated with ways back to fall back by
  ;; was left without one, having no lambda to make a closure of.
  (unbacked? unit-unbacked? set-unit-unbacked!)
  ;; Each set of locals a frame of the unit saves, the latest first, which
  ;; numbers its constructor (see `frame-constructor`).
  (frame-shapes unit-frame-shapes set-unit-frame-shapes!)
  ;; The unit's procedures whose resumable forms are made when first needed,
  ;; or #f if it makes them with their fast forms (see "Resumable forms made
  ;; when first needed").
  (late unit-late)
  ;; The globals the unit assigns, each through a function made on its first
  ;; assignment (`global-accessors`).
  (assigned unit-assigned))

;; /**
;;  * The local name generated code knows a runtime value by, noted as one its
;;  * unit uses, so that the unit declares it (see `runtime-prelude`). Every
;;  * piece of generated code that names a runtime value names it through this.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The value's local name, one of `runtime-constants`.
;;  * @returns {string} The name, as text.
;;  */
(define (runtime form name)
  (unit-runtime-name (form-unit form) name))

;; /**
;;  * The local naming a runtime value, for code a unit generates outside its
;;  * forms (`runtime`).
;;  * @param {unit} u - The unit.
;;  * @param {symbol} name - The local, from `runtime-constants`.
;;  * @returns {string} The local's name.
;;  */
(define (unit-runtime-name u name)
  (if (not (memq name (unit-runtime u)))
      (set-unit-runtime! u (cons name (unit-runtime u))))
  (symbol->string name))

;; /**
;;  * The globals the lowering itself introduces, which are the runtime's
;;  * procedures whatever the environment binds under their names
;;  * (`lower-call-with-values`, `lower-values-in-place` and
;;  * `receiver-binding` in ir.scm), each with what reads it. `%value-at` is
;;  * not among them: it is never read, only emitted inline
;;  * (`emit-value-read!`).
;;  */
(define runtime-globals
  '((%apply . "R.applyProcedure") (%values->list . "R.valuesToList")
    (%call-with-values-argument . "R.callWithValuesArgument")
    (%single-value . "R.singleValue") (%spread-values . "R.spreadValues")
    (%values-from . "R.valuesFrom")
    (%this-at . "R.thisAt") (%this-of . "R.thisOf")))

;; /**
;;  * The JavaScript expression that reads a global: the value of its cell
;;  * `C`, or, while that is `null` or `undefined`, its resolver `G`'s answer.
;;  * `C` starts as `R.UNRESOLVED`, whose value is `undefined`, so the first
;;  * read goes to `G`, which finds the cell and keeps it in `C`
;;  * (`global-accessors`). A global holding `'()` (`null`) or `undefined`
;;  * goes to `G` at every read, which then returns `C`'s value without
;;  * finding the cell again.
;;  *
;;  * Two other forms that also keep such a global from being looked up again
;;  * were slower on every other global, `C` starting as `null` in each:
;;  * `(C ? C.v : G())` made calls through globals 1.08-1.42 times slower
;;  * (`takl`, `puzzle`, `fib`, `tak`), and `(C ?? G()).v`, `G` answering the
;;  * cell, a chain of ten tail calls 1.18 times slower and `takl` 1.07. This
;;  * form is level with the one before them, whose `G` found the cell again
;;  * at every read of a global holding `'()`. See `R.globalCell` for why a
;;  * global is read through a cell. One the lowering introduced is read from
;;  * the runtime (`runtime-globals`).
;;  * @param {unit} u - The unit.
;;  * @param {symbol} name - The global.
;;  * @returns {string} The expression.
;;  */
(define (global-read u name)
  (cond ((assq name runtime-globals) => cdr)
        (else (let ((i (global-index u name)))
                (string-append "(C" i ".v ?? G" i "())")))))

;; /**
;;  * A global's position in the unit's list, which numbers its accessor.
;;  * @param {unit} u - The unit.
;;  * @param {symbol} name - The global.
;;  * @returns {string} The position, as text.
;;  */
(define (global-index u name)
  (or (weak-table-ref (unit-global-indices u) name)
      (error "emit: not a global of this unit" name)))

;; /**
;;  * Each of some globals' positions in their list, as text, for
;;  * `global-index`: a global is read wherever the code names it, and finding
;;  * it in the list each time grew with the square of the globals.
;;  * @param {list} globals - The globals, as symbols.
;;  * @returns {weak-table} Each global's position.
;;  */
(define (global-indices globals)
  (let ((table (make-weak-table)))
    (for-each (lambda (g i) (weak-table-set! table g (number->string i)))
              globals (iota (length globals)))
    table))

;; /**
;;  * A value that survived to compile time, as a JavaScript expression.
;;  *
;;  * Only immediates are written inline. Pairs, symbols, vectors and the like
;;  * go into the constant pool: they have identity `eq?` can observe, so
;;  * re-creating them per evaluation would be wrong as well as slow.
;;  *
;;  * @param {unit} u - The unit, holding the pool.
;;  * @param {*} v - The value.
;;  * @returns {string} A JavaScript expression.
;;  */
(define (constant u v)
  (cond ((null? v) "null")
        ((js-undefined? v) "undefined")
        ((eq? v #t) "true")
        ((eq? v #f) "false")
        ;; An exact integer is a JavaScript number in the safe range, a BigInt
        ;; beyond it; an inexact real a number unless its value is an integer,
        ;; when it is boxed, and goes into the pool
        ;; (src/core/interpreter/number_representation.js).
        ((exact-integer? v)
         (if (<= (abs v) 9007199254740991)
             (number->string v)
             (string-append (number->string v) "n")))
        ((and (real? v) (inexact? v) (not (integer? v))) (js-number v))
        ((string? v) (js-string v))
        (else
         (let ((index (length (unit-constants u))))
           (set-unit-constants! u (cons v (unit-constants u)))
           (string-append "K[" (number->string index) "]")))))

;; ---------------------------------------------------------------------------
;; One emission of one procedure
;; ---------------------------------------------------------------------------

;; /**
;;  * The state of one emission -- one form of one procedure.
;;  *
;;  * Each emission counts its temporaries from zero, the two forms of the same
;;  * procedure included. That is the point: they must arrive at the same name
;;  * for the same value, and they only do if neither inherits a count.
;;  *
;;  * `out` is the statements so far, most recent first -- in the twin, those of
;;  * the current block. `declared` is every local the emission introduced, most
;;  * recent first. `loop-targets` is the stack of loops a looping call can jump
;;  * to. `blocks` holds the twin's finished blocks by number, and `sites` its
;;  * suspension points with the block each resumes at. `span` is the source
;;  * span of the call being emitted, which each statement emitted meanwhile is
;;  * noted as coming from (`emit!`), or #f; `placing` is the span the next
;;  * statement is to be placed at instead, the first of a node's code, or #f
;;  * (`with-node-placed`). `scope` is the innermost scope of the Scheme the
;;  * code being emitted is in, below the procedure's own, or #f
;;  * (`with-scope-of`). `lazy-rest` is the procedure's rest parameter, where
;;  * the fast form makes it a list only where it must, or #f (see "A rest
;;  * parameter"). `unshared` is how many temporaries the fast form took for
;;  * code the resumable form has none of, named apart (`unshared-temp!`). `doubles` is
;;  * the locals that hold raw doubles where the emission is, and `smalls` those
;;  * that hold small integers, inside the copy of a loop run on them (see
;;  * "Loops on raw doubles and small integers"). `reals` is the doubles the copy holds of locals bound
;;  * outside it, each with the variable it holds it in, and `own` the variables of its own it holds
;;  * the rest in, each with its local (`copy-variable!`); `booleans` the temporaries in it that hold
;;  * an inlined comparison's value, a JavaScript boolean (`boolean-test?`). `exit` is how a path that ends here leaves, inside the
;;  * body of a loop placed where its value is wanted: (temporary . statement),
;;  * the temporary that takes the loop's value and the statement that leaves
;;  * the loop; #f where such a path returns (`emit-return!`).
;;  */
(define-record-type form
  (make-form name ir unit mode path counter labels loops loop-targets declared
             out blocks block-count current sites frames depth span placing scope lazy-rest unshared doubles
             smalls reals own booleans exit)
  form?
  (name form-name)
  (ir form-ir)
  (unit form-unit)
  (mode form-mode)
  (path form-path)
  (counter form-counter set-form-counter!)
  (labels form-labels set-form-labels!)
  (loops form-loops set-form-loops!)
  (loop-targets form-loop-targets set-form-loop-targets!)
  (declared form-declared set-form-declared!)
  (out form-out set-form-out!)
  (blocks form-blocks set-form-blocks!)
  (block-count form-block-count set-form-block-count!)
  (current form-current set-form-current!)
  (sites form-sites set-form-sites!)
  (frames form-frames set-form-frames!)
  (depth form-depth set-form-depth!)
  (span form-span set-form-span!)
  (placing form-placing set-form-placing!)
  (scope form-scope set-form-scope!)
  (lazy-rest form-lazy-rest)
  (unshared form-unshared set-form-unshared!)
  (doubles form-doubles set-form-doubles!)
  (smalls form-smalls set-form-smalls!)
  (reals form-reals set-form-reals!)
  (own form-own set-form-own!)
  (booleans form-booleans set-form-booleans!)
  (exit form-exit set-form-exit!))

;; /**
;;  * A fresh emission of a procedure.
;;  * @param {string} name - The JavaScript function's name.
;;  * @param {list} ir - The procedure's lambda IR node.
;;  * @param {unit} u - The unit.
;;  * @param {symbol} mode - 'fast or 'twin.
;;  * @param {string} path - Where the procedure sits in the tree of procedures.
;;  * @returns {form} The emission.
;;  */
(define (new-form name ir u mode path)
  (make-form name ir u mode path 0 0 #f '() '() '() '() 1 0 '() '() #f #f #f #f
             (and (eq? mode 'fast) (lazy-rest ir (unit-plan u))) 0 '() '() '() '() '() #f))

(define (twin? form) (eq? (form-mode form) 'twin))

;; /**
;;  * Whether the emission is inside the copy of a loop run on raw doubles or
;;  * small integers, which only the fast form has.
;;  * @param {form} form - The emission.
;;  * @returns {boolean}
;;  */
(define (in-loop-copy? form)
  (or (pair? (form-doubles form)) (pair? (form-smalls form))))
(define (plan-of form) (unit-plan (form-unit form)))

;; /**
;;  * The source span each statement was emitted from: the node's whose code it
;;  * begins (`form-placing`), or the call's it was emitted while (`form-span`).
;;  * It is what the line the statement renders to maps to in the source map
;;  * (`sourcemap.scm`). Kept beside the statements rather
;;  * than in them, since every reader of a statement -- liveness, the blocks of
;;  * the resumable form, rendering -- would otherwise have to step over it.
;;  */
(define statement-spans (make-weak-table))

;; /**
;;  * The source span a statement was emitted from, or #f.
;;  * @param {list} st - The statement.
;;  * @returns {object|boolean}
;;  */
(define (statement-span st) (weak-table-ref statement-spans st))

;; /**
;;  * The innermost scope of the Scheme each statement was emitted in, below
;;  * its procedure's (`form-scope`), which the lines it renders to are in. Kept
;;  * beside the statements, as their spans are.
;;  */
(define statement-scopes (make-weak-table))

;; /**
;;  * The scope a statement was emitted in, below its procedure's, or #f.
;;  * @param {list} st - The statement.
;;  * @returns {original-scope|boolean}
;;  */
(define (statement-scope st) (weak-table-ref statement-scopes st))

;; /**
;;  * Appends a statement to the emission, noting the span it comes from: the
;;  * node's whose code it is the first of, or else the call's it is emitted
;;  * while. A fixed line, a closing brace or a label, is no node's code. It
;;  * notes the scope it is emitted in, too.
;;  * @param {form} form - The emission.
;;  * @param {list} st - The statement.
;;  * @returns {unspecified}
;;  */
(define (emit! form st)
  (let ((placing (and (not (memq (car st) '(text open-loop open-block close break continue))) (form-placing form))))
    (if placing (set-form-placing! form #f))
    (let ((span (or placing (form-span form))))
      (if span (weak-table-set! statement-spans st span) #f)))
  (if (form-scope form) (weak-table-set! statement-scopes st (form-scope form)))
  (set-form-out! form (cons st (form-out form))))

;; /**
;;  * Emits a node, placing the first statement of its code at its span, if it
;;  * has one. A node inside it with a span, whose code comes first, takes that
;;  * place, and the rest of the node's code -- the `if` after its test's call,
;;  * a binding after its value's -- is placed as the code around it is: a
;;  * debugger, stepping from the inner node to a line placed at the outer
;;  * node's start, would seem to step back. A node that emits no statement,
;;  * a constant written into its parent's, leaves the place to its parent.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {procedure} emit - Emits it, and returns what it returns.
;;  * @returns {*} What `emit` returns.
;;  */
(define (with-node-placed form node emit)
  (let ((span (node-span node)))
    (if (not span)
        (emit)
        (let ((outer (form-placing form)))
          (set-form-placing! form span)
          (let ((result (emit)))
            (if (eq? (form-placing form) span) (set-form-placing! form outer))
            result)))))

;; /**
;;  * Emits a call node with its source span as the emission's, so that the
;;  * statements it makes are noted as coming from it; a call with none leaves
;;  * the span of the call it is in, and its first statement may begin the
;;  * node it is in (`with-node-placed`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @param {procedure} emit - Emits it, and returns what it returns.
;;  * @returns {*} What `emit` returns.
;;  */
(define (with-call-span form node emit)
  (let ((span (call-span node)))
    (if (not span)
        (emit)
        (let ((outer (form-span form)))
          (set-form-span! form span)
          ;; The call's code comes first in any node it begins.
          (set-form-placing! form #f)
          (let ((result (emit)))
            (set-form-span! form outer)
            result)))))

;; /**
;;  * Emits code with the scope a node makes, if it makes one, as the scope it
;;  * is in (`form-scope`): a `let`'s or `letrec`'s body, an inline loop's.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The node.
;;  * @param {procedure} emit - Emits the code, and returns what it returns.
;;  * @returns {*} What `emit` returns.
;;  */
(define (with-scope-of form node emit)
  (let ((scope (scope-of-node (unit-source-scopes (form-unit form)) node)))
    (if (not scope)
        (emit)
        (let ((outer (form-scope form)))
          (set-form-scope! form scope)
          (let ((result (emit)))
            (set-form-scope! form outer)
            result)))))

;; /**
;;  * Records a local as introduced by this emission, keeping first-seen order.
;;  * @param {form} form - The emission.
;;  * @param {symbol} sym - The local.
;;  * @returns {unspecified}
;;  */
(define (declare! form sym)
  (if (not (memq sym (form-declared form)))
      (set-form-declared! form (cons sym (form-declared form)))))

;; /**
;;  * Takes the next number from the emission's counter, which names both
;;  * temporaries and nested procedures.
;;  * @param {form} form - The emission.
;;  * @returns {integer} The number.
;;  */
(define (next-number! form)
  (let ((n (form-counter form)))
    (set-form-counter! form (+ n 1))
    n))

;; /**
;;  * A fresh temporary. It is declared without `declare!`'s search of what the
;;  * emission has declared, which cannot hold it: its number is new to the
;;  * emission, and only temporaries are named `$t` and `$u`. Inside the copy of
;;  * a loop run on raw doubles or small integers it is one of the fast form's
;;  * alone (`unshared-temp!`).
;;  * @param {form} form - The emission.
;;  * @returns {symbol} Its name.
;;  */
(define (temp! form)
  (if (in-loop-copy? form)
      (unshared-temp! form)
      (let ((sym (string->symbol (string-append "$t" (number->string (next-number! form))))))
        (set-form-declared! form (cons sym (form-declared form)))
        sym)))

;; /**
;;  * A fresh temporary for code the resumable form has none of -- the copy of
;;  * a loop on raw doubles or small integers, which only the fast form runs --
;;  * named `$u` and numbered apart. A frame the fast form saves the resumable
;;  * form restores by name,
;;  * so both must number the temporaries they share alike; numbered with them,
;;  * these put every temporary after the loop out by as many, which code in
;;  * the other arm of an `if` around the loop then saved under the wrong names.
;;  * @param {form} form - The fast form's emission.
;;  * @returns {symbol} Its name.
;;  */
(define (unshared-temp! form)
  (let ((sym (string->symbol (string-append "$u" (number->string (form-unshared form))))))
    (set-form-unshared! form (+ (form-unshared form) 1))
    (set-form-declared! form (cons sym (form-declared form)))
    sym))

;; /**
;;  * A variable of the copy of a loop's own, for a local the copy holds as a
;;  * raw double or a small integer: named as the local is, with a suffix --
;;  * `i_small`, `x_double` -- or the first of that with a further suffix that
;;  * is not yet taken, so that a debugger shows what it holds. JavaScriptCore
;;  * predicts a variable's type from every use of it, so a variable the copy
;;  * shared with the ordinary loop, which holds the same local boxed or as any
;;  * exact integer, was taken for either there: the copy's test at the head of
;;  * an iteration made `sum` in benchmarks/r7rs/src 3.2 times as long wherever
;;  * JavaScriptCore inlined the loop into its caller, in Safari as on the
;;  * shell. The resumable form has no copy, and so none of these.
;;  * @param {form} form - The emission.
;;  * @param {symbol} local - The local.
;;  * @param {string} suffix - `"_small"` or `"_double"`.
;;  * @returns {string} The variable's name.
;;  */
(define (copy-variable! form local suffix)
  (let* ((names (function-names (form-unit form) (form-ir form)))
         (name (untaken-name names (string-append (local-name names local) suffix))))
    (weak-table-set! (local-names-taken names) (string->symbol name) #t)
    (declare! form (string->symbol name))
    name))

;; /**
;;  * A fresh temporary that one expression writes and then reads, with no call
;;  * between that could suspend the procedure, so that no frame ever needs it.
;;  * It is text in the expression rather than a local: liveness sees no write
;;  * inside an expression, so as a local it would be live, and saved, at every
;;  * call before it -- in a loop, at every call in every arm.
;;  * @param {form} form - The emission.
;;  * @returns {string} Its name.
;;  */
(define (scratch! form) (symbol->string (temp! form)))

;; /**
;;  * The name and position of the next procedure nested directly in this one.
;;  * The name spells out where it sits -- `$fn2_0` is the first inside the
;;  * third inside the outermost -- which makes it unique in the unit without a
;;  * shared counter. It must be: a procedure refers to its own resumable form
;;  * by name, and a nested name that collided with its parent's would shadow it.
;;  * @param {form} form - The emission.
;;  * @returns {pair} (name . path).
;;  */
(define (nested-name! form)
  (let* ((index (number->string (next-number! form)))
         (path (if (string=? (form-path form) "") index
                   (string-append (form-path form) "_" index))))
    (cons (string-append "$fn" path) path)))

;; /**
;;  * The statements a thunk emits, collected apart from the emission's own and
;;  * returned in order. The fast form emits the branches of a JavaScript `if`
;;  * this way.
;;  * @param {form} form - The emission.
;;  * @param {procedure} thunk - Emits the statements.
;;  * @returns {list} The statements.
;;  */
(define (collect-statements form thunk)
  (let ((saved (form-out form))
        (placing (form-placing form)))
    ;; The statement the collected ones go into, emitted after them, is what
    ;; begins the node being placed, if any is.
    (set-form-out! form '())
    (set-form-placing! form #f)
    (thunk)
    (let ((collected (reverse (form-out form))))
      (set-form-out! form saved)
      (set-form-placing! form placing)
      collected)))

;; --- Locals ----------------------------------------------------------------

(define (boxed-local? form name) (boxed? (plan-of form) name))

;; /**
;;  * An expression reading a local; a boxed one is read through its box, and a
;;  * rest parameter not yet made a list is made one (`rest-list`).
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed local.
;;  * @returns {list} The expression.
;;  */
(define (read-local form name)
  (cond ((boxed-local? form name) (js (js-local form name) "[0]"))
        ((eq? name (form-lazy-rest form)) (rest-list form))
        (else (js (js-local form name)))))

;; /**
;;  * The statement binding a local to its first value. A boxed local's box is
;;  * made here, so every reader -- a closure, a resumed frame -- reaches it.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - A renamed local.
;;  * @param {list} value - Its value.
;;  * @returns {list} The statement.
;;  */
(define (bind-local form name value)
  (declare! form (js-local form name))
  (list 'assign (js (js-local form name))
        (if (boxed-local? form name) (js "[" value "]") value)))

;; /**
;;  * Makes the boxes for the internal definitions in a body, before any of it
;;  * runs. A procedure defined earlier in a body can refer to one defined later,
;;  * so it has to be handed something that will hold that procedure once the
;;  * later definition runs. Only names some nested procedure refers to are
;;  * boxed, so an ordinary internal helper stays a plain variable. A loop that
;;  * stands for a fresh call makes them again each iteration.
;;  * @param {form} form - The emission.
;;  * @param {list} body - The body.
;;  * @returns {unspecified}
;;  */
(define (emit-define-boxes! form body)
  (for-each (lambda (def)
              (let ((name (cadr def)))
                (if (boxed-local? form name)
                    (begin (declare! form (js-local form name))
                           (emit! form (list 'assign (js (js-local form name)) (js "[undefined]")))))))
            (definitions-in body)))

;; /**
;;  * The internal definitions in a procedure's own body -- in any branch, but
;;  * not inside a nested procedure, which makes its own.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The `define` nodes.
;;  */
(define (definitions-in node)
  (case (car node)
    ((lambda) '())
    ((define) (cons node (definitions-in (caddr node))))
    (else (append-map definitions-in (ir-children node)))))

;; ---------------------------------------------------------------------------
;; Expressions
;; ---------------------------------------------------------------------------

;; /**
;;  * Emits an IR node whose value is wanted, returning an expression for it,
;;  * its code placed at its span (`with-node-placed`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-value! form node)
  (with-node-placed form node (lambda () (emit-value-of! form node))))

;; /**
;;  * Emits an IR node whose value is wanted (`emit-value!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-value-of! form node)
  (case (car node)
    ((const) (js (constant (form-unit form) (cadr node))))
    ((local) (if (memq (cadr node) (form-doubles form))
                 (js "R.inexactReal(" (js-local form (cadr node)) ")")
                 (read-local form (cadr node))))
    ;; Read through its cell on every reference, because a top-level binding
    ;; can be redefined after this code was compiled -- by the REPL running it,
    ;; for one.
    ((global) (js (global-read (form-unit form) (cadr node))))
    ((lambda) (emit-closure! form node))
    ((set) (emit-assignment! form node))
    ((define) (emit-definition! form node))
    ((seq) (fold (lambda (expr last) (emit-value! form expr)) (js "undefined") (cadr node)))
    ((if) (if (twin? form) (emit-twin-value-if! form node) (emit-value-if! form node)))
    ;; A `let`'s body, and a `letrec`'s bindings and body, are in its block.
    ((let)
     (declare! form (js-local form (cadr node)))
     (if (double-let? form node)
         (with-double form (cadr node) (caddr node)
           (lambda () (with-scope-of form node (lambda () (emit-value! form (cadddr node))))))
         (let ((init (emit-value! form (caddr node))))
           (emit! form (bind-local form (cadr node) init))
           (with-scope-of form node (lambda () (emit-value! form (cadddr node)))))))
    ((letrec)
     (cond ((letrec-placed? node)
            (let ((result (temp! form)))
              (emit-inline-loop! form node result)
              (js result)))
           ((letrec-lifted? node) (emit-lifted-loop! form node))
           (else
            (with-scope-of form node
              (lambda ()
                (emit-letrec-bindings! form node)
                (emit-value! form (cadddr node)))))))
    ((capture) (emit-capture! form node))
    ((escape) (emit-escape! form node))
    ((call) (with-call-span form node (lambda () (or (emit-inline! form node) (emit-call! form node)))))
    (else (error "emit: cannot emit IR node" (car node)))))

;; /**
;;  * Emits operands, left to right, each settled before any after it can
;;  * change what it reads.
;;  *
;;  * A call's value is a statement and a temporary, but a global read, a boxed
;;  * local's read or a sequence's last expression is an expression, written into
;;  * the call that uses it -- and so evaluated after every operand to its right.
;;  * If one of those assigns what it reads, the operand sees the new value:
;;  * `(list g (f))`, with `f` assigning `g`, was `(5 10)` compiled where the
;;  * interpreter says `(0 10)`. R7RS leaves the order unspecified, so both are
;;  * Scheme; but the interpreter is the reference semantics, and a program that
;;  * depended on the order would change its answer when compiled. So such an
;;  * operand goes into a temporary first, when an operand after it could have
;;  * an effect at all -- anything but a literal, a variable or a lambda. A
;;  * literal and an unassigned local are left alone, since nothing can change
;;  * them.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} nodes - The operands' IR nodes, in order.
;;  * @returns {list} Their expressions.
;;  */
(define (emit-operands! form nodes)
  (let loop ((nodes nodes) (acc '()))
    (if (null? nodes)
        (reverse acc)
        (let ((expr (emit-value! form (car nodes))))
          (loop (cdr nodes)
                (cons (if (and (not (repeatable? expr)) (any effectful? (cdr nodes)))
                          (let ((t (temp! form)))
                            (emit! form (list 'assign (js t) expr))
                            (js t))
                          expr)
                      acc))))))

;; /**
;;  * Whether evaluating an IR node could change what another reads: anything
;;  * but a literal, a variable read or the making of a procedure.
;;  * @param {list} node - The node.
;;  * @returns {boolean}
;;  */
(define (effectful? node)
  (not (memq (car node) '(const local global lambda))))

;; /**
;;  * Creates a nested procedure by calling its factory with its free variables.
;;  *
;;  * One with none is made once, the first time it is needed, and the same
;;  * procedure given each time after: every procedure its factory makes
;;  * would do the same, so making another each time the code runs -- a
;;  * lambda written in a loop, or in a procedure called often -- only costs
;;  * the allocation, which R7RS leaves an implementation free to skip, since
;;  * whether two such procedures are `eqv?` is unspecified (6.1). It is kept
;;  * on the factory, which the unit's resumable forms share, made with it or
;;  * later (`late-twin-code`).
;;  * @param {form} form - The emission.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} The expression holding the procedure.
;;  */
(define (emit-closure! form lam)
  (let* ((named (nested-name! form))
         (factory (factory-for! (form-unit form) (car named) (cdr named) lam))
         (args (map (lambda (v) (js-local form v)) (plan-free-of (plan-of form) lam)))
         (result (temp! form)))
    (emit! form (list 'assign (js result)
                      (if (null? args)
                          (js "(" factory ".$one ??= " factory "())")
                          (js factory "(" (join-exprs (map js args) ", ") ")"))))
    (js result)))

;; /**
;;  * Emits a call to a lifted value-position loop (`inline-loop?` in ir.scm).
;;  * Evaluates the entry arguments left to right, then calls the flat unit-level
;;  * helper directly with its free variables followed by the entry arguments.
;;  * When the helper can suspend or return a pending tail call, the call site
;;  * records stack room and ends as a call does (`settle-call!`); a
;;  * pure helper is called directly with none of that protocol.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `letrec` IR node marked `lifted`.
;;  * @returns {list} The expression holding the loop's value.
;;  */
(define (emit-lifted-loop! form node)
  (let* ((lam (car (caddr node)))
         (entries (caddr (cadddr node)))
         (entry (emit-operands! form entries))
         (named (nested-name! form))
         (helper (lifted-loop-for! (form-unit form) (car named) (cdr named) lam))
         (free (map (lambda (v) (js (js-local form v))) (plan-free-of (plan-of form) lam)))
         (arglist (join-exprs (append free entry) ", "))
         (result (temp! form)))
    (if (weak-table-ref lifted-suspends lam)
        (begin
          (set-form-depth! form 'call)
          (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;")))
          (emit! form (list 'assign (js result) (js helper "(" arglist ")")))
          (settle-call! form node result))
        (emit! form (list 'assign (js result) (js helper "(" arglist ")"))))
    (js result)))

;; /**
;;  * Expressions joined by a separator, as one expression.
;;  * @param {list} exprs - The expressions.
;;  * @param {string} separator - The separator.
;;  * @returns {list} The expression.
;;  */
(define (join-exprs exprs separator)
  (if (null? exprs)
      '()
      (fold (lambda (e acc) (js acc separator e)) (car exprs) (cdr exprs))))

;; /**
;;  * Emits `set!`, whose value is unspecified. A global is assigned through
;;  * its assigner, made on the first assignment and kept by the unit
;;  * (`global-accessors`), which finds the frame holding it and its cell once
;;  * rather than on every assignment.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `set` IR node.
;;  * @returns {list} The expression for its value.
;;  */
(define (emit-assignment! form node)
  (let* ((value (emit-value! form (cadddr node)))
         (name (cadr node))
         (u (form-unit form)))
    (emit! form (if (caddr node)
                    (list 'assign (read-local form name) value)
                    (let ((i (global-index u name)))
                      (list 'eval (js "(S" i " ?? A" i "())(" value ")")))))
    (js "undefined")))

;; /**
;;  * The globals a unit assigns.
;;  * @param {list} ir - The unit's top-level lambda IR node.
;;  * @returns {list} The globals, as symbols, each once.
;;  */
(define (assigned-globals ir)
  (delete-duplicates (filter-map (lambda (node) (and (not (caddr node)) (cadr node)))
                                 (ir-find (tagged? 'set) ir))
                     eq?))

;; /**
;;  * Emits an internal definition. A boxed name's box already exists -- made
;;  * at the head of the body, since something defined earlier may hold it --
;;  * so the definition fills it rather than making one.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `define` IR node.
;;  * @returns {list} The expression for its value.
;;  */
(define (emit-definition! form node)
  (let ((name (cadr node)))
    (if (boxed-local? form name)
        (begin
          (declare! form (js-local form name))
          (let ((value (emit-value! form (caddr node))))
            (emit! form (list 'assign (js (js-local form name) "[0]") value))))
        (let ((value (emit-value! form (caddr node))))
          (emit! form (bind-local form name value))))
    (js "undefined")))

;; /**
;;  * Emits a `letrec` group's bindings.
;;  *
;;  * Every name is declared, and every boxed name's box made, before any
;;  * initializer, so an initializer can refer to a sibling in either order: a
;;  * name a sibling refers to is boxed exactly so that the sibling, built first,
;;  * can be handed something that will hold it later. Every initializer is a
;;  * lambda, so their order is unobservable.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-letrec-bindings! form node)
  (let ((names (cadr node)))
    (for-each (lambda (name) (declare! form (js-local form name))) names)
    (for-each (lambda (name)
                (if (boxed-local? form name)
                    (emit! form (list 'assign (js (js-local form name)) (js "[undefined]")))))
              names)
    (for-each (lambda (name init)
                (let ((value (emit-value! form init)))
                  (emit! form (list 'assign
                                    (if (boxed-local? form name)
                                        (js (js-local form name) "[0]")
                                        (js (js-local form name)))
                                    value))))
              names (caddr node))))

;; /**
;;  * Emits an `if` whose value is wanted, in the fast form: a JavaScript `if`
;;  * assigning a temporary in each branch.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {list} The expression holding its value.
;;  */
;; ---------------------------------------------------------------------------
;; Case dispatch: switch jump tables, character code-point ranges & disjunctions
;; ---------------------------------------------------------------------------
;;
;; R7RS `case` expands in `(scheme control)` into a nested chain of `if`s whose
;; tests are disjunctions of `(eqv? key 'datum)` on the same immutable local
;; `key`. When `eqv?` is a fixed primitive in this unit and every datum tests
;; by identity (`eqv-by-identity?`):
;;   - Character dispatches emit either a compact code-point range test (for a
;;     single contiguous clause such as `#\0..#\9`) or `switch (k instanceof
;;     R.Char ? k.codePoint : -1)` with integer labels (compiling to a single
;;     V8 jump table with zero body duplication).
;;   - Exact 32-bit integer dispatches emit `switch (typeof k === 'number' ? k
;;     : NaN)` with integer labels (rejecting boxed `Flonum`s and `BigInt`s).
;;   - Large symbol dispatches (>= 24 datums) emit a unit-level `Map` from
;;     interned symbol to dense clause index followed by an integer `switch` in
;;     the fast form, and `switch (k)` against `K[i]` in the resumable twin.
;;   - Smaller multi-datum `eqv?` tests collapse their nested test `if`s into a
;;     single `||` expression with no intermediate temporaries.

;; /**
;;  * Matches `(call (global eqv?) (a b))` where `eqv?` is a fixed primitive in
;;  * `u`, one operand is an unboxed local `(var k)`, and the other is a constant
;;  * satisfying `eqv-by-identity?`.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - An IR node.
;;  * @returns {pair|boolean} `(local-sym . datum)` or #f.
;;  */
(define (eqv-datum-test u node)
  (and (eq? (car node) 'call)
       (let ((fn (cadr node))
             (args (caddr node)))
         (and (= (length args) 2)
              (eq? (guarded-primitive u fn) 'eqv?)
              (not (primitive-guard u (cadr fn)))
              (let ((a (car args)) (b (cadr args)))
                (cond ((and (eq? (car a) 'local) (eqv-by-identity? b)) (cons (cadr a) (cadr b)))
                      ((and (eq? (car b) 'local) (eqv-by-identity? a)) (cons (cadr b) (cadr a)))
                      (else #f)))))))

;; /**
;;  * Extracts `(local-sym . datums)` from an `eqv?` test or nested `case` `"any"`
;;  * disjunction `(if (eqv? k 'd1) #t (if (eqv? k 'd2) #t ...))` on the same
;;  * local variable.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - Test IR node.
;;  * @returns {pair|boolean} `(local-sym . datums)` or #f.
;;  */
(define (extract-eqv-clause u node)
  (let ((single (eqv-datum-test u node)))
    (if single
        (list (car single) (cdr single))
        (and (eq? (car node) 'if)
             (let ((head (eqv-datum-test u (cadr node)))
                   (then (caddr node)))
               (and head
                    (eq? (car then) 'const)
                    (eq? (cadr then) #t)
                    (let ((rest (extract-eqv-clause u (cadddr node))))
                      (and rest
                           (eq? (car rest) (car head))
                           (cons (car head) (cons (cdr head) (cdr rest)))))))))))

;; /**
;;  * Whether a value is an exact 32-bit signed integer (safe for JS `switch`
;;  * integer labels).
;;  * @param {*} x
;;  * @returns {boolean}
;;  */
(define (switch-int32? x)
  (and (exact-integer? x) (<= -2147483648 x 2147483647)))

;; /**
;;  * Collects a chain of `if` nodes dispatching on the same local via fixed
;;  * `eqv?` tests, deduplicating datums so R7RS first-clause-wins semantics hold.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - Outer `if` IR node.
;;  * @returns {list|boolean} `(key-sym clauses default-node)` or #f.
;;  */
(define (collect-case-chain u node)
  (let ((first (and (eq? (car node) 'if) (extract-eqv-clause u (cadr node)))))
    (and first
         (let ((key (car first)))
           (let loop ((cur node) (seen '()) (clauses '()))
             (let ((matched (and (eq? (car cur) 'if) (extract-eqv-clause u (cadr cur)))))
               (if (and matched (eq? (car matched) key))
                   (let* ((fresh (let keep ((ds (cdr matched)) (seen seen) (acc '()))
                                   (if (null? ds)
                                       (cons (reverse acc) seen)
                                       (let ((d (car ds)))
                                         (if (memv d seen)
                                             (keep (cdr ds) seen acc)
                                             (keep (cdr ds) (cons d seen) (cons d acc)))))))
                          (ds (car fresh))
                          (seen2 (cdr fresh)))
                     (loop (cadddr cur) seen2
                           (if (pair? ds) (cons (cons ds (caddr cur)) clauses) clauses)))
                   (and (pair? clauses)
                        (list key (reverse clauses) cur)))))))))

;; /**
;;  * Sorts unique integers and groups them into contiguous `(lo . hi)` runs.
;;  * @param {list} nums - Distinct exact integers.
;;  * @returns {list} Pairs `(lo . hi)` in ascending order.
;;  */
(define (integer-runs nums)
  (define (insert x sorted)
    (cond ((null? sorted) (list x))
          ((< x (car sorted)) (cons x sorted))
          (else (cons (car sorted) (insert x (cdr sorted))))))
  (let ((sorted (fold insert '() nums)))
    (let group ((xs (cdr sorted)) (lo (car sorted)) (hi (car sorted)) (acc '()))
      (cond ((null? xs) (reverse (cons (cons lo hi) acc)))
            ((= (car xs) (+ hi 1)) (group (cdr xs) lo (car xs) acc))
            (else (group (cdr xs) (car xs) (car xs) (cons (cons lo hi) acc)))))))

;; /**
;;  * Decides how a collected `case` chain should compile:
;;  *   - `(char-range key-sym runs body default)` for a single character clause
;;  *     compressing to <= 2 runs containing a run of length >= 4;
;;  *   - `(char-switch key-sym clauses default)` for >= 3 character datums;
;;  *   - `(int-switch key-sym clauses default)` for >= 3 32-bit exact integers;
;;  *   - `(sym-map-switch key-sym clauses default)` for >= 24 symbol datums;
;;  *   - #f otherwise.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - Outer `if` IR node.
;;  * @returns {list|boolean}
;;  */
(define (plan-case-dispatch u node)
  (let ((chain (collect-case-chain u node)))
    (and chain
         (let* ((key (car chain))
                (clauses (cadr chain))
                (default (caddr chain))
                (all-datums (append-map car clauses))
                (total (length all-datums)))
           (cond
             ((and (>= total 3) (every char? all-datums))
              (if (= (length clauses) 1)
                  (let ((runs (integer-runs (map char->integer all-datums))))
                    (if (and (<= (length runs) 2)
                             (any (lambda (r) (>= (- (cdr r) (car r)) 3)) runs))
                        (list 'char-range key runs (cdar clauses) default)
                        (list 'char-switch key clauses default)))
                  (list 'char-switch key clauses default)))
             ((and (>= total 3) (every switch-int32? all-datums))
              (list 'int-switch key clauses default))
             ((and (>= total 24) (every symbol? all-datums))
              (list 'sym-map-switch key clauses default))
             (else #f))))))

;; /**
;;  * Builds the JavaScript switch expression and per-clause label lists for a
;;  * planned switch dispatch (`char-switch`, `int-switch`, or `sym-map-switch`).
;;  * @param {form} form - The emission (fast or twin).
;;  * @param {list} plan - From `plan-case-dispatch`.
;;  * @returns {pair} `(switch-expr . labelled-clauses)` where each entry is
;;  *   `(labels-list . body-node)`.
;;  */
(define (switch-dispatch-parts form plan)
  (let* ((kind (car plan))
         (key-expr (read-local form (cadr plan)))
         (clauses (caddr plan))
         (u (form-unit form)))
    (case kind
      ((char-switch)
       (cons (js "(" key-expr " instanceof R.Char ? " key-expr ".codePoint : -1)")
             (map (lambda (c)
                    (cons (map (lambda (ch) (number->string (char->integer ch))) (car c))
                          (cdr c)))
                  clauses)))
      ((int-switch)
       (cons (js "(typeof " key-expr " === 'number' ? " key-expr " : NaN)")
             (map (lambda (c)
                    (cons (map number->string (car c)) (cdr c)))
                  clauses)))
      ((sym-map-switch)
       (if (twin? form)
           (cons key-expr
                 (map (lambda (c)
                        (cons (map (lambda (sym) (constant u sym)) (car c)) (cdr c)))
                      clauses))
           (let* ((table-name (string-append "$sw" (number->string (length (unit-factories u)))))
                  (indexed (let loop ((cs clauses) (i 0) (pairs '()) (arms '()))
                             (if (null? cs)
                                 (cons (reverse pairs) (reverse arms))
                                 (let* ((ds (caar cs))
                                        (idx (number->string i))
                                        (ps (map (lambda (sym)
                                                   (string-append "[" (constant u sym) ", " idx "]"))
                                                 ds)))
                                   (loop (cdr cs) (+ i 1)
                                         (append (reverse ps) pairs)
                                         (cons (cons (list idx) (cdar cs)) arms)))))))
             (set-unit-factories!
               u (cons (list (string-append "const " table-name " = new Map(["
                                            (string-join (car indexed) ", ") "]);"))
                       (unit-factories u)))
             (cons (js table-name ".get(" key-expr ")")
                   (cdr indexed))))))))

;; /**
;;  * Builds the compact JavaScript boolean expression for a `char-range` plan.
;;  * @param {form} form - The emission.
;;  * @param {symbol} key - Local variable.
;;  * @param {list} runs - Contiguous `(lo . hi)` code-point runs.
;;  * @returns {list} JS expression.
;;  */
(define (char-range-expr form key runs)
  (let* ((k (read-local form key))
         (parts (map (lambda (r)
                       (let ((lo (number->string (car r)))
                             (hi (number->string (cdr r))))
                         (if (= (car r) (cdr r))
                             (js k ".codePoint === " lo)
                             (js "(" k ".codePoint >= " lo " && " k ".codePoint <= " hi ")"))))
                     runs))
         (check (fold (lambda (p acc) (js acc " || " p)) (car parts) (cdr parts))))
    (js "(" k " instanceof R.Char && (" check "))")))

;; /**
;;  * If `test-node` is a multi-datum `eqv?` disjunction on one local (from `case`
;;  * with fixed `eqv?`), returns a single flat `||` JavaScript expression with no
;;  * intermediate temporaries; otherwise `#f`.
;;  * @param {form} form - The emission.
;;  * @param {list} test-node - The `if` test IR node.
;;  * @returns {list|boolean}
;;  */
(define (collapsed-eqv-test form test-node)
  (and (eq? (car test-node) 'if)
       (let ((matched (extract-eqv-clause (form-unit form) test-node)))
         (and matched
              (>= (length (cdr matched)) 2)
              (let* ((u (form-unit form))
                     (k (read-local form (car matched)))
                     (checks (map (lambda (d) (js k " === " (constant u d)))
                                  (delete-duplicates (cdr matched) eqv?))))
                (js "(" (fold (lambda (e acc) (js acc " || " e)) (car checks) (cdr checks)) ")"))))))

;; /**
;;  * Emits an `if` whose value is wanted, as a JavaScript `if` (or `switch` for
;;  * qualifying `case` chains) assigning a temporary in each branch.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {list} The expression holding its value.
;;  */
(define (emit-value-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (result (temp! form))
              (arm (lambda (branch)
                     (collect-statements form
                       (lambda ()
                         (let ((value (emit-value! form branch)))
                           (emit! form (list 'assign (js result) value)))))))
              (then (arm (cadddr plan)))
              (other (arm (car (cddddr plan)))))
         (emit! form (list 'if test then other))
         (js result)))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (result (temp! form))
              (arm (lambda (branch)
                     (collect-statements form
                       (lambda ()
                         (let ((value (emit-value! form branch)))
                           (emit! form (list 'assign (js result) value)))))))
              (cases (map (lambda (c) (cons (car c) (arm (cdr c)))) (cdr parts)))
              (other (arm (cadddr plan))))
         (emit! form (list 'switch (car parts) cases other))
         (js result)))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (result (temp! form))
              (arm (lambda (branch)
                     (collect-statements form
                       (lambda ()
                         (let ((value (emit-value! form branch)))
                           (emit! form (list 'assign (js result) value)))))))
              (then (arm (caddr node)))
              (other (arm (cadddr node))))
         (emit! form (list 'if test then other))
         (js result))))))

;; /**
;;  * Attempts to expand a call to a primitive inline, returning #f when the
;;  * call is not one: the operator must be a global with an expansion at this
;;  * argument count, bound to its primitive when this was compiled.
;;  *
;;  * The expansion is guarded on the binding, since Scheme allows the
;;  * primitive to be redefined afterwards: it is used while the primitive's
;;  * cell says the name has never been rebound, or failing that while the
;;  * binding is the primitive anyway, and otherwise the call goes to whatever
;;  * the name is bound to now. Operands are evaluated into temporaries first,
;;  * since an expansion may mention one more than once.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-inline! form node)
  (or (cond ((or (and (pair? (form-smalls form)) (emit-small-inline form node))
                 (and (pair? (form-doubles form)) (emit-double-inline form node)))
             ;; In a statement of its own, placed at the call, as the other
             ;; expansions' values are: a debugger stepping through the copy
             ;; of a loop stops at each, as in the ordinary loop.
             => (lambda (expression)
                  (let ((result (temp! form)))
                    (emit! form (list 'assign (js result) expression))
                    ;; A comparison's value here is a JavaScript boolean,
                    ;; which an `if` tests as it is (`boolean-test?`).
                    (if (memq (inlined-operator form node) '(< > <= >= =))
                        (set-form-booleans! form (cons result (form-booleans form))))
                    (js result))))
            (else #f))
      (emit-rest-view! form node)
      (emit-plain-runtime-call! form node)
      (emit-argument-check! form node)
      (emit-value-read! form node)
      (emit-guarded-inline! form node)
      (emit-folded-arithmetic! form node)
      (emit-record-access! form node)))

;; /**
;;  * The procedures of the runtime's the lowering calls that are called as
;;  * JavaScript calls a function (`runtime-globals`): each returns a value,
;;  * and never calls Scheme, captures or returns a pending tail call, so a
;;  * call of one needs nothing a call of a procedure does (`emit-call!`) -- no
;;  * test of the callee, no room stored, no place to suspend. Two read the
;;  * receiver: a lambda that reads `this` calls one as it is entered, and the
;;  * other at each read (`receiver-binding`, `receiver-read` in ir.scm), so
;;  * each read of a field of a `define-class` method's object made both
;;  * through the whole protocol of a call. The others take a producer's
;;  * values apart for a consumer run where it is written
;;  * (`lower-values-in-place` in ir.scm), as many times as a `let-values`
;;  * runs.
;;  */
(define plain-runtime-globals
  '(%this-at %this-of %single-value %spread-values %values-from %values->list))

;; /**
;;  * A call of one of `plain-runtime-globals`, as a JavaScript call, or #f
;;  * for any other call (`emit-inline!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-plain-runtime-call! form node)
  (let ((fn (cadr node)))
    (and (eq? (car fn) 'global)
         (memq (cadr fn) plain-runtime-globals)
         (let ((operands (emit-operands! form (caddr node)))
               (result (temp! form)))
           (emit! form (list 'assign (js result)
                             (js (global-read (form-unit form) (cadr fn))
                                 "(" (join-exprs operands ", ") ")")))
           (js result)))))

;; /**
;;  * The lowering's check that an operand of `call-with-values` is a procedure
;;  * (`lower-call-with-values` in ir.scm), inline, or #f for any other call
;;  * (`emit-inline!`): a statement that passes an operand that is a function,
;;  * as every procedure is, and otherwise has the runtime report it, naming
;;  * the operand as the primitive does. Not a call, so it is no call site,
;;  * with no resume point; and not guarded, since what it reads is the
;;  * runtime's.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the operand, or #f.
;;  */
(define (emit-argument-check! form node)
  (let ((fn (cadr node)))
    (and (eq? (car fn) 'global)
         (eq? (cadr fn) '%call-with-values-argument)
         (let* ((args (caddr node))
                (value (emit-repeatable! form (car args)))
                ;; Which operand, a constant the lowering wrote.
                (position (cadr (cadr args))))
           (emit! form (list 'raw (js "if (typeof " value " !== 'function') "
                                      (global-read (form-unit form) '%call-with-values-argument)
                                      "(" value ", " (number->string position) ");")))
           value))))

;; /**
;;  * A read of one of a producer's values from their array, which the
;;  * lowering's spreading of them into a consumer's parameters makes
;;  * (`lower-values-in-place` in ir.scm), inline, or #f for any other call
;;  * (`emit-inline!`): an element of the array `R.spreadValues` checked holds
;;  * as many as the consumer takes, which nothing changes, at a position the
;;  * lowering wrote as a constant.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-value-read! form node)
  (let ((fn (cadr node)))
    (and (eq? (car fn) 'global)
         (eq? (cadr fn) '%value-at)
         (let ((args (caddr node)))
           (js (emit-repeatable! form (car args)) "[" (number->string (cadr (cadr args))) "]")))))

;; /**
;;  * An inline expansion of a call to a primitive whose binding is guarded, or
;;  * #f (`emit-inline!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-guarded-inline! form node)
  (let* ((fn (cadr node))
         (u (form-unit form))
         (entry (and (eq? (car fn) 'global)
                     (memq (cadr fn) (unit-guarded u))
                     (inline-expansion (global-written-name (unit-library-globals u) (cadr fn))
                                       (caddr node)))))
    (and entry
         (let* ((operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) (caddr node)))
                (index (global-index u (cadr fn)))
                (read (global-read u (cadr fn)))
                (shape ((caddr entry) operands))
                (fast (let ((value (cadddr entry)))
                        (cond ((symbol? value)
                               (js (runtime form value) "(" (join-exprs operands ", ") ")"))
                              ((pair? value)
                               ((cdr value) operands (and (car value) (runtime form (car value))) (caddr node)))
                              (else (value operands)))))
                (binding (primitive-guard u (cadr fn)))
                (test (cond ((and binding shape) (js binding " && (" shape ")"))
                            (binding binding)
                            (shape shape)
                            (else #f)))
                (result (temp! form))
                (site? (call-site-expansion? entry)))
           ;; A call site stores the room it leaves, as a call does
           ;; (`emit-call!`), and is a place to suspend: what the binding is
           ;; called with otherwise answers with a value, settled.
           (when site?
             (set-form-depth! form 'call)
             (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;"))))
           (emit! form (list 'assign (js result)
                             (if test
                                 (js test " ? (" fast ") : R.callBinding(" read ", ["
                                     (join-exprs operands ", ") "])")
                                 (js "(" fast ")"))))
           ;; What the call answers with is settled and suspended on as a
           ;; call's (`settle-call!`): a pending tail call, from a procedure
           ;; `apply` calls; the sentinel, from anything a site calls.
           (when site? (settle-call! form node result))
           (js result)))))

;; /**
;;  * `+`, `-` or `*` of more than two operands, inline where every operand is
;;  * a JavaScript number or an inexact integer's box: the two-operand
;;  * expansion folded from the left, as the primitive folds, each partial
;;  * result in a temporary; or #f (`emit-inline!`).
;;  *
;;  * Called, the primitive takes its operands as a rest array and applies a
;;  * function of its own to each pair, at one site every caller in the process
;;  * shares, so V8 inlines that function there only where nothing else in the
;;  * process has called the primitive: `nucleic`, whose transforms sum three
;;  * and four products, ran 1.19 times faster built ahead of time and 1.29
;;  * times compiled in the process with its sums written out two operands at
;;  * a time (`benchmarks/results/up-front-gap-2026-11-28/`).
;;  *
;;  * A box is an inexact real whose value is an integer, so it comes of
;;  * arithmetic on inexact reals that are not: `(* 2. x)` is one where `x` is
;;  * 1.5, and with only JavaScript numbers taken, `(+ (* x x) (* 2. x) 1.)`
;;  * took the call, 1.75 times slower than the call it replaced; taking
;;  * boxes, it is 1.69 times faster than that call, and `ray`, whose sums of
;;  * products meet them, 1.06-1.13, for `nucleic` 1.03-1.05 slower than with
;;  * the smaller test. A step sends a box, as any operand it has no operator
;;  * for, to the runtime's operation, which takes every number.
;;  *
;;  * Where an operand is neither -- a BigInt, a rational, a complex number or
;;  * a wrong type -- or the name no longer the primitive's, the call is the
;;  * primitive's with every operand, so its value is as called, and an error
;;  * names a wrong operand by its place among all of them: no step meets a
;;  * wrong type. A constant operand that is no number is left to the call.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-folded-arithmetic! form node)
  (let* ((fn (cadr node))
         (u (form-unit form))
         (args (caddr node))
         (name (and (> (length args) 2) (guarded-primitive u fn)))
         (entry (and (memq name '(+ - * min max)) (inline-expansion name (list (car args) (cadr args))))))
    (and entry
         (every (lambda (arg)
                  (or (not (eq? (car arg) 'const))
                      (if (memq name '(min max)) (real? (cadr arg)) (number? (cadr arg)))))
                args)
         (let* ((operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) args))
                (value (cadddr entry))
                (helper (runtime form (car value)))
                (step (lambda (a b a-node b-node) ((cdr value) (list a b) helper (list a-node b-node))))
                (numbers (filter-map (lambda (op arg)
                                       (and (not (eq? (car arg) 'const))
                                            (js "(typeof " op " === 'number' || " op " instanceof R.Flonum)")))
                                     operands args))
                (binding (primitive-guard u (cadr fn)))
                (test (all-of (append (if binding (list (js binding)) '()) numbers)))
                (result (temp! form))
                (fold! (lambda ()
                         ;; A partial result's node is no constant, so each
                         ;; step tests it as it would a variable.
                         (let loop ((acc (car operands)) (acc-node (car args))
                                    (rest (cdr operands)) (nodes (cdr args)))
                           (let ((e (step acc (car rest) acc-node (car nodes))))
                             (if (null? (cdr rest))
                                 (emit! form (list 'assign (js result) e))
                                 (let ((partial (temp! form)))
                                   (emit! form (list 'assign (js partial) e))
                                   (loop (js partial) '(partial) (cdr rest) (cdr nodes))))))))
                (call! (lambda ()
                         (emit! form (list 'assign (js result)
                                           (js "R.callBinding(" (global-read u (cadr fn)) ", ["
                                               (join-exprs operands ", ") "])"))))))
           (cond ((and (not binding) (null? numbers)) (fold!))
                 ;; The twin's statements are blocks a liveness of its own
                 ;; reads (`check-frames!`): an arm is a block, as for an
                 ;; `if` whose value is wanted (`emit-twin-value-if!`).
                 ((twin? form)
                  (let ((then (new-block! form))
                        (other (new-block! form))
                        (join (new-block! form)))
                    (emit! form (list 'branch test then other))
                    (switch-to! form then)
                    (fold!)
                    (emit! form (list 'goto join))
                    (switch-to! form other)
                    (call!)
                    (emit! form (list 'goto join))
                    (switch-to! form join)))
                 (else (emit! form (list 'if test (collect-statements form fold!) (collect-statements form call!)))))
           (js result)))))

;; /**
;;  * The test that a guarded global still holds its primitive, as JavaScript:
;;  * its cell's note that nothing anywhere has bound the name to anything
;;  * else, or else its value compared with the primitive; or #f for a global
;;  * whose binding nothing can change where the code will run (`unit-fixed`).
;;  * @param {unit} u - The unit.
;;  * @param {symbol} g - The global.
;;  * @returns {string|boolean}
;;  */
(define (primitive-guard u g)
  (and (not (memq g (unit-fixed u)))
       (let ((i (global-index u g)))
         (js "(W" i ".intact || " (global-read u g) " === P" i ")"))))

;; /**
;;  * Emits an operand an inline expansion reads, as an expression it may read
;;  * more than once: a temporary holding it, unless it is one already.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The operand's IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-repeatable! form node)
  (let ((value (emit-value! form node)))
    (if (repeatable? value)
        value
        (let ((t (temp! form)))
          (emit! form (list 'assign (js t) value))
          (js t)))))

;; ---------------------------------------------------------------------------
;; Records
;; ---------------------------------------------------------------------------
;;
;; Every record accessor is one function, made over a field's name, so the
;; read inside it, of a property named as it runs, is one site for every
;; record type and field there is, which V8 reads by hashing: a call of one
;; cost compiled code 10 ns, a modifier's 11, where `car`'s field read costs
;; 3 (`run_codegen.js`'s `records` group). A constructor is worse: it took its
;; arguments as an array, and the record type's class, one function for every
;; type, set each field by a name it read from a list, so that a record of two
;; fields cost 68 ns to make and one of four 95, where a pair costs about 10.
;; And a call of any of them is a call, which V8 inlines into a small
;; procedure but not into a large one -- the loop of an evaluator, say -- and
;; which has a resume point beneath it.
;;
;; So a call of a global that held a record's constructor, predicate, accessor
;; or modifier as the code was compiled (`record-globals` in driver.scm) does
;; what it does itself, at a site of its own, by the field's name: makes the
;; record and sets each field (`record-make`), tests the record's type
;; (`record-test`), or reads or writes the field (`record-read`,
;; `record-write`). As it runs it checks that the global still holds one that
;; does the same, whose record type it carries (`src/core/primitives/
;; record.js`) -- a constructor of a type with those fields from those
;; arguments, by the key it carries; a predicate; an accessor or modifier of
;; that field, and the record of its type -- and otherwise calls what the global
;; holds, which signals the procedure's error, or is what the name was bound to
;; since. Only names and the key are written into the code, so a prebuilt table
;; holds it. A number read or written goes through the table of inexacts stored
;; as numbers, as the procedures' do (`storedToScheme`, `noteSchemeStore` in
;; js_interop.js). As for a primitive expanded inline, a procedure the name was
;; bound to since runs with no resume point beneath it (`callBinding` in
;; runtime.js).

;; /**
;;  * The inline making, testing, reading or writing of a record, for a call
;;  * of a global holding its constructor, predicate, accessor or modifier, or
;;  * #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-record-access! form node)
  (let* ((fn (cadr node))
         (u (form-unit form))
         (record (and (eq? (car fn) 'global) (assq (cadr fn) (unit-records u))))
         (args (caddr node)))
    (and record
         (= (length args) (record-arity (cdr record)))
         (let ((callee (temp! form)))
           (emit! form (list 'assign (js callee) (js (global-read u (cadr fn)))))
           (let* ((operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) args))
                  (kind (cadr record))
                  (result (temp! form)))
             (emit! form (list 'assign (js result)
                               (case kind
                                 ((accessor) (record-read form callee (car operands) (field-key (cddr record))))
                                 ((modifier) (record-write form callee (car operands) (cadr operands)
                                                           (field-key (cddr record))))
                                 ((predicate) (record-test form callee (car operands)))
                                 (else (record-make form callee operands (cddr record))))))
             (js result))))))

;; /**
;;  * How many arguments a record's procedure takes.
;;  * @param {list} kind - What it does, as `%record-procedure-kind` answers.
;;  * @returns {number}
;;  */
(define (record-arity kind)
  (case (car kind)
    ((accessor predicate) 1)
    ((modifier) 2)
    (else (length (constructor-tags (cdr kind))))))

;; A constructor's (key fields tags): the key it carries, its record type's
;; fields in field order, and the fields its arguments set, in argument order.
(define constructor-key car)
(define constructor-fields cadr)
(define constructor-tags caddr)

;; /**
;;  * A field's name as a JavaScript string literal, a property's key.
;;  * @param {symbol} field - The field.
;;  * @returns {string}
;;  */
(define (field-key field) (js-string (symbol->string field)))

;; /**
;;  * The read of a field by its accessor, held in a temporary.
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} record - The record's expression.
;;  * @param {string} key - The field's name, as a JavaScript string literal.
;;  * @returns {list} The expression.
;;  */
(define (record-read form callee record key)
  (let ((value (scratch! form)))
    (js callee "?.[" (runtime form '$READS) "] === " key
        " && " record " instanceof " callee "[" (runtime form '$RTYPE) "]"
        " ? ((" value " = " (property-object record) "[" key "]), typeof " value " === 'number'"
        " ? R.storedToScheme(" record ", " key ", " value ") : " value ")"
        " : R.callBinding(" callee ", [" record "])")))

;; /**
;;  * The write of a field by its modifier, held in a temporary.
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} record - The record's expression.
;;  * @param {list} value - The value's expression.
;;  * @param {string} key - The field's name, as a JavaScript string literal.
;;  * @returns {list} The expression.
;;  */
(define (record-write form callee record value key)
  (js callee "?.[" (runtime form '$WRITES) "] === " key
      " && " record " instanceof " callee "[" (runtime form '$RTYPE) "]"
      " ? (" (property-object record) "[" key "] = " value
      ", (typeof " value " === 'number' || " value " instanceof R.Flonum) && R.noteSchemeStore("
      record ", " key ", " value "), undefined)"
      " : R.callBinding(" callee ", [" record ", " value "])"))

;; /**
;;  * The test of a value's type by a record's predicate.
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} value - The value's expression.
;;  * @returns {list} The expression.
;;  */
(define (record-test form callee value)
  (js callee "?.[" (runtime form '$TESTS) "] === true"
      " ? " value " instanceof " callee "[" (runtime form '$RTYPE) "]"
      " : R.callBinding(" callee ", [" value "])"))

;; /**
;;  * The making of a record by its constructor: the record type's class made
;;  * with no arguments, which sets no field, then every field set, in field
;;  * order, from its argument or else undefined -- as the constructor sets
;;  * them, so that records made either way share one shape. A record just
;;  * made has no notes in the table of inexacts, so only an inexact number
;;  * needs one (`noteConstructorStores` in record.js).
;;  * @param {form} form - The emission.
;;  * @param {symbol} callee - The temporary holding what the global holds.
;;  * @param {list} operands - The arguments' expressions, each repeatable.
;;  * @param {list} made - The constructor's (key fields tags).
;;  * @returns {list} The expression.
;;  */
(define (record-make form callee operands made)
  (let ((record (scratch! form))
        (tags (constructor-tags made)))
    (define (argument-of field)
      (let loop ((tags tags) (operands operands))
        (cond ((null? tags) (js "undefined"))
              ((eq? (car tags) field) (car operands))
              (else (loop (cdr tags) (cdr operands))))))
    (js callee "?.[" (runtime form '$MAKES) "] === " (js-string (constructor-key made))
        " ? (" record " = new (" callee "[" (runtime form '$RTYPE) "])()"
        (append-map (lambda (field) (js ", " record "[" (field-key field) "] = " (argument-of field)))
                    (constructor-fields made))
        (append-map (lambda (tag operand)
                      (js ", " operand " instanceof R.Flonum && R.noteSchemeStore("
                          record ", " (field-key tag) ", " operand ")"))
                    tags operands)
        ", " record ")"
        " : R.callBinding(" callee ", [" (join-exprs operands ", ") "])")))

;; ---------------------------------------------------------------------------
;; A rest parameter
;; ---------------------------------------------------------------------------
;;
;; A rest parameter arrives as JavaScript's arguments, an array, and making it
;; a list on every call cost a procedure taking an optional argument 3 ns a
;; call more than one of fixed arity (`run_codegen.js`'s `optional` group), and
;; a `case-lambda`, which takes its arguments as one, more. Most such procedures
;; only take the list apart: is there an argument, what is it. So in the fast
;; form a rest parameter the procedure neither assigns nor lets a procedure
;; inside it capture (`lazy-rest`) stays the array until it is used as a list:
;; `null?`, `pair?` and `car` of it, and of its tails by `cdr`, read the array
;; (`emit-rest-view!`), and any other reading of it -- passing it on, returning
;; it, saving the frame, which the resumable form reads a list from -- makes
;; it, once, in the local that holds it (`rest-list`). Once made, a list that is
;; not empty may have been changed by whatever it was passed to, so the array
;; is read only while the local holds no list or the empty one, which nothing
;; can change; and only while the operators are still the primitives, as for
;; any expansion. Otherwise the list is made and the operators called on it.

;; /**
;;  * The rest parameter of a procedure, if its fast form need make it a list
;;  * only where it is used as one: one the procedure does not assign, nor any
;;  * procedure inside it read -- which is conservative for a loop placed inline,
;;  * whose procedure reads it as the procedure around it does.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @param {lift-plan} plan - The unit's lifting plan.
;;  * @returns {symbol|boolean} The parameter, or #f.
;;  */
(define (lazy-rest lam plan)
  (let ((rest (lambda-rest lam)))
    (and rest
         (not (boxed? plan rest))
         (not (memq rest (assigned-locals lam)))
         (not (any (lambda (inner) (mentions? inner rest)) (outermost-lambdas (lambda-body lam))))
         rest)))

;; /**
;;  * The rest parameter as a list, made from the arguments the first time.
;;  * The empty list, which is `null`, is made again each time, which costs
;;  * nothing. Making it again is no change, so the expression may be written
;;  * twice, as a variable may, and it is one part, which `repeatable?` takes:
;;  * the resumable form, where the parameter is a variable, gives an operand
;;  * no temporary for it, and the two forms must number their temporaries
;;  * alike, since a frame one saves the other restores by name.
;;  * @param {form} form - The fast form's emission.
;;  * @returns {list} The expression.
;;  */
(define (rest-list form)
  (let ((name (symbol->string (js-local form (form-lazy-rest form)))))
    (js (string->symbol (string-append "(" name " ??= R.listFrom(" name "$raw))")))))

;; /**
;;  * The global a call calls, by its written name, if it is still bound to its
;;  * primitive where the code runs, or #f.
;;  * @param {unit} u - The unit.
;;  * @param {list} fn - The callee's IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (guarded-primitive u fn)
  (and (eq? (car fn) 'global)
       (memq (cadr fn) (unit-guarded u))
       (global-written-name (unit-library-globals u) (cadr fn))))

;; /**
;;  * The `cdr`s a node takes of the rest parameter, as the globals they call,
;;  * outermost first: '() for the parameter itself, and #f for a node that is
;;  * no tail of it.
;;  * @param {unit} u - The unit.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} rest - The rest parameter.
;;  * @returns {list|boolean}
;;  */
(define (rest-tail u node rest)
  (case (car node)
    ((local) (and (eq? (cadr node) rest) '()))
    ((call) (and (eq? (guarded-primitive u (cadr node)) 'cdr)
                 (= (length (caddr node)) 1)
                 (let ((inner (rest-tail u (car (caddr node)) rest)))
                   (and inner (cons (cadr (cadr node)) inner)))))
    (else #f)))

;; /**
;;  * `null?`, `pair?` or `car` of the rest parameter, or of a tail of it, read
;;  * from the arguments while it is not a list that might have changed, or #f
;;  * for any other call.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression holding the value, or #f.
;;  */
(define (emit-rest-view! form node)
  (let ((rest (form-lazy-rest form))
        (u (form-unit form)))
    (and rest
         (= (length (caddr node)) 1)
         (let ((op (guarded-primitive u (cadr node))))
           (and (memq op '(null? pair? car))
                (let ((cdrs (rest-tail u (car (caddr node)) rest)))
                  (and cdrs
                       ;; The resumable form expands each `cdr` into a
                       ;; temporary of its own; the fast form takes them too,
                       ;; unused, so the temporaries after are numbered alike.
                       (begin
                         (for-each (lambda (c) (temp! form)) cdrs)
                         (let ((result (temp! form)))
                           (emit! form (list 'assign (js result) (rest-view form op (cadr (cadr node)) cdrs)))
                           (js result))))))))))

;; /**
;;  * The reading of the arguments `null?`, `pair?` or `car` of a tail is, and
;;  * the list's otherwise.
;;  * @param {form} form - The emission.
;;  * @param {symbol} op - The operator's written name.
;;  * @param {symbol} op-global - The global it is.
;;  * @param {list} cdrs - The globals of the `cdr`s taken, outermost first.
;;  * @returns {list} The expression.
;;  */
(define (rest-view form op op-global cdrs)
  (let* ((u (form-unit form))
         (name (js-local form (form-lazy-rest form)))
         (raw (string-append (symbol->string name) "$raw"))
         (k (number->string (length cdrs)))
         (guards (filter-map (lambda (g) (primitive-guard u g))
                             (delete-duplicates (cons op-global cdrs) eq?)))
         ;; Whether the tail exists -- the arguments themselves always do --
         ;; and what the operator gives of it.
         (exists (if (null? cdrs) '() (list (js raw ".length >= " k))))
         (shape (case op
                  ((null?) (cons exists (js raw ".length === " k)))
                  ((pair?) (cons exists (js raw ".length > " k)))
                  (else (cons (list (js raw ".length > " k)) (js raw "[" k "]")))))
         (made (fold (lambda (g inner) (js "R.callBinding(" (global-read u g) ", [" inner "])"))
                     (rest-list form)
                     (reverse cdrs))))
    (js (join-exprs (append guards (list (js name " == null")) (car shape)) " && ") " ? " (cdr shape)
        " : R.callBinding(" (global-read u op-global) ", [" made "])")))

;; /**
;;  * Emits a call whose value is wanted.
;;  *
;;  * A primitive takes Scheme values directly. An interpreted closure or a
;;  * compiled procedure is a callable function too, but calling it that way
;;  * enters Scheme from JavaScript and converts -- exact integers to doubles --
;;  * so it is called through its raw entry. Which kind the callee is belongs to
;;  * the value, not the name, so it is tested at the call.
;;  *
;;  * Before any of that the callee is tested for being a function at all:
;;  * called, anything else makes JavaScript report the temporary holding it --
;;  * "$t0 is not a function" -- where the interpreter says "application: not a
;;  * procedure", and reading the raw entry of the empty list, which is `null`,
;;  * fails before that. How it is tested was measured, since it runs on every
;;  * call. Written into the call expression -- only a callee with no raw entry,
;;  * the entry read with `?.` -- it made `benchmarks/r7rs/src/divrec.scm` 9%
;;  * slower; as a statement of its own, 2-4.5% on the programs made of calls
;;  * between compiled procedures. Catching the call's failure in a `try`
;;  * instead cost those nothing but a call into an interpreted procedure 15%,
;;  * which is what the compiled library calling a program's callbacks makes,
;;  * so `benchmarks/r7rs/src/quicksort.scm` ran 9% slower. The callee may
;;  * return a pending tail call, which is run out here, or report a capture --
;;  * or that there was no room on the stack for it to run (see `depth-entry`)
;;  * -- which this frame then joins (`settle-call!`).
;;  *
;;  * Before the call it stores the room this procedure leaves for the callee,
;;  * and `settleAt` again before each step of a pending tail call, since
;;  * whatever returned it had stored room of its own.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list} The expression holding the value.
;;  */
(define (emit-call! form node)
  ;; The procedure first, as the interpreter evaluates it (`emit-operands!`).
  (let* ((operands (emit-operands! form (cons (cadr node) (caddr node))))
         (fn (car operands))
         (args (cdr operands))
         (callee (temp! form))
         (raw (temp! form))
         (result (temp! form))
         (arglist (join-exprs args ", ")))
    (emit! form (list 'assign (js callee) fn))
    (emit! form (list 'raw (js "if (typeof " callee " !== 'function') " (runtime form '$notProc) "(" callee ");")))
    (emit! form (list 'assign (js raw) (js callee "[" (runtime form '$RAW) "]")))
    (set-form-depth! form 'call)
    (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;")))
    ;; No raw entry: a primitive, or a procedure compiled code makes nested
    ;; in another, which is its fast form alone (`render-factory`), called
    ;; directly; or anything else -- a JavaScript function -- through
    ;; `$foreign`, which converts its arguments as the interpreter does.
    (emit! form (list 'assign (js result)
                      (js raw " === undefined ? (" callee "[" (runtime form '$PRIM) "] ? "
                          callee "(" arglist ") : " (runtime form '$foreign) "(" callee ", [" arglist "])) : "
                          raw "(" arglist ")")))
    (settle-call! form node result)
    (js result)))

;; /**
;;  * Ends a call whose value is wanted, once the callee has returned. A callee
;;  * may answer with other than a value: a pending tail call it could not make
;;  * for want of room, or one a primitive answers with in place of a call; or
;;  * the sentinel a capture or a move to the heap returns through every
;;  * compiled frame, each recording itself. Whatever answers so says so on the
;;  * stack's record, `compiledStack.unsettled` (src/core/interpreter/unwind.js),
;;  * and the call looks at its value only when the record says to: the pending
;;  * calls are made then, each given the room this procedure leaves, as the
;;  * call was (`settleAt` in src/compiler/runtime.js), and on the sentinel the
;;  * frame suspends -- the fast form saving its locals (`suspension`), the
;;  * resumable form spilling them (`resume-after!`).
;;  *
;;  * Each value was tested before, for its class and against the sentinel, at
;;  * every call: 27 canonical programs built ahead of time took 1.07 times as
;;  * long that way as with the one test of the record, and 1.11 times as long
;;  * as with no test at all, which is unsound.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The IR node that made the call.
;;  * @param {symbol} result - The temporary holding what the callee returned.
;;  * @returns {unspecified}
;;  */
(define (settle-call! form node result)
  (let ((test (js (runtime form '$stack) ".unsettled"))
        (settle (list 'assign (js result) (js (runtime form '$settle) "(" result ", $d)"))))
    (if (twin? form)
        (resume-after! form node result (lambda (spill) (list 'guarded test (list settle spill))))
        (emit! form (list 'guarded test (list settle (suspension form node (js result) result)))))))

;; /**
;;  * Emits a continuation capture. It always suspends; the value the
;;  * continuation is later invoked with arrives where the procedure resumes.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `capture` IR node.
;;  * @returns {list} The expression holding the captured value.
;;  */
(define (emit-capture! form node)
  (let* ((receiver (emit-value! form (cadr node)))
         (result (temp! form)))
    (emit! form (list 'eval (js "R.capture(" receiver ")")))
    (if (twin? form)
        (let ((resume (resume-block! form node)))
          (note-resume-site! form node resume)
          (emit! form (list 'spill #f resume))
          (emit! form (list 'return (js (runtime form '$UNWIND))))
          (switch-to! form resume)
          (emit! form (list 'assign (js result) (js "$r"))))
        (emit! form (suspension form node #f result)))
    (js result)))

;; /**
;;  * Emits a region: a `call/cc` whose continuation is used only to escape
;;  * (src/compiler/escape.scm), as a call of the runtime's `callWithEscape`
;;  * with the receiver, which calls it with an escape procedure and answers
;;  * with the region's value (src/compiler/runtime.js). It captures nothing,
;;  * but is a call like any other to whatever is beneath it -- given the room
;;  * this procedure leaves, settled, suspended at by a capture or a move to the
;;  * heap inside it -- so that a frame saved there resumes with the region's
;;  * value. In tail position it is a value returned, its frame kept: the
;;  * region is this frame's.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `escape` IR node.
;;  * @returns {list} The expression holding the region's value.
;;  */
(define (emit-escape! form node)
  (let* ((receiver (emit-value! form (cadr node)))
         (result (temp! form)))
    (set-form-depth! form 'call)
    (emit! form (list 'text (string-append (runtime form '$stack) ".room = $d;")))
    (emit! form (list 'assign (js result) (js "R.callWithEscape(" receiver ")")))
    (settle-call! form node result)
    (js result)))

;; /**
;;  * The fast form's statement for when a callee reports a capture beneath this
;;  * frame: save the locals the twin needs where it resumes, and pass the
;;  * report outward, so every frame between the capture and the interpreter
;;  * records itself. The fast form numbers its suspension points from one, in
;;  * the order it meets them, and a frame saved at one resumes at the twin's
;;  * block of that number (`resume-block!`); what the frame saves is found
;;  * once the fast form is whole (`fast-frames` in liveness.scm).
;;  * @param {form} form - The emission.
;;  * @param {list} node - The call or capture IR node.
;;  * @param {list|boolean} result - The call's result, or #f for a capture,
;;  *   which suspends unconditionally.
;;  * @param {symbol} resumed - The temporary the value it resumes with goes
;;  *   into, which the frame need not save.
;;  * @returns {list} The statement.
;;  */
(define (suspension form node result resumed)
  (let ((site (+ (length (form-sites form)) 1)))
    (set-form-sites! form (cons (cons node site) (form-sites form)))
    (list 'suspend result site resumed)))

;; ---------------------------------------------------------------------------
;; Statements
;; ---------------------------------------------------------------------------

;; /**
;;  * Emits an IR node as a statement, its code placed at its span
;;  * (`with-node-placed`). A node in tail position ends the procedure;
;;  * anything else contributes its effects and its value is discarded.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-statement! form node)
  (with-node-placed form node (lambda () (emit-statement-of! form node))))

;; /**
;;  * Emits an IR node as a statement (`emit-statement!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-statement-of! form node)
  (if (not (node-tail? node))
      (emit! form (list 'eval (emit-value! form node)))
      (case (car node)
        ((if) (if (twin? form) (emit-twin-tail-if! form node) (emit-tail-if! form node)))
        ((seq)
         (if (null? (cadr node))
             (emit-return! form (js "undefined"))
             (for-each (lambda (expr) (emit-statement! form expr)) (cadr node))))
        ((let)
         (if (double-let? form node)
             (begin (declare! form (js-local form (cadr node)))
                    (with-double form (cadr node) (caddr node)
                      (lambda () (with-scope-of form node (lambda () (emit-statement! form (cadddr node)))))))
             (let ((init (emit-value! form (caddr node))))
               (emit! form (bind-local form (cadr node) init))
               (with-scope-of form node (lambda () (emit-statement! form (cadddr node)))))))
        ((letrec)
         (cond ((letrec-inline? node) (emit-inline-loop! form node #f))
               ((letrec-lifted? node) (emit-return! form (emit-lifted-loop! form node)))
               (else
                (with-scope-of form node
                  (lambda ()
                    (emit-letrec-bindings! form node)
                    (emit-statement! form (cadddr node)))))))
        ((call) (with-call-span form node (lambda () (emit-tail-call! form node))))
        (else (emit-return! form (emit-value! form node))))))

;; /**
;;  * Ends a path through the procedure with a value: returns it, or, in the
;;  * body of a loop placed where its value is wanted, gives the loop that value
;;  * and leaves it for the code after it (`emit-inline-loop!`).
;;  * @param {form} form - The emission.
;;  * @param {list} value - The value's expression.
;;  * @returns {unspecified}
;;  */
(define (emit-return! form value)
  (let ((exit (form-exit form)))
    (if exit
        (begin (emit! form (list 'assign (js (car exit)) value))
               (emit! form (cdr exit)))
        (emit! form (list 'return value)))))

;; /**
;;  * Whether an IR node is in tail position. Every node records it, in the
;;  * field after its own.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (node-tail? node)
  (case (car node)
    ((const local global capture escape) (caddr node))
    ((call) (cadddr node))
    ((set) (car (cddddr node)))
    ((define) (cadddr node))
    ((if) (car (cddddr node)))
    ((seq) (caddr node))
    ((lambda) (cadr (cddddr node)))
    ((let letrec) (car (cddddr node)))
    (else #f)))

;; /**
;;  * Whether a `letrec` group is a loop placed inside the procedure that enters
;;  * it in tail position (`inline-loop?` in ir.scm).
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {boolean}
;;  */
(define (letrec-inline? node) (eq? (list-ref node 6) #t))

;; /**
;;  * Whether a `letrec` group is a loop placed inline inside the procedure that
;;  * enters it, in tail position or where its value is wanted: either way its
;;  * parameters are the procedure's locals and its body the procedure's code.
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {boolean}
;;  */
(define (letrec-placed? node) (and (memq (list-ref node 6) '(#t value)) #t))

;; /**
;;  * Whether a `letrec` group is a value-position loop lifted into a flat
;;  * unit-level helper taking its free variables and loop parameters directly
;;  * (`inline-loop?` in ir.scm).
;;  * @param {list} node - A `letrec` IR node.
;;  * @returns {boolean}
;;  */
(define (letrec-lifted? node) (eq? (list-ref node 6) 'lifted))

;; /**
;;  * A tail `if` in the fast form: a JavaScript `if` whose branches each end
;;  * the procedure.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-tail-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (then (collect-statements form (lambda () (emit-statement! form (cadddr plan)))))
              (other (collect-statements form (lambda () (emit-statement! form (car (cddddr plan)))))))
         (emit! form (list 'if test then other))))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (cases (map (lambda (c)
                            (cons (car c)
                                  (collect-statements form (lambda () (emit-statement! form (cdr c))))))
                          (cdr parts)))
              (other (collect-statements form (lambda () (emit-statement! form (cadddr plan))))))
         (emit! form (list 'switch (car parts) cases other))))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (then (collect-statements form (lambda () (emit-statement! form (caddr node)))))
              (other (collect-statements form (lambda () (emit-statement! form (cadddr node))))))
         (emit! form (list 'if test then other)))))))

;; /**
;;  * Emits a call in tail position.
;;  *
;;  * An inlined primitive needs no trampoline: it cannot tail-call, so its
;;  * value is this procedure's value, returned directly. A call the lowering
;;  * found to be to the loop it is in reassigns that loop's parameters and
;;  * jumps back to its head; a call to this procedure's own global does so only
;;  * while the global still holds this procedure, or a closure running it
;;  * (`self-loop-test`). `apply` of the primitive calls the procedure itself
;;  * where it can (`emit-tail-apply!`). Anything else is a `tail` statement
;;  * (see `emit-transfer!`).
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node in tail position.
;;  * @returns {unspecified}
;;  */
(define (emit-tail-call! form node)
  (let ((apply-entry (and (not (form-exit form)) (tail-apply-entry form node))))
    (if apply-entry
        (emit-tail-apply! form node apply-entry)
        (emit-tail-call-of! form node))))

;; /**
;;  * Emits a call in tail position that is not `apply`'s (`emit-tail-call!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node in tail position.
;;  * @returns {unspecified}
;;  */
(define (emit-tail-call-of! form node)
  (let ((inlined (emit-inline! form node)))
    (cond
      (inlined (emit-return! form inlined))
      ;; In the body of a loop placed where its value is wanted, a call that
      ;; is not one of its looping calls, or of a loop placed inside it, gives
      ;; the loop its value: a call like any other, and a place the procedure
      ;; can suspend at. The lowering tags no call there as a jump to a loop
      ;; around it, nor to the procedure's own global.
      ((and (form-exit form) (not (eq? (call-loop node) 'local)))
       (emit-return! form (emit-call! form node)))
      (else
        (let* ((kind (call-loop node))
               (target (loop-target form node))
               (operands (if (and kind (pair? (form-doubles form)))
                             (cons (emit-value! form (cadr node))
                                   (map (lambda (arg param)
                                          (if (memq param (form-doubles form))
                                              (emit-double form arg)
                                              (emit-value! form arg)))
                                        (caddr node) (loop-params target)))
                             (emit-operands! form (cons (cadr node) (caddr node)))))
               (fn (car operands))
               (args (cdr operands)))
          (cond
            ((and kind (loop-fixed-arity? target) (= (length args) (length (loop-params target))))
             (let ((jump (loop-back! form args target)))
               (if (loop-procedure? target) (set-form-loops! form #t))
               (if (eq? kind 'local)
                   (for-each (lambda (st) (emit! form st)) jump)
                   (begin
                     (emit! form (list 'guarded (self-loop-test form fn) jump))
                     (emit-transfer! form fn args)))))
            (else (emit-transfer! form fn args))))))))

;; /**
;;  * The expansion of `apply` for a call, where the call is one of the
;;  * primitive's, its binding guarded, with an expansion for its operands
;;  * (`apply-expansions` in inline.scm); or #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expansion's entry, or #f.
;;  */
(define (tail-apply-entry form node)
  (let ((fn (cadr node))
        (u (form-unit form)))
    (and (eq? (car fn) 'global)
         (memq (cadr fn) (unit-guarded u))
         (let ((entry (inline-expansion (global-written-name (unit-library-globals u) (cadr fn))
                                        (caddr node))))
           (and entry (eq? (car entry) 'apply) entry)))))

;; /**
;;  * Emits `apply` of the primitive in tail position, a call R7RS makes a
;;  * tail call (3.5). While this procedure leaves room on the stack and `apply`
;;  * is still the primitive, the fast form returns what the runtime's
;;  * `applyList` returns, which calls the procedure itself where it can, as a
;;  * tail call is made directly (`emit-transfer!`): the procedure takes its
;;  * frame from that room, so a chain of tail calls through `apply` runs out
;;  * of room and goes back to the trampoline, in bounded space. Otherwise, and
;;  * in the resumable form, it is a tail call of `apply`, which answers with
;;  * the pending call.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node in tail position.
;;  * @param {list} entry - Its expansion (`tail-apply-entry`).
;;  * @returns {unspecified}
;;  */
(define (emit-tail-apply! form node entry)
  (let* ((u (form-unit form))
         (name (cadr (cadr node)))
         (operands (map-in-order (lambda (arg) (emit-repeatable! form arg)) (caddr node)))
         (binding (primitive-guard u name)))
    (unless (twin? form)
      (unless (form-depth form) (set-form-depth! form 'tail))
      (emit! form (list 'guarded
                        (if binding (js binding " && $d > 0") (js "$d > 0"))
                        (list (list 'text (string-append (runtime form '$stack) ".room = $d;"))
                              (list 'return (js (runtime form (cadddr entry)) "("
                                                (join-exprs operands ", ") ")"))))))
    (emit-transfer! form (js (global-read u name)) operands)))

;; /**
;;  * Emits a tail call to a callee that is not known to be this procedure.
;;  *
;;  * A compiled procedure or a primitive is called directly -- a unit's own
;;  * compiled procedure through its raw entry, which faces Scheme where the
;;  * procedure itself faces JavaScript, and a nested one, which is its fast
;;  * form, as a primitive is, marked as taking Scheme values -- as long as this
;;  * procedure leaves room on the stack (see `depth-entry`); the callee then
;;  * takes its frame from that room, since this frame stays on the stack
;;  * beneath it. With no room, and for any other callee, the call is returned
;;  * as a `TailCall`, so whoever is trampolining -- compiled or interpreted --
;;  * continues it and a chain of tail calls runs in bounded space. An
;;  * interpreted closure is among the others because it is entered through the
;;  * interpreter, which a trampoline reaches as cheaply, and a continuation
;;  * because calling one directly throws to get where it is going: `fibc` ran
;;  * 2.6 times slower when its tail calls to continuations were made directly.
;;  *
;;  * The room is tested before the callee, so a call with none costs one
;;  * comparison rather than a property load on whatever the callee is: tested
;;  * the other way round, `earley`, which recurses deeply, ran slower than it
;;  * did before any call was made directly.
;;  *
;;  * Only the fast form tries the direct call; the resumable form, which runs
;;  * only when a continuation is resumed, always takes the fallback. The
;;  * fallback is a runtime helper, `tailCall`, rather than the `TailCall`
;;  * written out. Both keep down what every tail call site adds: the direct call
;;  * in both forms, with the fallback written out and the check a non-procedure
;;  * needs, made the generated code 9% larger. See `tailCall` for the check.
;;  *
;;  * A capture beneath a direct tail call needs nothing from this frame: its
;;  * continuation is the callee's, so the unwind sentinel is returned as the
;;  * callee's value, and the frame is correctly absent from what is recorded.
;;  *
;;  * @param {form} form - The emission.
;;  * @param {list} fn - The callee expression.
;;  * @param {list} args - The argument expressions.
;;  * @returns {unspecified}
;;  */
(define (emit-transfer! form fn args)
  (if (and (not (twin? form)) (not (form-depth form))) (set-form-depth! form 'tail))
  (let ((callee (temp! form))
        (entry (temp! form)))
    (emit! form (list 'assign (js callee) fn))
    (emit! form (list 'tail (js callee) args (js entry)))))

;; /**
;;  * The identifier of this procedure's fast form, which is its raw entry.
;;  * @param {form} form - The emission.
;;  * @returns {string} The identifier.
;;  */
(define (procedure-name form)
  (let* ((name (form-name form)) (n (string-length name)))
    (if (and (twin? form) (> n 2) (string=? (substring name (- n 2) n) "$r"))
        (substring name 0 (- n 2))
        name)))

;; /**
;;  * The identifier of the procedure itself: what a global built ahead of time
;;  * holds, so the first thing a global self-call is compared against
;;  * (`self-loop-test`), and what a move of frames to the heap records to call
;;  * again, since it is what the interpreter knows to be compiled. The unit's
;;  * own procedure faces JavaScript and has the fast form as its raw entry
;;  * (`markProcedure` in `src/compiler/runtime.js`); a nested one is its fast
;;  * form (`render-factory`).
;;  * @param {form} form - The emission.
;;  * @returns {string} The identifier.
;;  */
(define (procedure-value-name form)
  (if (string=? (form-path form) "")
      (string-append (procedure-name form) "$js")
      (procedure-name form)))

;; /**
;;  * The test that a tail call through a global is to this procedure, and may
;;  * loop back to its head: that the callee is the procedure itself, or has
;;  * this procedure's fast form as its raw entry. The global holds the
;;  * procedure itself only in a build ahead of time; the tier's procedures and
;;  * the libraries' from their prebuilt tables are closures run compiled
;;  * (`runCompiled` in src/core/interpreter/values.js), which the global holds
;;  * and whose raw entry is the fast form, so a test of the procedure's
;;  * identity alone never held for them, and every such tail call was a call
;;  * -- `takl` took twice its time built ahead of time. The identity is tested
;;  * first, so a build's loop pays nothing for the raw entry's load: tested
;;  * alone, the load made a ten-step loop 10% slower built ahead of time
;;  * (`run_codegen.js`'s `self-loops`). A closure run interpreted again has its
;;  * own entry back, and the test fails, as it does for a global redefined.
;;  *
;;  * A loop does not pass through the procedure's entry, so where the entry
;;  * asks whether calls must go to an interpreted closure (`way-back`), the
;;  * test asks it too.
;;  * @param {form} form - The emission.
;;  * @param {string} fn - The callee's JavaScript.
;;  * @returns {list} The test, as JavaScript.
;;  */
(define (self-loop-test form fn)
  (let ((cell (entry-way-back-cell form))
        ;; Named as locals are, so that a nested procedure's frames save
        ;; them where the test follows (`captured-by-frames`).
        (same (js "(" fn " === " (string->symbol (procedure-value-name form)) " || "
                  fn "?.[" (runtime form '$RAW) "] === " (string->symbol (procedure-name form)) ")")))
    (if cell
        (js same " && " (runtime form cell) ".which === false")
        same)))

;; /**
;;  * The cell a procedure's fast form asks on entry whether to run as an
;;  * interpreted closure instead (`way-back`), or #f where it asks none: in a
;;  * unit compiled for DevTools, a procedure compiled code makes asks the
;;  * debugger's; in one taking imports for their primitives, every procedure
;;  * asks the fallback's.
;;  * @param {form} form - The emission.
;;  * @returns {symbol|boolean} `$dbg`, `$fb` or #f.
;;  */
(define (entry-way-back-cell form)
  (let ((ways-back (unit-ways-back? (form-unit form))))
    (cond ((eq? ways-back 'fallback) '$fb)
          ((and ways-back (not (string=? (form-path form) ""))) '$dbg)
          (else #f))))

;; ---------------------------------------------------------------------------
;; Loops
;; ---------------------------------------------------------------------------
;;
;; A loop target is what a looping tail call jumps to: this procedure itself,
;; or a loop emitted inline inside it, which has the name the loop is bound
;; to. Reassigning parameters in place is sound because every nested procedure
;; receives its free variables by value or by box, so a closure made in one
;; iteration keeps that iteration's bindings. The record's type is named
;; apart from `loop-target`, the procedure that finds one, since R7RS binds a
;; record type's name and a body may define a name only once.

(define-record-type <loop-target>
  (make-loop-target name params fixed-arity procedure assign jump)
  loop-target?
  (name loop-name)
  (params loop-params)
  (fixed-arity loop-fixed-arity?)
  (procedure loop-procedure?)
  (assign loop-assign)
  (jump loop-jump))

;; /**
;;  * The loop a looping call made here jumps to: the inline loop it calls by
;;  * name, innermost first, or else this procedure. The lowering tags a call as
;;  * looping from inside the lambda it loops to, or from inside a loop placed
;;  * inline in it, any number deep (`settle-enclosing-jumps!` in ir.scm); an
;;  * inline loop's body is its lambda's body, and a call to this procedure, by
;;  * its local name or its global, names no inline loop.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The `call` IR node.
;;  * @returns {loop-target} The target.
;;  */
(define (loop-target form node)
  (or (and (eq? (call-loop node) 'local)
           (let ((name (cadr (cadr node))))
             (find (lambda (target) (eq? (loop-name target) name)) (form-loop-targets form))))
      (let ((ir (form-ir form)))
        (make-loop-target
          #f
          (lambda-params ir)
          (not (lambda-rest ir))
          #t
          ;; The fast form boxes its parameters at the top of its loop, as on
          ;; entry. The twin receives them from a frame already boxed and never
          ;; boxes on entry, so it gives a boxed parameter a fresh box here --
          ;; either way each iteration has its own, as a fresh call would.
          (lambda (param value)
            (list 'assign (js (js-local form param))
                  (if (and (twin? form) (boxed-local? form param)) (js "[" value "]") value)))
          (if (twin? form) (list 'goto 0) (list 'continue "$loop"))))))

;; /**
;;  * The statements that make a tail call a jump: new values into the
;;  * parameters, then the jump. Every argument is evaluated before any
;;  * parameter is assigned, since an argument may read a parameter an earlier
;;  * assignment would clobber -- a loop that swaps two arguments is the plain
;;  * case. A value no assignment can disturb is used as it is, and a parameter
;;  * passed back unchanged is not assigned at all.
;;  * @param {form} form - The emission.
;;  * @param {list} args - The argument expressions.
;;  * @param {loop-target} target - The loop.
;;  * @returns {list} The statements, in order.
;;  */
(define (loop-back! form args target)
  (let walk ((args args) (params (loop-params target)) (copies '()) (assigns '()))
    (if (null? args)
        (append (reverse copies) (reverse assigns) (list (loop-jump target)))
        (let ((value (car args)) (param (car params)))
          (cond ((and (equal? value (js (js-local form param))) (not (boxed-local? form param)))
                 (walk (cdr args) (cdr params) copies assigns))
                ((settled? value)
                 (walk (cdr args) (cdr params) copies
                       (cons ((loop-assign target) param value) assigns)))
                (else
                 (let ((t (temp! form)))
                   (walk (cdr args) (cdr params)
                         (cons (list 'assign (js t) value) copies)
                         (cons ((loop-assign target) param (js t)) assigns)))))))))

;; /**
;;  * A call's loop tag: 'local or 'global when it is a tail call to the loop it
;;  * is in, else #f. The calls lowering synthesizes carry no tag at all.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {symbol|boolean} The tag.
;;  */
(define (call-loop node)
  (let ((rest (cddddr node)))
    (and (pair? rest) (car rest))))

;; /**
;;  * A call's source span: that of the application it was lowered from, or #f.
;;  * The calls lowering synthesizes carry none.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {object|boolean} The span.
;;  */
(define (call-span node)
  (let ((rest (cddddr node)))
    (and (pair? rest) (pair? (cdr rest)) (cadr rest))))

;; /**
;;  * Emits a `letrec` loop inside this procedure rather than as a procedure of
;;  * its own. The lowering marks a group so when its one lambda is only ever
;;  * running as a loop entered from here (`inline-loop?` in `ir.scm`), so its
;;  * parameters become this procedure's locals, entering is their first
;;  * assignment, and its looping calls jump back to its head. Nothing is
;;  * allocated to enter it -- for `assq`, whose loop usually runs twice,
;;  * entering was nearly the whole cost. The head does what a fresh call would:
;;  * boxes boxed parameters and makes the boxes for internal definitions.
;;  *
;;  * A loop whose value is wanted leaves rather than returns: each way out of
;;  * its body puts its value in `result` and breaks out of the loop, in the
;;  * twin jumps to a block after it (`emit-return!`), and the code after the
;;  * loop goes on from there. Such a loop, and any loop inside one, is not run
;;  * on raw doubles or small integers: that copy of the loop comes before the
;;  * labelled one and leaves only by returning (`emit-loop-copy!`).
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `letrec` IR node marked inline.
;;  * @param {symbol|boolean} result - The temporary that takes the loop's
;;  *   value, if it is wanted; #f for a loop in tail position.
;;  * @returns {unspecified}
;;  */
(define (emit-inline-loop! form node result)
  (let* ((lam (car (caddr node)))
         (name (car (cadr node)))
         (params (lambda-params lam))
         (entries (caddr (cadddr node)))
         (entry (emit-operands! form entries)))
    (for-each (lambda (param value)
                (declare! form (js-local form param))
                (emit! form (list 'assign (js (js-local form param)) value)))
              params entry)
    ;; The loop, from its head, is in the scope of its procedure.
    (with-scope-of form lam
      (lambda ()
        (if (and (not (twin? form)) (not result) (not (form-exit form)) (not (in-loop-copy? form))
                 (pure-loop-body? form (lambda-body lam) name))
            (let* ((body (lambda-body lam))
                   (doubles (if (any inexact-constant? (cons body entries))
                                (double-loop-variables form params entries body)
                                '()))
                   (smalls (small-loop-variables form params entries body doubles))
                   (reals (if (pair? doubles) (double-partners form params body doubles smalls) '())))
              (if (or (pair? doubles) (pair? smalls))
                  (emit-loop-copy! form name params doubles smalls reals body))))
        (let* ((join (and result (twin? form) (new-block! form)))
               (outer-exit (form-exit form)))
          (let-values (((target leave) (enter-inline-loop! form name params join)))
            (for-each (lambda (param)
                        (if (boxed-local? form param)
                            (emit! form (list 'assign (js (js-local form param)) (js "[" (js-local form param) "]")))))
                      params)
            (emit-define-boxes! form (lambda-body lam))
            (if result (set-form-exit! form (cons result leave)))
            (set-form-loop-targets! form (cons target (form-loop-targets form)))
            (emit-statement! form (lambda-body lam))
            (set-form-loop-targets! form (cdr (form-loop-targets form)))
            (set-form-exit! form outer-exit)
            ;; The fast form's loop is a labelled `for`, closed here; every
            ;; path through its body has returned, left or jumped back by
            ;; then. The twin's head is a block, and its blocks already end in
            ;; jumps; the code after a loop whose value is wanted goes on in
            ;; the block its ways out jump to.
            (if (not (twin? form)) (emit! form (list 'close)))
            (if join (switch-to! form join))))))))

;; /**
;;  * Opens an inline loop and returns its target, and the statement that leaves
;;  * it for the code after it. In the fast form it is a labelled `for`, left by
;;  * a `break`; in the twin its head is a block of its own, since block zero is
;;  * the procedure's entry, which a loop inside it must not re-run, and it is
;;  * left by a jump to the block after it, if it has one.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name.
;;  * @param {list} params - The loop's parameters.
;;  * @param {integer|boolean} join - In the twin, the block after the loop,
;;  *   or #f if a loop in tail position has none.
;;  * @returns {list} Two values: the target, and the statement that leaves
;;  *   the loop, or #f.
;;  */
(define (enter-inline-loop! form name params join)
  (let ((plain (lambda (param value) (list 'assign (js (js-local form param)) value))))
    (if (twin? form)
        (let ((head (new-block! form)))
          (emit! form (list 'goto head))
          (switch-to! form head)
          (values (make-loop-target name params #t #f plain (list 'goto head))
                  (and join (list 'goto join))))
        (let ((label (begin (set-form-labels! form (+ (form-labels form) 1))
                            (string-append "$loop" (number->string (form-labels form))))))
          (emit! form (list 'open-loop label))
          (values (make-loop-target name params #t #f plain (list 'continue label))
                  (list 'break label))))))

;; ---------------------------------------------------------------------------
;; Loops on raw doubles and small integers
;; ---------------------------------------------------------------------------
;;
;; An inexact real whose value is an integer is boxed
;; (src/core/interpreter/number_representation.js), so a loop whose variables
;; are inexact reals -- summing doubles, iterating a fractal -- allocates a box
;; whenever one lands on an integer, and V8, finding a variable sometimes a
;; double and sometimes a box, stops keeping its doubles in registers: a loop
;; over integral doubles ran ten times slower boxed than raw. So the fast form
;; runs such a loop on raw doubles first: those of its variables that provably
;; stay inexact, and the `let`s in its body that hold such values, are held
;; unboxed, and a value is boxed only where it leaves the loop. Only a loop
;; whose body calls nothing but inlined primitives and itself, and makes no
;; procedure, is run so: it has no point where a continuation could be
;; captured, which would save the raw doubles into a frame as though they were
;; Scheme values, and nothing outside it can see them. It is entered when its
;; variables arrive inexact and the operators it uses are still the
;; primitives; were one rebound while it runs, it boxes its variables and goes
;; on as the ordinary loop, which follows it.
;;
;; The same copy holds a loop's small integers, those that fit in 32 bits:
;; its variables that arrive so, and that each looping call passes a sum or
;; difference of such values, and the locals bound outside it that it adds,
;; subtracts or compares with them. Every arithmetic expansion tests that its
;; operands are small integers or else numbers whose result is exact, and
;; calls the general operation if neither holds; with that call in it, or the
;; second test, V8 keeps the loop's integers tagged and rechecks them at
;; every step, though the call is never made: `sum` in benchmarks/r7rs/src
;; took 2.3 times as long so, and with the second test but no call no less
;; (benchmarks/results/slow-paths-2026-11-26/). In the copy the loop's small
;; integers are tested as it is entered and again at the head of every
;; iteration, and `+`, `-` and the comparisons of them are JavaScript's
;; operators alone: the sum or difference of two small integers is exact, and
;; of sums nested no deeper than `small-depth-limit` too. When one is no
;; longer small -- a sum passed 32 bits -- the copy leaves at the head of the
;; iteration, where nothing of it has run, and the ordinary loop goes on from
;; the same values, which are Scheme's already.

;; /**
;;  * The operators a raw double takes, by the Scheme name, and their
;;  * JavaScript operators: arithmetic, then comparisons.
;;  */
(define double-operators
  '((+ . "+") (- . "-") (* . "*") (< . "<") (> . ">") (<= . "<=") (>= . ">=") (= . "===")))

;; /**
;;  * Whether an operator is arithmetic a raw double takes, with an inexact
;;  * result.
;;  * @param {symbol} name - The Scheme name.
;;  * @returns {boolean}
;;  */
(define (double-arithmetic? name)
  (and (memq name '(+ - *)) #t))

;; /**
;;  * The JavaScript operator of one of `double-operators`.
;;  * @param {symbol} name - The Scheme name.
;;  * @returns {string}
;;  */
(define (operator-text name)
  (cdr (assq name double-operators)))

;; /**
;;  * The primitive a call applies, by its name, where the call is inlined: to a
;;  * global whose binding is guarded, with an expansion for these operands; or
;;  * #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (inlined-operator form node)
  (let ((fn (cadr node))
        (u (form-unit form)))
    (and (eq? (car fn) 'global)
         (memq (cadr fn) (unit-guarded u))
         (let ((name (global-written-name (unit-library-globals u) (cadr fn))))
           (and (inline-expansion name (caddr node)) name)))))

;; /**
;;  * Whether a node is an inexact real held as a raw double where `doubles`
;;  * are held so: an inexact constant; such a local; or `+`, `-` or `*` of two
;;  * operands, one such a node and the other one too or an exact integer
;;  * constant, which R7RS makes an inexact result.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @returns {boolean}
;;  */
(define (double-node? form node doubles)
  (case (car node)
    ((const) (let ((v (cadr node))) (and (real? v) (inexact? v))))
    ((local) (and (memq (cadr node) doubles) #t))
    ((call)
     (let ((op (and (not (call-loop node)) (inlined-operator form node)))
           (args (caddr node)))
       (and op (double-arithmetic? op) (= (length args) 2)
            (or (and (double-node? form (car args) doubles) (real-operand? form (cadr args) doubles))
                (and (real-operand? form (car args) doubles) (double-node? form (cadr args) doubles))))))
    (else #f)))

;; /**
;;  * Whether a node can be an operand of arithmetic on raw doubles: one
;;  * `double-node?` accepts, an exact integer constant, which R7RS converts to
;;  * inexact there, or a local the copy of a loop holds a double of
;;  * (`form-reals`), which arrived a number held as a double, exact or not.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @returns {boolean}
;;  */
(define (real-operand? form node doubles)
  (or (double-node? form node doubles)
      (and (eq? (car node) 'const) (exact-integer? (cadr node)))
      (and (eq? (car node) 'local) (assq (cadr node) (form-reals form)) #t)))

;; /**
;;  * The JavaScript expression of a node's raw double, for a node
;;  * `real-operand?` accepts. Nothing in it has an effect, so it needs no
;;  * temporaries.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-double form node)
  (case (car node)
    ((const) (js "(" (js-number (inexact (cadr node))) ")"))
    ((local) (let ((real (assq (cadr node) (form-reals form))))
               (js (if real (cdr real) (js-local form (cadr node))))))
    (else
     (let ((args (caddr node)))
       (js "(" (emit-double form (car args)) " " (operator-text (inlined-operator form node)) " "
           (emit-double form (cadr args)) ")")))))

;; /**
;;  * Whether a `let` holds a raw double: inside a loop on raw doubles, where
;;  * its initializer is one.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `let` IR node.
;;  * @returns {boolean}
;;  */
(define (double-let? form node)
  (and (pair? (form-doubles form))
       (double-node? form (caddr node) (form-doubles form))))

;; /**
;;  * Binds a `let`'s local to its initializer's raw double, in a variable of
;;  * the copy's own (`copy-variable!`), and emits what is in its scope with
;;  * the local held raw.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The local.
;;  * @param {list} init - The initializer's IR node.
;;  * @param {procedure} thunk - Emits the scope, and returns what it returns.
;;  * @returns {*} What `thunk` returns.
;;  */
(define (with-double form name init thunk)
  (let ((own (copy-variable! form name "_double")))
    (emit! form (list 'assign (js own) (emit-double form init)))
    (let ((outer (form-doubles form))
          (outer-own (form-own form)))
      (set-form-doubles! form (cons name outer))
      (set-form-own! form (cons (cons name own) outer-own))
      (let ((result (thunk)))
        (set-form-doubles! form outer)
        (set-form-own! form outer-own)
        result))))

;; /**
;;  * Inside a loop on raw doubles, a call the raw doubles serve: arithmetic of
;;  * them, its raw result boxed for the value wanted; or a comparison of them,
;;  * made on the raw doubles; else #f, for the ordinary expansion.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression, or #f.
;;  */
(define (emit-double-inline form node)
  (let ((doubles (form-doubles form))
        (args (caddr node)))
    (cond ((double-node? form node doubles)
           (js "R.inexactReal(" (emit-double form node) ")"))
          ((let ((op (and (not (call-loop node)) (inlined-operator form node))))
             (and op (assq op double-operators) (not (double-arithmetic? op)) (= (length args) 2)
                  (real-operand? form (car args) doubles) (real-operand? form (cadr args) doubles)
                  (or (double-node? form (car args) doubles) (double-node? form (cadr args) doubles))
                  op))
           => (lambda (op)
                (js "(" (emit-double form (car args)) " " (operator-text op) " "
                    (emit-double form (cadr args)) ")")))
          (else #f))))

;; /**
;;  * How deep sums and differences of small integers may nest in the copy of a
;;  * loop: a small integer is under 2^31 in magnitude, a sum or difference of
;;  * two values under 2^n is under 2^(n+1), and every integer under 2^53 is
;;  * exact as a double.
;;  */
(define small-depth-limit 20)

;; /**
;;  * Whether a value is a small integer, an exact integer in 32 bits, as
;;  * `(x | 0) === x` finds one.
;;  * @param {*} value - The value.
;;  * @returns {boolean}
;;  */
(define (small-integer? value)
  (and (exact-integer? value) (<= -2147483648 value 2147483647)))

;; /**
;;  * How deeply a node nests sums and differences of small integers, where
;;  * `smalls` are held so: 0 for such a local or a small constant, and for `+`
;;  * or `-` of two such nodes one more than the deeper; or #f for any other
;;  * node, and past `small-depth-limit`.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {integer|boolean}
;;  */
(define (small-depth form node smalls)
  (case (car node)
    ((local) (and (memq (cadr node) smalls) 0))
    ((const) (and (small-integer? (cadr node)) 0))
    ((call)
     (let ((args (caddr node))
           (op (and (not (call-loop node)) (inlined-operator form node))))
       (and (memq op '(+ -))
            (= (length args) 2)
            (let ((a (small-depth form (car args) smalls))
                  (b (small-depth form (cadr args) smalls)))
              (and a b (< (max a b) small-depth-limit) (+ (max a b) 1))))))
    (else #f)))

;; /**
;;  * The JavaScript expression of a node `small-depth` accepts. Nothing in it
;;  * has an effect, so it needs no temporaries.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @returns {list} The expression.
;;  */
(define (emit-small form node)
  (case (car node)
    ((const) (js "(" (number->string (cadr node)) ")"))
    ((local) (js (js-local form (cadr node))))
    (else
     (let ((args (caddr node)))
       (js "(" (emit-small form (car args)) " " (operator-text (inlined-operator form node)) " "
           (emit-small form (cadr args)) ")")))))

;; /**
;;  * The operator of a call the copy of a loop does with JavaScript's own, on
;;  * small integers: `+` or `-` of two, within `small-depth-limit`, or a
;;  * comparison of two; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {symbol|boolean} The operator, or #f.
;;  */
(define (small-operation form node smalls)
  (let ((args (caddr node))
        (op (and (not (call-loop node)) (inlined-operator form node))))
    (and op
         (assq op double-operators)
         (not (eq? op '*))
         (= (length args) 2)
         (small-depth form (car args) smalls)
         (small-depth form (cadr args) smalls)
         (or (not (memq op '(+ -))) (small-depth form node smalls))
         op)))

;; /**
;;  * Inside the copy of a loop, a call its small integers serve, as
;;  * JavaScript's operator; else #f, for another expansion.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {list|boolean} The expression, or #f.
;;  */
(define (emit-small-inline form node)
  (let ((op (small-operation form node (form-smalls form))))
    (and op
         (let ((args (caddr node)))
           (js "(" (emit-small form (car args)) " " (operator-text op) " " (emit-small form (cadr args)) ")")))))

;; /**
;;  * The locals the copy of a loop holds as small integers, given those it
;;  * holds as raw doubles: the loop's variables that each arrive as a small
;;  * constant or as a value tested when the loop is entered, and that each
;;  * looping call passes a sum or difference of small integers, where the
;;  * locals under consideration are small; and the locals bound outside the
;;  * loop that its body adds, subtracts or compares, tested on entry too.
;;  * None, unless some variable of the loop is held so; and none in a loop
;;  * not on raw doubles whose body does arithmetic on anything else. Holding
;;  * only its counter, the copy of the loop on complex numbers in `mbrotZ` in
;;  * benchmarks/r7rs/src gained nothing on the rest, and the second copy of
;;  * that arithmetic took the budget V8 has for inlining into the procedure:
;;  * 12% slower, built ahead of time.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @returns {list} The locals.
;;  */
(define (small-loop-variables form params entries body doubles)
  (let* ((eligible? (lambda (name) (not (or (memq name doubles) (boxed-local? form name)))))
         (candidates (append (filter-map (lambda (param entry)
                                           (and (eligible? param)
                                                (or (not (eq? (car entry) 'const))
                                                    (small-integer? (cadr entry)))
                                                param))
                                         params entries)
                             (filter eligible? (small-operand-locals form body params))))
         (smalls (small-fixed-point form params body candidates)))
    (if (and (any (lambda (param) (memq param smalls)) params)
             (or (pair? doubles) (not (other-arithmetic? form body smalls))))
        smalls
        '())))

;; /**
;;  * Whether a loop's body adds, subtracts, multiplies or compares anything
;;  * but small integers: calls an operator of `double-operators` in a way
;;  * that is no `small-operation`.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {boolean}
;;  */
(define (other-arithmetic? form node smalls)
  (let walk ((node node))
    (case (car node)
      ((if) (any walk (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (any walk (cadr node)))
      ((let) (or (walk (caddr node)) (walk (cadddr node))))
      ((call) (or (let ((op (and (not (call-loop node)) (inlined-operator form node))))
                    (and op (assq op double-operators) (not (small-operation form node smalls)) #t))
                  (any walk (caddr node))))
      (else #f))))

;; /**
;;  * The locals bound outside a loop that its body adds, subtracts or
;;  * compares: those the copy could hold as small integers. A bound it
;;  * multiplies by, which the copy leaves to the expansion, would only be
;;  * tested, and keep the copy from being entered when it is not small.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} bound - The locals bound in the loop where it is.
;;  * @returns {list} The locals, each once.
;;  */
(define (small-operand-locals form node bound)
  (delete-duplicates
    (let walk ((node node) (bound bound))
      (case (car node)
        ((if) (append-map (lambda (n) (walk n bound)) (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map (lambda (n) (walk n bound)) (cadr node)))
        ((let) (append (walk (caddr node) bound) (walk (cadddr node) (cons (cadr node) bound))))
        ((call)
         (let* ((args (caddr node))
                (op (and (not (call-loop node)) (inlined-operator form node))))
           (append (if (and op (assq op double-operators) (not (eq? op '*)))
                       (filter-map (lambda (arg)
                                     (and (eq? (car arg) 'local) (not (memq (cadr arg) bound)) (cadr arg)))
                                   args)
                       '())
                   (append-map (lambda (n) (walk n bound)) args))))
        (else '())))))

;; /**
;;  * The locals that are operands of the calls in a loop's body the copy does
;;  * on small integers (`small-operation`), where `smalls` are held so.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {list} The locals, perhaps repeated.
;;  */
(define (small-operands form node smalls)
  (let walk ((node node))
    (case (car node)
      ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map walk (cadr node)))
      ((let) (append (walk (caddr node)) (walk (cadddr node))))
      ((call) (append (if (small-operation form node smalls)
                          (filter-map (lambda (arg) (and (eq? (car arg) 'local) (cadr arg))) (caddr node))
                          '())
                      (append-map walk (caddr node))))
      (else '()))))

;; /**
;;  * The greatest fixed point of the locals a loop's copy holds as small
;;  * integers, from the candidates down: those of the loop's variables some
;;  * looping call passes anything but a sum or difference of small integers,
;;  * and those bound outside the loop that no operation on small integers
;;  * uses, are dropped until none is. A local bound outside is only tested,
;;  * as the copy is entered, and one an operation on other values uses -- a
;;  * flonum bound a loop on raw doubles compares its doubles with, say --
;;  * would only keep the copy from being entered.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @param {list} candidates - The locals taken to be small at first.
;;  * @returns {list} Those that are.
;;  */
(define (small-fixed-point form params body candidates)
  (let* ((used (small-operands form body candidates))
         (failing
          (append
           (filter (lambda (name) (not (or (memq name params) (memq name used)))) candidates)
           (let walk ((node body))
             (case (car node)
               ((if) (append-map walk (list (cadr node) (caddr node) (cadddr node))))
               ((seq) (append-map walk (cadr node)))
               ((let) (append (walk (caddr node)) (walk (cadddr node))))
               ((call)
                (let ((args (caddr node)))
                  (append (append-map walk args)
                          (cond ((not (call-loop node)) '())
                                ((not (= (length args) (length params))) params)
                                (else (filter-map (lambda (param arg)
                                                    (and (memq param candidates)
                                                         (not (small-depth form arg candidates))
                                                         param))
                                                  params args))))))
               (else '()))))))
    (if (any (lambda (name) (memq name candidates)) failing)
        (small-fixed-point form params body
                           (filter (lambda (name) (not (memq name failing))) candidates))
        candidates)))

;; /**
;;  * Whether an IR node holds an inexact constant: a loop that does is one
;;  * whose variables may be doubles. Any other -- counting over integers, say,
;;  * whose variables could be inexact only if they arrived so -- is not run on
;;  * raw doubles at all, rather than carry a second copy whose test fails.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (inexact-constant? node)
  (case (car node)
    ((const) (let ((v (cadr node))) (and (real? v) (inexact? v))))
    ((if) (any inexact-constant? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (any inexact-constant? (cadr node)))
    ((let) (or (inexact-constant? (caddr node)) (inexact-constant? (cadddr node))))
    ((call) (any inexact-constant? (caddr node)))
    (else #f)))

;; /**
;;  * Whether a loop's body calls nothing but inlined primitives and the loop
;;  * itself, and makes no procedure: one that can run on raw doubles.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {symbol} name - The loop's name.
;;  * @returns {boolean}
;;  */
(define (pure-loop-body? form node name)
  (define (pure? n) (pure-loop-body? form n name))
  (case (car node)
    ((const local global) #t)
    ((if) (every pure? (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (every pure? (cadr node)))
    ((let) (and (pure? (caddr node)) (pure? (cadddr node))))
    ;; A looping call is its own iteration only if it calls this loop, not one
    ;; around it.
    ((call) (and (every pure? (caddr node))
                 (if (call-loop node)
                     (and (eq? (call-loop node) 'local) (eq? (cadr (cadr node)) name))
                     (and (inlined-operator form node) #t))))
    (else #f)))

;; /**
;;  * The locals a loop on raw doubles holds raw: the loop's variables that
;;  * provably stay inexact -- each arrives as an inexact constant or as a value
;;  * tested when the loop is entered, and each looping call passes it a raw
;;  * double where the locals under consideration are raw -- and those locals
;;  * bound outside the loop, tested on entry too, that some of the loop's
;;  * variables need raw to be held raw themselves. None, unless some loop
;;  * variable is held raw.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} entries - The IR nodes of their first values.
;;  * @param {list} body - The loop's body.
;;  * @returns {list} The locals.
;;  */
(define (double-loop-variables form params entries body)
  (let* ((outer (filter (lambda (name) (not (boxed-local? form name)))
                        (operand-locals form body params)))
         (raw (double-fixed-point form params body
                                  (append (filter-map (lambda (param entry)
                                                        (and (or (not (eq? (car entry) 'const))
                                                                 (let ((v (cadr entry)))
                                                                   (and (real? v) (inexact? v))))
                                                             param))
                                                      params entries)
                                          outer)))
         (raw-params (lambda (locals) (filter (lambda (param) (memq param locals)) params))))
    (if (null? (raw-params raw))
        '()
        ;; An outer local the loop's variables do not need raw would only be
        ;; tested, and fail the test when it is exact: an exact bound the
        ;; loop counts to, say.
        (fold (lambda (local kept)
                (if (memq local kept)
                    (let ((without (double-fixed-point form params body (delete local kept))))
                      (if (equal? (raw-params without) (raw-params kept)) without kept))
                    kept))
              raw outer))))

;; /**
;;  * The greatest fixed point of the locals a loop holds raw, from the
;;  * candidates down: those the loop's variables no looping call passes a raw
;;  * double are dropped until none is.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @param {list} candidates - The locals taken to be raw at first.
;;  * @returns {list} Those that are.
;;  */
(define (double-fixed-point form params body candidates)
  (let ((failing (loop-back-failures form params candidates body)))
    (if (null? failing)
        candidates
        (double-fixed-point form params body
                            (filter (lambda (name) (not (memq name failing))) candidates)))))

;; /**
;;  * The locals bound outside a loop that its body passes to arithmetic or a
;;  * comparison: the outer locals a loop on raw doubles could hold raw.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @param {list} bound - The locals bound in the loop where it is.
;;  * @returns {list} The locals, each once.
;;  */
(define (operand-locals form node bound)
  (delete-duplicates
    (let walk ((node node) (bound bound))
      (case (car node)
        ((if) (append-map (lambda (n) (walk n bound)) (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map (lambda (n) (walk n bound)) (cadr node)))
        ((let) (append (walk (caddr node) bound) (walk (cadddr node) (cons (cadr node) bound))))
        ((call)
         (let* ((args (caddr node))
                (op (and (not (call-loop node)) (inlined-operator form node))))
           (append (if (and op (assq op double-operators))
                       (filter-map (lambda (arg)
                                     (and (eq? (car arg) 'local) (not (memq (cadr arg) bound)) (cadr arg)))
                                   args)
                       '())
                   (append-map (lambda (n) (walk n bound)) args))))
        (else '())))))

;; /**
;;  * The locals bound outside a loop that its copy on raw doubles holds a
;;  * double of, beside the locals it holds raw: those the body takes as an
;;  * operand of arithmetic or a comparison beside an inexact real held raw, and
;;  * that the copy does not hold raw itself -- a bound it compares a double
;;  * with, say, which the loop's variables do not need raw
;;  * (`double-loop-variables`), and which, held raw, would fail the test as
;;  * the copy is entered whenever it is exact, and boxed again after it would
;;  * come back inexact. Its double, in a variable of the copy's own, made as
;;  * the copy is entered if the local is a number held as a double, exact or
;;  * not, makes the operation JavaScript's (`real-operand?`), and the local is
;;  * left as it was. Not one the copy holds as a small integer, nor a boxed
;;  * one.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} body - The loop's body.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @returns {list} The locals, each once.
;;  */
(define (double-partners form params body doubles smalls)
  (delete-duplicates
    (let walk ((node body) (bound params) (doubles doubles))
      (case (car node)
        ((if) (append-map (lambda (n) (walk n bound doubles)) (list (cadr node) (caddr node) (cadddr node))))
        ((seq) (append-map (lambda (n) (walk n bound doubles)) (cadr node)))
        ((let) (append (walk (caddr node) bound doubles)
                       (walk (cadddr node) (cons (cadr node) bound)
                             (if (double-node? form (caddr node) doubles) (cons (cadr node) doubles) doubles))))
        ((call)
         (let* ((args (caddr node))
                (op (and (not (call-loop node)) (inlined-operator form node)))
                ;; The local an operand names, if the other operand is a raw
                ;; double and the local is one to hold a double of.
                (partner (lambda (arg other)
                           (and (eq? (car arg) 'local)
                                (let ((name (cadr arg)))
                                  (and (not (memq name bound)) (not (memq name doubles))
                                       (not (memq name smalls)) (not (boxed-local? form name))
                                       (double-node? form other doubles)
                                       name))))))
           (append (if (and op (assq op double-operators) (= (length args) 2))
                       (filter (lambda (name) name)
                               (list (partner (car args) (cadr args)) (partner (cadr args) (car args))))
                       '())
                   (append-map (lambda (n) (walk n bound doubles)) args))))
        (else '())))))

;; /**
;;  * The variables of `candidates` some looping call in a body does not pass a
;;  * raw double, where the candidates, and the `let`s holding raw doubles, are
;;  * raw; all of the loop's variables for a looping call of another arity.
;;  * @param {form} form - The emission.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} candidates - Those taken to be raw.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The variables, perhaps repeated.
;;  */
(define (loop-back-failures form params candidates node)
  (let walk ((node node) (doubles candidates))
    (case (car node)
      ((if) (append-map (lambda (n) (walk n doubles)) (list (cadr node) (caddr node) (cadddr node))))
      ((seq) (append-map (lambda (n) (walk n doubles)) (cadr node)))
      ((let) (append (walk (caddr node) doubles)
                     (walk (cadddr node) (if (double-node? form (caddr node) doubles)
                                             (cons (cadr node) doubles)
                                             doubles))))
      ((call)
       (let ((args (caddr node)))
         (append (append-map (lambda (n) (walk n doubles)) args)
                 (cond ((not (call-loop node)) '())
                       ((not (= (length args) (length params))) params)
                       (else (filter-map (lambda (param arg)
                                           (and (memq param candidates)
                                                (not (double-node? form arg doubles))
                                                param))
                                         params args))))))
      (else '()))))

;; /**
;;  * The indices of the globals a loop's body applies as operators of raw
;;  * doubles, whose bindings the loop on raw doubles needs intact: all but
;;  * those nothing can change (`unit-fixed`), which have no cell to test.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node of the body.
;;  * @returns {list} The indices, perhaps repeated.
;;  */
(define (operator-indices form node)
  (case (car node)
    ((if) (append-map (lambda (n) (operator-indices form n)) (list (cadr node) (caddr node) (cadddr node))))
    ((seq) (append-map (lambda (n) (operator-indices form n)) (cadr node)))
    ((let) (append (operator-indices form (caddr node)) (operator-indices form (cadddr node))))
    ((call)
     (append (append-map (lambda (n) (operator-indices form n)) (caddr node))
             (let ((op (and (not (call-loop node)) (inlined-operator form node))))
               (if (and op (assq op double-operators)
                        (not (memq (cadr (cadr node)) (unit-fixed (form-unit form)))))
                   (list (global-index (form-unit form) (cadr (cadr node))))
                   '()))))
    (else '())))

;; /**
;;  * Emits the copy of a loop on raw doubles and small integers before the
;;  * ordinary loop: entered when the loop's locals in `doubles` arrive
;;  * inexact, those in `smalls` small, and the operators it uses are intact,
;;  * its doubles unboxed; it returns from the procedure as the loop would, and
;;  * at the head of each iteration, were an operator rebound or one of its
;;  * variables in `smalls` no longer small, leaves, boxes its doubles and goes
;;  * on in the ordinary loop.
;;  *
;;  * What it holds raw or small it holds in variables of its own
;;  * (`copy-variable!`), which give the ordinary loop's theirs only as it
;;  * leaves: JavaScriptCore predicts a variable's type from all its uses, and
;;  * took the shared ones for boxes or for any exact integer there.
;;  *
;;  * Each value it holds raw is unboxed as it is entered under a unary `+`,
;;  * which makes it a number to the engine: JavaScriptCore predicts the
;;  * conditional's value from both its arms, one of which has only ever seen a
;;  * box, and so compared the loop's doubles by its generic path, `sumfp` in
;;  * benchmarks/r7rs/src 4.7 times as long in Safari as with the `+`. V8, which
;;  * follows what each operation has seen, is the same either way.
;;  *
;;  * Nothing in the loop boxes a value or calls anything: a way out of it
;;  * breaks out, and what it returns is made after the loop
;;  * (`deferred-exits`), as the boxing for the ordinary loop is; and the test
;;  * that an operator is intact is JavaScript's rather than a Scheme value's.
;;  * Either, in a branch of the loop, kept V8 from holding the variables raw
;;  * -- once the boxing had been inlined, as it is in a program that has made
;;  * boxes before -- and made `sumfp` in benchmarks/r7rs/src seven times
;;  * slower.
;;  * @param {form} form - The emission.
;;  * @param {symbol} name - The loop's name, which its looping calls call.
;;  * @param {list} params - The loop's variables.
;;  * @param {list} doubles - The locals held as raw doubles.
;;  * @param {list} smalls - The locals held as small integers.
;;  * @param {list} reals - The locals bound outside the loop it holds a double
;;  *   of, beside them (`double-partners`).
;;  * @param {list} body - The loop's body.
;;  * @returns {unspecified}
;;  */
(define (emit-loop-copy! form name params doubles smalls reals body)
  (let* ((intact (map (lambda (index) (js "W" index ".intact"))
                      (delete-duplicates (operator-indices form body))))
         (inexact-test (lambda (local)
                         (let ((v (js-local form local)))
                           (js "((typeof " v " === 'number' && !Number.isInteger(" v ")) || " v
                               " instanceof R.Flonum)"))))
         ;; A number held as a double, exact or not, whose double is exactly
         ;; its value: neither a rational nor an integer past 2^53.
         (real-test (lambda (local)
                      (let ((v (js-local form local)))
                        (js "(typeof " v " === 'number' || " v " instanceof R.Flonum)"))))
         (real-doubles (map (lambda (local) (cons local (symbol->string (unshared-temp! form)))) reals))
         (small-test (lambda (v) (js "(typeof " v " === 'number' && (" v " | 0) === " v ")")))
         (small-params (filter (lambda (param) (memq param smalls)) params))
         ;; Each local the copy holds raw, and each of the loop's variables it
         ;; holds small, in a variable of its own: the ordinary loop's are
         ;; left as they were, and given the copy's values only if it leaves.
         ;; A local bound outside the loop and held small is only read.
         (own (append (map (lambda (local) (cons local (copy-variable! form local "_double"))) doubles)
                      (map (lambda (param) (cons param (copy-variable! form param "_small"))) small-params)))
         (own-name (lambda (local) (cdr (assq local own))))
         ;; At the head of an iteration: the operators intact, and the loop's
         ;; variables still small. Locals bound outside it cannot change.
         (staying (append intact (map (lambda (param) (small-test (own-name param))) small-params)))
         (number (begin (set-form-labels! form (+ (form-labels form) 1))
                        (number->string (form-labels form))))
         (label (string-append (if (pair? doubles) "$doubles" "$smalls") number))
         (leave (string-append "$leave" number))
         (body-statements
          (collect-statements form
            (lambda ()
              (set-form-doubles! form doubles)
              (set-form-smalls! form smalls)
              (set-form-reals! form real-doubles)
              (set-form-own! form own)
              (set-form-loop-targets!
                form
                (cons (make-loop-target name params #t #f
                                        (lambda (param value) (list 'assign (js (js-local form param)) value))
                                        (list 'continue label))
                      (form-loop-targets form)))
              (emit-statement! form body)
              (set-form-loop-targets! form (cdr (form-loop-targets form)))
              (set-form-doubles! form '())
              (set-form-smalls! form '())
              (set-form-reals! form '())
              (set-form-own! form '()))))
         ;; A copy on raw doubles makes what it returns after the loop, so as
         ;; to box nothing in it; one on small integers alone boxes nothing,
         ;; and returns where the ordinary loop does.
         (note (and (pair? doubles) (> (return-count body-statements) 1) (symbol->string (unshared-temp! form)))))
    (let-values (((loop-statements returns) (if (pair? doubles)
                                                (deferred-exits body-statements label note)
                                                (values body-statements '()))))
      (let ((statements
             (append
              (map (lambda (local)
                     (let ((v (js-local form local)))
                       (list 'assign (js (own-name local)) (js "+(typeof " v " === 'number' ? " v " : " v ".value)"))))
                   doubles)
              ;; The double of a local the copy holds one of, in a variable of
              ;; its own: the local, exact or not, is left as it was.
              (map (lambda (real)
                     (let ((v (js-local form (car real))))
                       (list 'assign (js (cdr real)) (js "+(typeof " v " === 'number' ? " v " : " v ".value)"))))
                   real-doubles)
              ;; The same value, as the entry test found, but V8 then knows
              ;; the variable for a 32-bit integer at the head of the loop
              ;; and drops the guard's test of it there. Not knowing what
              ;; the procedure was given, it kept the test, which cost `sum`
              ;; in benchmarks/r7rs/src half its speed wherever its loop was
              ;; not inlined into the caller.
              (map (lambda (param)
                     (list 'assign (js (own-name param)) (js (js-local form param) " | 0")))
                   small-params)
              (if (pair? staying) (list (list 'open-block leave)) '())
              (list (list 'open-loop label))
              ;; Placed where the body's first statement is, so that a
              ;; debugger stepping round the loop goes from the last step to
              ;; the test, as in the ordinary loop, and not back to the head.
              (if (pair? staying)
                  (let ((guard (list 'guarded (js "!(" (all-of staying) ")")
                                     (list (list 'break leave)))))
                    (list (if (pair? loop-statements) (with-span-of (car loop-statements) guard) guard)))
                  '())
              loop-statements
              (list (list 'close))
              (exit-statements note returns)
              ;; Reached only by the break out of the block: every way out of
              ;; the loop returns, and every other path through it goes round
              ;; again. The ordinary loop goes on from the copy's values, a
              ;; raw double boxed; a local bound outside the loop is as it was.
              (if (pair? staying)
                  (cons (list 'close)
                        (filter-map (lambda (param)
                                      (cond ((memq param doubles)
                                             (list 'assign (js (js-local form param))
                                                   (js "R.inexactReal(" (own-name param) ")")))
                                            ((memq param smalls)
                                             (list 'assign (js (js-local form param)) (js (own-name param))))
                                            (else #f)))
                                    params))
                  '()))))
        (emit! form (list 'if (all-of (append (map inexact-test doubles)
                                              (map (lambda (local) (small-test (js-local form local))) smalls)
                                              (map real-test reals) intact))
                          statements '()))))))

;; /**
;;  * How many `return` statements there are among statements, in their
;;  * branches too.
;;  * @param {list} statements - The statements.
;;  * @returns {integer}
;;  */
(define (return-count statements)
  (fold (lambda (st n)
          (+ n (case (car st)
                 ((return) 1)
                 ((if) (+ (return-count (caddr st)) (return-count (cadddr st))))
                 ((switch) (+ (fold (lambda (c m) (+ m (return-count (cdr c)))) 0 (caddr st))
                              (return-count (cadddr st))))
                 ((guarded) (return-count (caddr st)))
                 (else 0))))
        0
        statements))

;; /**
;;  * A loop's statements with each `return` among them replaced by a break out
;;  * of the loop, which first notes which way out it is, in `note`, if there
;;  * is more than one; and the returns, in the order the notes number them,
;;  * for `exit-statements` to make after the loop. What a return reads -- the
;;  * loop's variables and temporaries -- holds the same after the break.
;;  * @param {list} statements - The loop's statements.
;;  * @param {string} label - The loop's label.
;;  * @param {string|boolean} note - The variable that notes the way out, or
;;  *   #f if there is only one.
;;  * @returns {list} Two values: the statements, and the returns.
;;  */
(define (deferred-exits statements label note)
  (let-values (((statements found) (deferred-exits-in statements label note '())))
    (values statements (reverse found))))

;; /**
;;  * `deferred-exits` from the returns found so far, which come back in
;;  * reverse, the latest first.
;;  * @param {list} statements - The statements.
;;  * @param {string} label - The loop's label.
;;  * @param {string|boolean} note - The variable that notes the way out.
;;  * @param {list} found - The returns found so far, the latest first.
;;  * @returns {list} Two values: the statements, and the returns found.
;;  */
(define (deferred-exits-in statements label note found)
  (let walk ((sts statements) (out '()) (found found))
    (if (null? sts)
        (values (reverse out) found)
        (let ((st (car sts)))
          (case (car st)
            ((return)
             (walk (cdr sts)
                   (cons (if note
                             (list 'break label (string-append note " = " (number->string (length found)) "; "))
                             (list 'break label))
                         out)
                   (cons st found)))
            ((if)
             (let*-values (((then-statements found) (deferred-exits-in (caddr st) label note found))
                           ((else-statements found) (deferred-exits-in (cadddr st) label note found)))
               (walk (cdr sts)
                     (cons (with-span-of st (cons* 'if (cadr st) then-statements else-statements (cddddr st)))
                           out)
                     found)))
            ((switch)
             (let loop-cases ((cases (caddr st)) (acc '()) (found found))
               (if (null? cases)
                   (let-values (((def-stmts found) (deferred-exits-in (cadddr st) label note found)))
                     (walk (cdr sts)
                           (cons (with-span-of st (cons* 'switch (cadr st) (reverse acc) def-stmts (cddddr st)))
                                 out)
                           found))
                   (let-values (((arm-stmts found) (deferred-exits-in (cdar cases) label note found)))
                     (loop-cases (cdr cases) (cons (cons (caar cases) arm-stmts) acc) found)))))
            ((guarded)
             (let-values (((inner found) (deferred-exits-in (caddr st) label note found)))
               (walk (cdr sts)
                     (cons (with-span-of st (cons* 'guarded (cadr st) inner (cdddr st))) out)
                     found)))
            (else (walk (cdr sts) (cons st out) found)))))))

;; /**
;;  * The returns a loop's ways out make after it, each but the last on the
;;  * note of which way out was taken.
;;  * @param {string|boolean} note - The variable that holds the note, or #f
;;  *   if there is only one way out.
;;  * @param {list} returns - The returns, in the order the notes number them.
;;  * @returns {list} The statements.
;;  */
(define (exit-statements note returns)
  (let loop ((k 0) (returns returns))
    (cond ((null? returns) '())
          ((null? (cdr returns)) returns)
          (else (cons (list 'guarded (js note " === " (number->string k)) (list (car returns)))
                      (loop (+ k 1) (cdr returns)))))))

;; /**
;;  * A statement made from another, given the other's span and scope.
;;  * @param {list} old - The statement it is made from.
;;  * @param {list} new - The statement.
;;  * @returns {list} `new`.
;;  */
(define (with-span-of old new)
  (let ((span (statement-span old))
        (scope (statement-scope old)))
    (if span (weak-table-set! statement-spans new span) #f)
    (if scope (weak-table-set! statement-scopes new scope) #f)
    new))

;; ---------------------------------------------------------------------------
;; The twin's blocks
;; ---------------------------------------------------------------------------

;; /**
;;  * Allocates a block of the twin, returning its number, which is its `$pc`.
;;  * @param {form} form - The emission.
;;  * @returns {integer} The block number.
;;  */
(define (new-block! form)
  (let ((n (form-block-count form)))
    (set-form-block-count! form (+ n 1))
    n))

;; /**
;;  * Finishes the current block and directs further statements into another.
;;  * A block is never returned to once left, so finishing it is final.
;;  * @param {form} form - The emission.
;;  * @param {integer} n - The block to continue in.
;;  * @returns {unspecified}
;;  */
(define (switch-to! form n)
  (set-form-blocks! form (cons (cons (form-current form) (reverse (form-out form)))
                               (form-blocks form)))
  (set-form-current! form n)
  (set-form-out! form '()))

;; /**
;;  * Records a suspension point and the block it resumes at, where the fast
;;  * form of this procedure will find it.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The call or capture IR node.
;;  * @param {integer} block - The resume block.
;;  * @returns {unspecified}
;;  */
(define (note-resume-site! form node block)
  (set-form-sites! form (cons (cons node block) (form-sites form))))

;; /**
;;  * The twin's block a suspension point resumes at: the number the fast form
;;  * gave the point, so that a frame either form saves there resumes at the
;;  * same block, whichever form was generated first. The twin's other blocks
;;  * are numbered after the fast form's points (`twin-form`). A point the fast
;;  * form has none of -- there is none -- would take a block of its own.
;;  * @param {form} form - The twin's emission.
;;  * @param {list} node - The call or capture IR node.
;;  * @returns {integer} The block.
;;  */
(define (resume-block! form node)
  (or (weak-table-ref (unit-sites (form-unit form)) node)
      (new-block! form)))

;; /**
;;  * Ends a call in the twin: if the callee reported a capture, spill and
;;  * return; otherwise pass the value to the block after the call, which is
;;  * also where a resumed frame receives it.
;;  * @param {form} form - The emission.
;;  * @param {list} node - The call IR node.
;;  * @param {symbol} result - The temporary holding the call's value.
;;  * @param {function(list): list} placed - The statement the spill is made
;;  *   in, given the spill (`settle-call!`).
;;  * @returns {unspecified}
;;  */
(define (resume-after! form node result placed)
  (let ((resume (resume-block! form node)))
    (note-resume-site! form node resume)
    (emit! form (placed (list 'spill (js result) resume)))
    (emit! form (list 'assign (js "$r") (js result)))
    (emit! form (list 'goto resume))
    (switch-to! form resume)
    (emit! form (list 'assign (js result) (js "$r")))))

;; /**
;;  * A tail `if` in the twin: a branch to one block per arm.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {unspecified}
;;  */
(define (emit-twin-tail-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (then (new-block! form))
              (other (new-block! form)))
         (emit! form (list 'branch test then other))
         (switch-to! form then)
         (emit-statement! form (cadddr plan))
         (switch-to! form other)
         (emit-statement! form (car (cddddr plan)))))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (arm-blocks (map (lambda (c) (cons (car c) (cons (new-block! form) (cdr c)))) (cdr parts)))
              (other (new-block! form)))
         (emit! form (list 'switch-branch (car parts)
                           (map (lambda (a) (cons (car a) (cadr a))) arm-blocks)
                           other))
         (for-each (lambda (a)
                     (switch-to! form (cadr a))
                     (emit-statement! form (cddr a)))
                   arm-blocks)
         (switch-to! form other)
         (emit-statement! form (cadddr plan))))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (then (new-block! form))
              (other (new-block! form)))
         (emit! form (list 'branch test then other))
         (switch-to! form then)
         (emit-statement! form (caddr node))
         (switch-to! form other)
         (emit-statement! form (cadddr node)))))))

;; /**
;;  * An `if` whose value is wanted, in the twin: each arm assigns a temporary
;;  * and jumps to a join block. The assignment is emitted after the arm's
;;  * value, into whatever block is current then -- a call in the arm resumes in
;;  * a block of its own, and the value is only available there.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An `if` IR node.
;;  * @returns {list} The expression holding its value.
;;  */
(define (emit-twin-value-if! form node)
  (let ((plan (plan-case-dispatch (form-unit form) node)))
    (cond
      ((and plan (eq? (car plan) 'char-range))
       (let* ((test (char-range-expr form (cadr plan) (caddr plan)))
              (result (temp! form))
              (then (new-block! form))
              (other (new-block! form))
              (join (new-block! form))
              (arm (lambda (block branch)
                     (switch-to! form block)
                     (let ((value (emit-value! form branch)))
                       (emit! form (list 'assign (js result) value))
                       (emit! form (list 'goto join))))))
         (emit! form (list 'branch test then other))
         (arm then (cadddr plan))
         (arm other (car (cddddr plan)))
         (switch-to! form join)
         (js result)))
      (plan
       (let* ((parts (switch-dispatch-parts form plan))
              (result (temp! form))
              (arm-blocks (map (lambda (c) (cons (car c) (cons (new-block! form) (cdr c)))) (cdr parts)))
              (other (new-block! form))
              (join (new-block! form))
              (arm (lambda (block branch)
                     (switch-to! form block)
                     (let ((value (emit-value! form branch)))
                       (emit! form (list 'assign (js result) value))
                       (emit! form (list 'goto join))))))
         (emit! form (list 'switch-branch (car parts)
                           (map (lambda (a) (cons (car a) (cadr a))) arm-blocks)
                           other))
         (for-each (lambda (a) (arm (cadr a) (cddr a))) arm-blocks)
         (arm other (cadddr plan))
         (switch-to! form join)
         (js result)))
      (else
       (let* ((test (or (collapsed-eqv-test form (cadr node))
                        (emit-value! form (cadr node))))
              (result (temp! form))
              (then (new-block! form))
              (other (new-block! form))
              (join (new-block! form))
              (arm (lambda (block branch)
                     (switch-to! form block)
                     (let ((value (emit-value! form branch)))
                       (emit! form (list 'assign (js result) value))
                       (emit! form (list 'goto join))))))
         (emit! form (list 'branch test then other))
         (arm then (caddr node))
         (arm other (cadddr node))
         (switch-to! form join)
         (js result))))))

;; ---------------------------------------------------------------------------
;; Whole procedures
;; ---------------------------------------------------------------------------

;; /**
;;  * The line that begins a procedure's fast form by testing how many
;;  * arguments it was called with, and reports a wrong count as the
;;  * interpreter reports one for a closure (`R.wrongArity`). Every call from
;;  * Scheme arrives here, from compiled code directly and from the
;;  * interpreter through the raw entry; a call from JavaScript arrives fitted
;;  * to the parameters (`createCompiledProcedure` in
;;  * `src/core/interpreter/values.js`). A procedure taking any number of
;;  * arguments has no test.
;;  *
;;  * @param {list} ir - The lambda IR node.
;;  * @returns {list} Lines of JavaScript: one, or none.
;;  */
(define (arity-guard ir)
  (let ((required (length (lambda-params ir)))
        (rest (lambda-rest ir)))
    (if (and rest (= required 0))
        '()
        (list (string-append "if (arguments.length " (if rest "< " "!== ") (number->string required)
                             ") R.wrongArity(" (js-string (or (lambda-name ir) "anonymous")) ", "
                             (number->string required) ", " (if rest "true" "false")
                             ", arguments.length);")))))

;; /**
;;  * Binds a function to a JavaScript name, made under the Scheme name it is
;;  * to show.
;;  *
;;  * A JavaScript engine names a stack frame, in a trace or a profile, by its
;;  * function's `name`, which for a function made as a property's value is the
;;  * property's key. So a function made under the Scheme procedure's name shows
;;  * as that procedure, where a declaration would show as its JavaScript name,
;;  * `$proc`, the same for every procedure. Setting `name` after the fact would
;;  * show the same, but reconfigures the function's own property, which leaves
;;  * every property of it slow to read -- and compiled code reads a callee's
;;  * properties on every call.
;;  *
;;  * From its head's `function`, it is a range of the procedure's scope, a
;;  * frame, if the unit has scopes: DevTools names a frame by the scope at its
;;  * function's start, and in a factory the declaration is a statement of the
;;  * factory's, which a pause there is in.
;;  *
;;  * @param {form} form - The emission it is made from.
;;  * @param {string} binding - The JavaScript name it is bound to.
;;  * @param {string} key - The name it shows as, as a JavaScript string
;;  *   literal (`js-string`), made once for both of a procedure's forms.
;;  * @param {string} header - The function's head, `function (...)`.
;;  * @param {list} body - Its body's items.
;;  * @returns {list} The items of a `const` declaration.
;;  */
(define (named-function form binding key header body)
  (let ((declaration (string-append "const " binding " = { " key ": ")))
    (in-procedure-scope form (string-length declaration)
      (list (string-append declaration header " {")
            (vector "  " (with-entry-placed body))
            (string-append "} }[" key "];")))))

;; /**
;;  * The items of a procedure's function as a range of its scope, a frame,
;;  * if the unit has scopes.
;;  * @param {form} form - The emission.
;;  * @param {integer} column - Where in the first line the function begins.
;;  * @param {list} items - The items.
;;  * @returns {list}
;;  */
(define (in-procedure-scope form column items)
  (let ((scope (scope-of-node (unit-source-scopes (form-unit form)) (form-ir form))))
    (if scope
        (list (make-ranged-items (list scope) #t (local-binder (form-unit form) (form-ir form)) column items))
        items)))

;; /**
;;  * The items of a procedure's factory as a range of each scope the
;;  * procedure is in, but the file's, if the unit has scopes: its own
;;  * functions are inside, and what reads a variable of those scopes there
;;  * is the factory's parameter, if the procedure captured it.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @param {list} items - The items.
;;  * @returns {list}
;;  */
(define (in-enclosing-scopes u lam items)
  (let* ((scope (scope-of-node (unit-source-scopes u) lam))
         (enclosing (if scope (enclosing-scopes scope) '())))
    (if (pair? enclosing)
        (list (make-ranged-items enclosing #f (local-binder u lam) 0 items))
        items)))

;; /**
;;  * The JavaScript that reads a Scheme local in a procedure's function and
;;  * its factory: its name there, a boxed one through its box; or #f, where
;;  * the function neither binds nor captures it.
;;  * @param {unit} u - The unit.
;;  * @param {list} lam - The procedure's lambda IR node.
;;  * @returns {procedure} From a renamed local to the JavaScript, or #f.
;;  */
(define (local-binder u lam)
  (let ((names (function-names u lam))
        (plan (unit-plan u)))
    (lambda (local)
      (let ((name (weak-table-ref (local-names-by-local names) local)))
        (and name (if (boxed? plan local) (string-append name "[0]") name))))))

;; /**
;;  * A function's body, with the lines before its first placed line -- its
;;  * entry: the declarations, the checks of its arguments and the stack, the
;;  * resumable form's restoring of its frame, a loop's head -- placed where
;;  * that line is. A debugger then stops at a procedure's entry showing its
;;  * first expression, and steps over the two as one, where the entry would
;;  * otherwise be shown as the compiled code, which no Scheme line maps to.
;;  * @param {list} items - The body's items.
;;  * @returns {list} Them, the entry placed.
;;  */
(define (with-entry-placed items)
  (let ((first (first-span items)))
    (if first (car (place-until-span items first)) items)))

;; /**
;;  * The span of the first placed line among items, in order, or #f.
;;  * @param {list} items - Items.
;;  * @returns {object|boolean}
;;  */
(define (first-span items)
  (any (lambda (item)
         (cond ((pair? item) (cdr item))
               ((string? item) #f)
               (else (first-span (group-items item)))))
       items))

;; /**
;;  * Items with every line before the first placed one placed at a span.
;;  * @param {list} items - Items.
;;  * @param {object} span - The span.
;;  * @returns {pair} (items . reached?), whether the first placed line was
;;  *   among them, after which nothing more is placed.
;;  */
(define (place-until-span items span)
  (if (null? items)
      (cons '() #f)
      (let ((item (car items)))
        (cond ((pair? item) (cons items #t))
              ((string? item)
               (let ((rest (place-until-span (cdr items) span)))
                 (cons (cons (cons item span) (car rest)) (cdr rest))))
              (else
               (let ((inner (place-until-span (group-items item) span)))
                 (if (cdr inner)
                     (cons (cons (group-with-items item (car inner)) (cdr items)) #t)
                     (let ((rest (place-until-span (cdr items) span)))
                       (cons (cons (group-with-items item (car inner)) (car rest)) (cdr rest))))))))))

;; /**
;;  * The items of a group of them: an indented group, a scoped or a ranged.
;;  * @param {vector|scoped-items|ranged-items} item - The group.
;;  * @returns {list}
;;  */
(define (group-items item)
  (cond ((vector? item) (vector-ref item 1))
        ((scoped-items? item) (scoped-items-items item))
        (else (ranged-items-items item))))

;; /**
;;  * A group like another, of other items.
;;  * @param {vector|scoped-items|ranged-items} item - The group.
;;  * @param {list} items - The items.
;;  * @returns {vector|scoped-items|ranged-items}
;;  */
(define (group-with-items item items)
  (cond ((vector? item) (vector (vector-ref item 0) items))
        ((scoped-items? item) (make-scoped-items (scoped-items-scope item) items))
        (else (make-ranged-items (ranged-items-scopes item) (ranged-items-frame? item)
                                 (ranged-items-binder item) (ranged-items-column item) items))))

;; ---------------------------------------------------------------------------
;; Procedures on raw doubles
;; ---------------------------------------------------------------------------
;;
;; An inexact real whose value is an integer is boxed
;; (src/core/interpreter/number_representation.js), so a recursive procedure
;; on inexact reals -- `fibfp` in benchmarks/r7rs/src -- passes and returns a
;; box at every call whose value is integral, and tests every value it is
;; given for one: `fibfp` took 1.8 times as long once integral inexacts were
;; boxed. A loop on such values runs on raw doubles in a copy of its own
;; (`emit-loop-copy!`), but a loop has no calls; a procedure's calls to itself
;; are where its values cross. So a procedure that, but for its calls to
;; itself, calls nothing -- its body `if`s, `let`s, its parameters, inexact
;; constants, and `+`, `-`, `*` and the comparisons inlined -- and whose every
;; value is provably an inexact real, its calls to itself counted so, has a
;; second entry on raw doubles, `$proc$d`: its arguments and its result raw,
;; its calls to itself made to it directly, a tail call to itself a jump to its
;; head. The fast form enters it when its arguments arrive inexact, the
;; operators it inlines are intact and its global still holds the procedure,
;; none of which anything in it can change, and boxes what it returns once.
;;
;; A frame on raw doubles cannot be saved: its values are no Scheme values, and
;; it has no resumable form. So each call takes room from the stack, as a
;; compiled frame does (`depth-entry`), and one entered with none throws
;; `R.rawRoom`, which the fast form's entry catches to make the call the
;; ordinary way, from the start: nothing the entry on raw doubles did can be
;; seen, since it does nothing but compute.

;; /**
;;  * The global a procedure's calls to itself are made through: the one its
;;  * definition names, or #f.
;;  * @param {list} ir - The lambda IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (procedure-self ir)
  (and (string? (lambda-name ir)) (string->symbol (lambda-name ir))))

;; /**
;;  * Whether a node calls the procedure through its own global, with as many
;;  * arguments as it has parameters.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @returns {boolean}
;;  */
(define (self-call? node self arity)
  (and (eq? (car node) 'call)
       (eq? (car (cadr node)) 'global)
       (eq? (cadr (cadr node)) self)
       (= (length (caddr node)) arity)))

;; /**
;;  * The operator of a call that is one of `double-operators`, inlined, with
;;  * two operands; else #f.
;;  * @param {form} form - The emission.
;;  * @param {list} node - A `call` IR node.
;;  * @returns {symbol|boolean}
;;  */
(define (two-operand-double-operator form node)
  (let ((op (and (not (call-loop node)) (inlined-operator form node))))
    (and op (assq op double-operators) (= (length (caddr node)) 2) op)))

;; /**
;;  * Whether a node is, in a procedure on raw doubles, provably an inexact
;;  * real: an inexact constant; a parameter or `let` local in `raw`; a call
;;  * to the procedure itself, whose arguments all are; `+`, `-` or `*` of
;;  * one such and a real operand (`raw-real-operand?`), which R7RS makes
;;  * inexact; or an `if` of a comparison choosing between two such.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} raw - The locals held raw.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @returns {boolean}
;;  */
(define (raw-double-value? form node raw self arity)
  (case (car node)
    ((const) (let ((v (cadr node))) (and (real? v) (inexact? v))))
    ((local) (and (memq (cadr node) raw) #t))
    ((if) (and (raw-double-test? form (cadr node) raw self arity)
               (raw-double-value? form (caddr node) raw self arity)
               (raw-double-value? form (cadddr node) raw self arity)))
    ((call)
     (if (self-call? node self arity)
         (every (lambda (arg) (raw-double-value? form arg raw self arity)) (caddr node))
         (let ((op (two-operand-double-operator form node))
               (args (caddr node)))
           (and op (double-arithmetic? op)
                (or (and (raw-double-value? form (car args) raw self arity)
                         (raw-real-operand? form (cadr args) raw self arity))
                    (and (raw-real-operand? form (car args) raw self arity)
                         (raw-double-value? form (cadr args) raw self arity)))))))
    (else #f)))

;; /**
;;  * Whether a node is an operand of arithmetic or a comparison on raw doubles:
;;  * one `raw-double-value?` accepts, or an exact integer constant, which R7RS
;;  * makes inexact beside an inexact operand.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} raw - The locals held raw.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @returns {boolean}
;;  */
(define (raw-real-operand? form node raw self arity)
  (or (raw-double-value? form node raw self arity)
      (and (eq? (car node) 'const) (exact-integer? (cadr node)))))

;; /**
;;  * Whether a node is a comparison of raw doubles: of two real operands, one
;;  * of them provably inexact.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} raw - The locals held raw.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @returns {boolean}
;;  */
(define (raw-double-test? form node raw self arity)
  (and (eq? (car node) 'call)
       (not (self-call? node self arity))
       (let ((op (two-operand-double-operator form node))
             (args (caddr node)))
         (and op (not (double-arithmetic? op))
              (raw-real-operand? form (car args) raw self arity)
              (raw-real-operand? form (cadr args) raw self arity)
              (or (raw-double-value? form (car args) raw self arity)
                  (raw-double-value? form (cadr args) raw self arity))))))

;; /**
;;  * Whether a body in tail position runs on raw doubles: an `if` of a
;;  * comparison between two such bodies, a `let` binding an unboxed local to a
;;  * value `raw-double-value?` accepts around one, or such a value.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {list} raw - The locals held raw.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @returns {boolean}
;;  */
(define (raw-double-body? form node raw self arity)
  (case (car node)
    ((if) (and (raw-double-test? form (cadr node) raw self arity)
               (raw-double-body? form (caddr node) raw self arity)
               (raw-double-body? form (cadddr node) raw self arity)))
    ((let) (and (not (boxed-local? form (cadr node)))
                (raw-double-value? form (caddr node) raw self arity)
                (raw-double-body? form (cadddr node) (cons (cadr node) raw) self arity)))
    (else (raw-double-value? form node raw self arity))))

;; /**
;;  * Whether a node calls the procedure itself anywhere.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @returns {boolean}
;;  */
(define (calls-itself? node self arity)
  (case (car node)
    ((if) (any (lambda (n) (calls-itself? n self arity)) (list (cadr node) (caddr node) (cadddr node))))
    ((let) (or (calls-itself? (caddr node) self arity) (calls-itself? (cadddr node) self arity)))
    ((call) (or (self-call? node self arity)
                (any (lambda (n) (calls-itself? n self arity)) (caddr node))))
    (else #f)))

;; /**
;;  * Whether a procedure's fast form has an entry on raw doubles: the unit's
;;  * own procedure, named by its definition, with parameters and no rest
;;  * parameter, none boxed, which calls itself, holds an inexact constant and
;;  * whose body runs on raw doubles (`raw-double-body?`). Without an inexact
;;  * constant its values could be inexact only if its arguments were, and the
;;  * test as it is entered would fail on every call: `fib` in
;;  * benchmarks/r7rs/src, on exact integers, took 1.14 times as long built
;;  * ahead of time with one. In a unit with ways back to the closures -- the
;;  * tier's -- the entry follows the way back, and a closure run interpreted
;;  * again fails the test that the global holds the procedure. Not in a unit
;;  * with source scopes, which DevTools steps, and which has no map of the
;;  * entry on raw doubles.
;;  * @param {form} form - The fast form's emission, after its body.
;;  * @returns {boolean}
;;  */
(define (double-procedure? form)
  (let* ((ir (form-ir form))
         (u (form-unit form))
         (self (procedure-self ir))
         (params (lambda-params ir))
         (arity (length params)))
    (and self
         (not (twin? form))
         (string=? (form-path form) "")
         (not (lambda-rest ir))
         (pair? params)
         (not (unit-source-scopes u))
         (not (any (lambda (p) (boxed-local? form p)) params))
         (inexact-constant? (lambda-body ir))
         (calls-itself? (lambda-body ir) self arity)
         (raw-double-body? form (lambda-body ir) params self arity))))

;; /**
;;  * How many `let`s a body binds, for the room a call on raw doubles takes.
;;  * @param {list} node - An IR node.
;;  * @returns {integer}
;;  */
(define (let-count node)
  (case (car node)
    ((if) (+ (let-count (cadr node)) (let-count (caddr node)) (let-count (cadddr node))))
    ((let) (+ 1 (let-count (caddr node)) (let-count (cadddr node))))
    ((call) (apply + (map let-count (caddr node))))
    (else 0)))

;; /**
;;  * The JavaScript expression of a value on raw doubles
;;  * (`raw-double-value?`, `raw-real-operand?`, `raw-double-test?`): a call to
;;  * the procedure itself is made to its entry on raw doubles, with the room
;;  * left.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @param {string} size - The room a call takes.
;;  * @returns {string}
;;  */
(define (raw-double-text form node self arity size)
  (define (text n) (raw-double-text form n self arity size))
  (case (car node)
    ((const) (string-append "(" (js-number (inexact (cadr node))) ")"))
    ((local) (js-name form (cadr node)))
    ((if) (string-append "(" (text (cadr node)) " ? " (text (caddr node)) " : " (text (cadddr node)) ")"))
    (else
     (let ((args (caddr node)))
       (if (self-call? node self arity)
           (string-append "$proc$d(" (string-join (map text args) ", ") ", $room - " size ")")
           (string-append "(" (text (car args)) " "
                          (operator-text (two-operand-double-operator form node)) " "
                          (text (cadr args)) ")"))))))

;; /**
;;  * The lines of a body on raw doubles in tail position: an `if` its two
;;  * arms, a `let` a constant and its body, a call to the procedure itself a
;;  * jump to the head of `$doubles` with the parameters given their new values,
;;  * and any other value returned.
;;  * @param {form} form - The emission.
;;  * @param {list} node - An IR node.
;;  * @param {symbol} self - The procedure's global.
;;  * @param {integer} arity - How many parameters it has.
;;  * @param {string} size - The room a call takes.
;;  * @returns {list} Items.
;;  */
(define (raw-double-lines form node self arity size)
  (define (text n) (raw-double-text form n self arity size))
  (define (lines n) (raw-double-lines form n self arity size))
  (case (car node)
    ((if) (list (string-append "if (" (text (cadr node)) ") {")
                (vector "  " (lines (caddr node)))
                "} else {"
                (vector "  " (lines (cadddr node)))
                "}"))
    ((let) (cons (string-append "const " (js-name form (cadr node)) " = " (text (caddr node)) ";")
                 (lines (cadddr node))))
    (else
     (if (self-call? node self arity)
         ;; Every argument is computed before any parameter is assigned.
         (let ((temps (map (lambda (i) (string-append "$a" (number->string i))) (iota arity))))
           (append (map (lambda (temp arg) (string-append "const " temp " = " (text arg) ";"))
                        temps (caddr node))
                   (map (lambda (param temp) (string-append (js-name form param) " = " temp ";"))
                        (lambda-params (form-ir form)) temps)
                   (list "continue $doubles;")))
         (list (string-append "return " (text node) ";"))))))

;; /**
;;  * A procedure's entry on raw doubles, `$proc$d`: its parameters raw, and the
;;  * room left on the stack, which each call takes its frame from; with none,
;;  * it throws `R.rawRoom`.
;;  * @param {form} form - The fast form's emission (`double-procedure?`).
;;  * @returns {list} Items.
;;  */
(define (raw-double-function form)
  (let* ((ir (form-ir form))
         (self (procedure-self ir))
         (arity (length (lambda-params ir)))
         (size (number->string (+ arity (let-count (lambda-body ir)) 8))))
    (list (string-append "const $proc$d = function ("
                         (string-join (map (lambda (p) (js-name form p)) (lambda-params ir)) ", ")
                         ", $room) {")
          (vector "  " (list (string-append "if ($room < " size ") throw R.rawRoom;")
                             "$doubles: for (;;) {"
                             (vector "  " (raw-double-lines form (lambda-body ir) self arity size))
                             "}"))
          "};")))

;; /**
;;  * The lines at the head of a fast form with an entry on raw doubles: when
;;  * every argument is inexact, the operators the entry inlines are intact and
;;  * the procedure's global still holds it, the call is made there and its
;;  * value boxed; were there not room enough for it, the fast form goes on.
;;  * The arguments are unboxed under a unary `+`, as the copy of a loop's
;;  * values are (`emit-loop-copy!`), so the entry's parameters are numbers to
;;  * the engine.
;;  * @param {form} form - The fast form's emission (`double-procedure?`).
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (raw-double-entry form)
  (let* ((ir (form-ir form))
         (u (form-unit form))
         (params (map (lambda (p) (js-name form p)) (lambda-params ir)))
         (callee (global-read u (procedure-self ir)))
         (inexact (map (lambda (v)
                         (string-append "((typeof " v " === 'number' && !Number.isInteger(" v ")) || "
                                        v " instanceof R.Flonum)"))
                       params))
         (intact (map (lambda (index) (string-append "W" index ".intact"))
                      (delete-duplicates (operator-indices form (lambda-body ir)))))
         (same (string-append "(" callee " === " (procedure-value-name form) " || "
                              callee "?.[" (runtime form '$RAW) "] === " (procedure-name form) ")"))
         (raw (map (lambda (v) (string-append "+(typeof " v " === 'number' ? " v " : " v ".value)")) params)))
    (list (string-append "if (" (string-join (append inexact intact (list same)) " && ") ") {")
          (vector "  " (list (string-append "try { return R.inexactReal($proc$d(" (string-join raw ", ")
                                            ", " (runtime form '$stack) ".room)); }")
                             "catch ($e) { if ($e !== R.rawRoom) throw $e; }"))
          "}")))

;; /**
;;  * Each unit's own procedure's entry on raw doubles, by its lambda IR node,
;;  * for `generate-unit` to place beside the fast form that found it has one.
;;  */
(define raw-double-functions (make-weak-table))

;; /**
;;  * The fast form of a procedure, as a JavaScript function bound to a name.
;;  *
;;  * A boxed parameter arrives as a plain value and is boxed on entry, so the
;;  * body, its closures and any frame it spills all reach one binding. A
;;  * rest parameter arrives as JavaScript arguments and is made a Scheme list.
;;  * A procedure with a tail call to itself runs its body in a loop that takes
;;  * in everything a fresh call would redo; only the declarations stay outside.
;;  *
;;  * @param {string} name - The JavaScript name it is bound to.
;;  * @param {string} shown - The name it shows as, as a JavaScript string
;;  *   literal (`named-function`).
;;  * @param {list} ir - The lambda IR node.
;;  * @param {unit} u - The unit.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @returns {list} Its items.
;;  */
(define (fast-form name shown ir u path)
  (let ((form (new-form name ir u 'fast path))
        (lifted? (lifted-loop-lambda? ir)))
    (emit-define-boxes! form (lambda-body ir))
    (emit-statement! form (lambda-body ir))
    (weak-table-set! temporaries-taken ir (form-counter form))
    (note-fast-sites! form)
    (if lifted?
        (weak-table-set! lifted-suspends ir (and (or (> (weak-table-ref site-counts ir) 0)
                                                     (form-depth form))
                                                 #t)))
    (let* ((rest (lambda-rest ir))
           (free (if lifted?
                     (map (lambda (v) (js-name form v)) (plan-free-of (plan-of form) ir))
                     '()))
           (params (map (lambda (p) (js-name form p)) (lambda-params ir)))
           (arguments (append free params
                              (if rest (list (string-append "..." (js-name form rest) "$raw")) '())))
           (signature (string-join arguments ", "))
           (prologue
             (append
               (cond ((not rest) '())
                     ;; Made a list where it is first used as one.
                     ((form-lazy-rest form) (list (string-append "let " (js-name form rest) ";")))
                     (else
                      (let ((list-expr (string-append "R.listFrom(" (js-name form rest) "$raw)")))
                        (list (string-append "let " (js-name form rest) " = "
                                             (if (boxed-local? form rest)
                                                 (string-append "[" list-expr "]")
                                                 list-expr)
                                             ";")))))
               (map (lambda (p) (string-append (js-name form p) " = [" (js-name form p) "];"))
                    (filter (lambda (p) (boxed-local? form p)) (lambda-params ir)))))
           (declared (reverse (form-declared form)))
           (declaration (if (null? declared)
                            '()
                            (list (string-append "let " (string-join (map symbol->string declared) ", ") ";"))))
           (body (append-map (lambda (st) (statement-lines form st)) (reverse (form-out form))))
           (doubles (let ((on-doubles (and (not lifted?) (double-procedure? form) (raw-double-function form))))
                      (weak-table-set! raw-double-functions ir on-doubles)
                      (and on-doubles #t)))
           (entry (if lifted?
                      (depth-entry form arguments)
                      (append (if (entry-way-back-cell form) (way-back form ir name arguments) '())
                              (arity-guard ir)
                              (if doubles (raw-double-entry form) '())
                              (depth-entry form arguments))))
           (items (if (form-loops form)
                      (append declaration entry
                              (list "$loop: for (;;) {" (vector "  " (append prologue body)) "}"))
                      (append declaration entry prologue body))))
      (named-function form name shown (string-append "function (" signature ")") items))))

;; /**
;;  * How many temporaries and nested procedures the fast form of each
;;  * procedure numbered, by its lambda IR node, for the resumable form,
;;  * generated after it, to check its own against (`check-temporaries!`).
;;  */
(define temporaries-taken (make-weak-table))

;; /**
;;  * Notes, once a fast form is whole, what its suspension points are and what
;;  * a frame saved at each holds, for its resumable form, made after it: each
;;  * point's number by its node, how many points there are, and each one's
;;  * frame (`fast-frames` in liveness.scm). Its own frames are what it renders.
;;  * A frame can hold the locals the resumable form restores -- every local
;;  * declared but the temporaries of the copy of a loop, which the resumable
;;  * form has none of and no frame needs -- and the parameters.
;;  * @param {form} form - The fast form's emission, after its body.
;;  * @returns {unspecified}
;;  */
(define (note-fast-sites! form)
  (let* ((ir (form-ir form))
         (sites (unit-sites (form-unit form)))
         (rest (lambda-rest ir))
         (slots (delete-duplicates
                  (append (remove unshared-temporary? (reverse (form-declared form)))
                          (map (lambda (p) (js-local form p)) (lambda-params ir))
                          (if rest (list (js-local form rest)) '())
                          (captured-by-frames form))
                  eq?))
         (aliases (if (form-lazy-rest form)
                      (list (cons (car (rest-list form)) (js-local form (form-lazy-rest form))))
                      '()))
         (frames (fast-frames (reverse (form-out form)) (form-loops form) slots aliases)))
    (for-each (lambda (site) (weak-table-set! sites (car site) (cdr site))) (form-sites form))
    (set-form-frames! form frames)
    (weak-table-set! site-counts ir (length (form-sites form)))
    (weak-table-set! site-frames ir frames)))

;; /**
;;  * How many suspension points each procedure's fast form has, and what a
;;  * frame saved at each holds, by its lambda IR node (`note-fast-sites!`).
;;  */
(define site-counts (make-weak-table))
(define site-frames (make-weak-table))

;; /**
;;  * What a nested procedure's frames save besides its own locals: what its
;;  * factory gives its function -- its free variables and the `letrec` names
;;  * it binds itself by -- and the procedure and its fast form, which a tail
;;  * call through a global to itself is compared with (`self-loop-test`).
;;  * Its resumable form is the unit's, one for every closure of it, so finds
;;  * them in the frame it resumes rather than around it. The unit's own
;;  * procedure has none: its resumable form is beside it.
;;  * @param {form} form - Either form's emission.
;;  * @returns {list} Their JavaScript names, as symbols.
;;  */
(define (captured-by-frames form)
  (cond ((string=? (form-path form) "") '())
        ((lifted-loop-lambda? (form-ir form))
         (map (lambda (v) (js-local form v)) (plan-free-of (plan-of form) (form-ir form))))
        (else
         (let ((plan (plan-of form))
               (lam (form-ir form)))
           (append (map (lambda (v) (js-local form v))
                        (append (plan-free-of plan lam) (plan-self-of plan lam)))
                   (list (string->symbol (procedure-name form))))))))

;; /**
;;  * Whether a local is one of the temporaries only the fast form has, for the
;;  * copy of a loop (`unshared-temp!`).
;;  * @param {symbol} sym - The local.
;;  * @returns {boolean}
;;  */
(define (unshared-temporary? sym)
  (let ((s (symbol->string sym)))
    (and (temporary? sym) (char=? (string-ref s 1) #\u))))

;; /**
;;  * Raises if the resumable form of a procedure numbered as many temporaries
;;  * as the fast form did not; those the fast form took for a loop on raw
;;  * doubles, which the resumable form does not have, are named and numbered
;;  * apart (`unshared-temp!`). The two must give the same value the same
;;  * name, since a frame the fast form saves the resumable form restores by
;;  * name, so they take the same temporaries in the same order -- and a
;;  * difference, which would resume a frame with a value in the wrong place,
;;  * is a fault of the compiler's, which declines the procedure (`unless-
;;  * failing` in driver.scm) and which the test suites report. Equal counts
;;  * do not prove the same order, which a resumed frame tests
;;  * (`tests/tiers/double_loop_tests.scm`).
;;  * @param {form} form - The resumable form's emission, done.
;;  * @returns {unspecified}
;;  */
(define (check-temporaries! form)
  (let ((taken (weak-table-ref temporaries-taken (form-ir form)))
        (shared (form-counter form)))
    (if (and taken (not (= taken shared)))
        (error (string-append "emit: the two forms of " (form-name form) " numbered "
                              (number->string taken) " and " (number->string shared)
                              " temporaries")))))

;; ---------------------------------------------------------------------------
;; A way back to the interpreter
;; ---------------------------------------------------------------------------
;;
;; The REPL's debugger pauses only in interpreted code, and runs a procedure
;; the tier compiled as the closure it was compiled over while it needs to
;; (`interpret-compiled-over!` in library_system.scm). A procedure compiled
;; code makes has no closure behind it. While the tier compiles for DevTools,
;; which compiles a page's top-level forms and definitions' values whole, each
;; such procedure is given a way back: its fast form first asks whether the
;; debugger runs it interpreted (`$dbg`, the interpreter's), and if so makes,
;; once, the closure of the lambda it came from, over what it captured, and
;; runs the call as that (`wayBack` and `closureOver` in
;; src/compiler/runtime.js). A variable it captured is passed by value, or,
;; assigned, by the box the compiled code holds it in, which the closure's
;; frame reads and writes, so the two share it.
;;
;; Generated so while the tier compiles for DevTools, and, asking another cell,
;; for code the tier compiles with an imported primitive taken for the
;; primitive (`fixed-primitives` in driver.scm): should the import change, the
;; debugger assigning it or the unit defining the name, every procedure of
;; such code, the one compiled over a closure too, runs as an interpreted
;; closure from then on (`Interpreter.fallbackCell`).

;; /**
;;  * The line that begins a procedure compiled code makes, with a way back to
;;  * an interpreted closure; none if the lambda it came from is not known, or
;;  * a local it reads is not to hand, when it stays compiled. The debugger
;;  * may decline a closure (`wayBack` answers null), and then the procedure
;;  * runs on compiled; falling back never declines, so there the line is only
;;  * a call (`fallback-way-back`).
;;  * @param {form} form - The procedure's fast form's emission.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {string} proc - The name its fast form is bound to.
;;  * @param {list} arguments - Its arguments, as JavaScript text.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (way-back form lam proc arguments)
  (let ((core (lambda-core lam))
        (frame (way-back-frame form lam)))
    (cond ((not core)
           (if (eq? (unit-ways-back? (form-unit form)) 'fallback) (set-unit-unbacked! (form-unit form) #t))
           '())
          ((eq? (unit-ways-back? (form-unit form)) 'fallback)
           (fallback-way-back form lam proc arguments core frame))
          (else
           (let ((dbg (runtime form (entry-way-back-cell form))))
             (list (string-append
                     "if (" dbg ".which !== false) { const $c = R.wayBack(" (procedure-value-name form) ", " dbg
                     ", () => R.closureOver(E, " (constant (form-unit form) core) ", [" frame "])); "
                     "if ($c !== null) return " (runtime form '$tailCall) "($c, [" (string-join arguments ", ")
                     "]); }")))))))

;; /**
;;  * The line that begins a procedure of code that falls back, should an
;;  * import it took for its primitive change: it calls the procedure's way
;;  * back, a function of the unit's, with the procedure, what its closure's
;;  * frame reads, and its arguments, and the function makes the closure, once,
;;  * and calls it with them.
;;  *
;;  * Only a call, because every procedure of such code begins so, and a
;;  * branch never taken still counts toward what V8 will inline: making the
;;  * closure and the call in the procedure itself cost `cpstak` compiled in
;;  * the process 1.29 times its time and `takl` 1.09, where the call alone
;;  * costs what a branch that only throws does
;;  * (`benchmarks/results/fallback-entry-2026-11-28/`).
;;  *
;;  * The function's parameters are named as the procedure names what its
;;  * frame reads -- a variable it captured, the name a `letrec` gave it -- so
;;  * the frame is written in it as in the procedure (`way-back-frame`); a
;;  * constant it reads is the unit's.
;;  * @param {form} form - The procedure's fast form's emission.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {string} proc - The name its fast form is bound to.
;;  * @param {list} arguments - Its arguments, as JavaScript text.
;;  * @param {list} core - The lambda's core form, which the closure is made of.
;;  * @param {string} frame - The closure's frame (`way-back-frame`).
;;  * @returns {list} Lines of JavaScript: one.
;;  */
(define (fallback-way-back form lam proc arguments core frame)
  (let* ((u (form-unit form))
         (plan (plan-of form))
         (held (delete-duplicates
                (map (lambda (v) (js-name form v)) (append (plan-free-of plan lam) (plan-self-of plan lam)))
                string=?))
         (back (string-append proc "$back"))
         (fb (runtime form '$fb)))
    (set-unit-factories!
     u (cons (list (string-append "function " back "(" (string-join (cons "$p" (append held arguments)) ", ")
                                  ") { return " (runtime form '$tailCall) "(R.wayBack($p, " fb
                                  ", () => R.closureOver(E, " (constant u core) ", [" frame "])), ["
                                  (string-join arguments ", ") "]); }"))
             (unit-factories u)))
    (list (string-append "if (" fb ".which !== false) return " back "("
                         (string-join (cons (procedure-value-name form) (append held arguments)) ", ")
                         ");"))))

;; /**
;;  * What the frame of a procedure's interpreted closure binds, as the
;;  * elements of a JavaScript array, three to a variable: its name, its value,
;;  * and whether the value is the variable's box. A variable it captured is
;;  * its factory's parameter; the name a `letrec` gave it, the procedure
;;  * itself; and a local bound to a constant, which the code reads as the
;;  * constant but the lambda by its name, the constant.
;;  * @param {form} form - The procedure's fast form's emission.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {string}
;;  */
(define (way-back-frame form lam)
  (let* ((plan (plan-of form))
         (u (form-unit form))
         (entry (lambda (name value box?)
                  (string-append (js-string (symbol->string name)) ", " value ", " (if box? "true" "false"))))
         (captured (map (lambda (v) (entry v (js-name form v) (boxed? plan v))) (plan-free-of plan lam)))
         (own (map (lambda (v) (entry v (js-name form v) #f)) (plan-self-of plan lam)))
         (constants (map (lambda (c) (entry (constant-origin c) (constant u (cadr c)) #f))
                         (constants-read-within lam))))
    (string-join (append captured own constants) ", ")))

;; /**
;;  * The constants a lambda's code has for locals bound outside it, once each.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {list} `const` IR nodes.
;;  */
(define (constants-read-within lam)
  (let ((bound (append-map names-bound-by (ir-find binding-node? lam))))
    (let keep ((consts (ir-find (lambda (n) (and (eq? (car n) 'const) (constant-origin n))) lam))
               (seen '()))
      (cond ((null? consts) '())
            ((or (memq (constant-origin (car consts)) seen) (memq (constant-origin (car consts)) bound))
             (keep (cdr consts) seen))
            (else (cons (car consts) (keep (cdr consts) (cons (constant-origin (car consts)) seen))))))))

;; /**
;;  * Whether an IR node binds names.
;;  * @param {list} node - An IR node.
;;  * @returns {boolean}
;;  */
(define (binding-node? node) (and (memq (car node) '(lambda let letrec define)) #t))

;; /**
;;  * The names an IR node binds.
;;  * @param {list} node - A `lambda`, `let`, `letrec` or `define` node.
;;  * @returns {list}
;;  */
(define (names-bound-by node)
  (case (car node)
    ((lambda) (parameters-in-order node))
    ((let define) (list (cadr node)))
    ((letrec) (cadr node))
    (else '())))

;; /**
;;  * The resumable form of a procedure, as a JavaScript function bound to a
;;  * name.
;;  *
;;  * It takes no argument list: everything, a rest parameter included, arrives
;;  * in the frame `$f`, and for a nested procedure, whose resumable form is
;;  * the unit's, made once for all its closures, so do its free variables and
;;  * itself (`captured-by-frames`). Generated after the fast form, it resumes
;;  * each of the fast form's suspension points at the block of the number the
;;  * fast form gave it (`resume-block!`), its other blocks numbered after
;;  * those, and saves at each the frame the fast form saves there, which holds
;;  * at least what it reads where it resumes: made later, it checks that
;;  * (`check-frames!`), and made with its fast form, it checks only where the
;;  * frames are to be checked (`check-resumable-frames!`), since the check is
;;  * a liveness of its own, which made builds 2.5% longer. Restoring names
;;  * every local; one that was not saved comes back undefined, which is safe
;;  * because it is dead there.
;;  *
;;  * @param {string} name - The JavaScript name it is bound to.
;;  * @param {string} shown - The name it shows as, as a JavaScript string
;;  *   literal (`named-function`): the procedure's, as the fast form's, since
;;  *   a frame resumed is the same procedure's frame.
;;  * @param {list} ir - The lambda IR node.
;;  * @param {unit} u - The unit.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} [late] - Made when first needed: the names it is given
;;  *   after its own three, what it would otherwise find around it
;;  * (`late-twin-code`); it is then bound to `$late`.
;;  * @returns {list} Its items.
;;  */
(define (twin-form name shown ir u path . late)
  (let ((form (new-form name ir u 'twin path)))
    (set-form-block-count! form (+ (or (weak-table-ref site-counts ir)
                                       (error "emit: a resumable form made before its fast form" name))
                                   1))
    ;; In block zero, so a fresh entry makes the boxes and a resume, which
    ;; always enters later, takes them from the frame.
    (emit-define-boxes! form (lambda-body ir))
    (emit-statement! form (lambda-body ir))
    (check-temporaries! form)
    (switch-to! form -1)
    (let* ((blocks (map cdr (sort-blocks name (filter (lambda (b) (>= (car b) 0)) (form-blocks form)))))
           (rest (lambda-rest ir))
           (slots (delete-duplicates (append (reverse (form-declared form))
                                             (map (lambda (p) (js-local form p)) (lambda-params ir))
                                             (if rest (list (js-local form rest)) '())
                                             (captured-by-frames form))
                                     eq?)))
      (set-form-frames! form (or (weak-table-ref site-frames ir) '()))
      (if (or (pair? late) frames-checked?)
          (check-frames! form blocks slots))
      (let ((names (string-join (map symbol->string slots) ", "))
            (cases (let number ((blocks blocks) (i 0))
                     (if (null? blocks)
                         '()
                         (cons (string-append "    case " (number->string i) ":")
                               (cons (vector "      " (append-map (lambda (st) (statement-lines form st))
                                                                  (car blocks)))
                                     (number (cdr blocks) (+ i 1))))))))
        (named-function form (if (pair? late) "$late" name) shown
          (string-append "function ($pc, $f, $r"
                         (if (pair? late) (string-append ", " (string-join (car late) ", ")) "")
                         ")")
          (append (if (null? slots)
                      '()
                      (list (string-append "let " names ";")
                            (string-append "({ " names " } = $f);")))
                  (depth-entry form '())
                  (list "for (;;) switch ($pc) {")
                  cases
                  (list (string-append "    default: throw new Error('" name ": bad resume point ' + $pc);")
                        "}")))))))

;; /**
;;  * The locals a frame suspended at a resume block saves.
;;  * @param {form} form - An emission, its frames found.
;;  * @param {integer} block - The resume block, the suspension point's number.
;;  * @returns {list} The locals.
;;  */
(define (form-frame form block)
  (cond ((assv block (form-frames form)) => cdr) (else '())))

;; /**
;;  * Raises unless each frame the fast form saves holds every local the
;;  * resumable form reads where it resumes that frame, by a liveness over the
;;  * resumable form's own blocks: the frames are found over the fast form's
;;  * statements, and a local they missed would come back undefined where it is
;;  * read. Saving more is only larger. Like `check-temporaries!`, a failure is
;;  * the compiler's.
;;  * @param {form} form - The resumable form's emission, its frames the fast
;;  *   form's.
;;  * @param {list} blocks - Its blocks' statements, in order.
;;  * @param {list} slots - The locals it restores.
;;  * @returns {unspecified}
;;  */
(define (check-frames! form blocks slots)
  (let* ((live (live-in blocks))
         (numbered (numbered-locals (liveness-numbering live) slots)))
    (for-each (lambda (site)
                (let* ((block (cdr site))
                       (frame (form-frame form block))
                       (missing (remove (lambda (local) (memq local frame))
                                        (members numbered (vector-ref (liveness-live live) block)))))
                  (if (pair? missing)
                      (error (string-append "emit: a frame the fast form of " (form-name form)
                                            " saves at its suspension point "
                                            (number->string block) " lacks "
                                            (string-join (map symbol->string missing) ", "))))))
              (form-sites form))))

;; /**
;;  * Whether a resumable form made with its fast form checks the frames the
;;  * fast form saves (`check-frames!`). One made later always does: it is
;;  * made seldom, and the check is cheap beside making it.
;;  */
(define frames-checked? #f)

;; /**
;;  * Has every resumable form made from now on check the frames the fast form
;;  * saves: what the build steps that make the prebuilt tables ask, so that the
;;  * libraries' every procedure is checked as the tests run, and the compiler's
;;  * harnesses.
;;  * @returns {unspecified}
;;  */
(define (check-resumable-frames!)
  (set! frames-checked? #t))

;; /**
;;  * Blocks sorted by number, which run from zero with none missing: each of
;;  * the fast form's suspension points must have the block of its number.
;;  * @param {string} name - The resumable form's name, for the error.
;;  * @param {list} blocks - (number . statements) pairs.
;;  * @returns {list} The same pairs, in order.
;;  */
(define (sort-blocks name blocks)
  (let ((table (make-vector (length blocks) #f)))
    (for-each (lambda (b)
                (if (>= (car b) (vector-length table))
                    (error "emit: a resumable form with a block missing" name))
                (vector-set! table (car b) b))
              blocks)
    (let ((sorted (vector->list table)))
      (if (memq #f sorted) (error "emit: a resumable form with a block missing" name))
      sorted)))

;; ---------------------------------------------------------------------------
;; Nested procedures and the unit
;; ---------------------------------------------------------------------------

;; /**
;;  * The factory for a nested procedure, emitting it the first time it is asked
;;  * for. Both forms of a parent ask for the same node and get the same one.
;;  * Recorded before emitting, so anything reached while emitting it finds the
;;  * name instead of starting again.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The nested procedure's name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {string} The factory's name.
;;  */
;; /**
;;  * Lambda IR nodes emitted as lifted direct-parameter loop helpers, and
;;  * whether each can suspend or return a pending tail call (by lambda node).
;;  */
(define lifted-lambdas (make-weak-table))
(define lifted-suspends (make-weak-table))

;; /**
;;  * Whether a lambda IR node is emitted as a lifted loop helper rather than a
;;  * closure factory.
;;  * @param {list} lam - A lambda IR node.
;;  * @returns {boolean}
;;  */
(define (lifted-loop-lambda? lam)
  (and (weak-table-ref lifted-lambdas lam) #t))

;; /**
;;  * The unit-level helper function for a lifted value-position loop, emitting
;;  * it the first time it is asked for. Both forms of its parent ask for the
;;  * same node and get the same helper name.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The helper's JavaScript name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {string} The helper's JavaScript name.
;;  */
(define (lifted-loop-for! u proc path lam)
  (or (cond ((assq lam (unit-emitted u)) => cdr) (else #f))
      (begin
        (weak-table-set! lifted-lambdas lam #t)
        (set-unit-emitted! u (cons (cons lam proc) (unit-emitted u)))
        (let ((items (render-lifted-loop u proc path lam)))
          (set-unit-factories! u (cons items (unit-factories u))))
        proc)))

;; /**
;;  * Renders a lifted value-position loop as a flat unit-level function taking
;;  * its free variables followed by its loop parameters, with no closure factory
;;  * and no closure context. When the loop can suspend or return a pending tail
;;  * call, emits its descriptor, raw/primitive marks (so stack flushing can
;;  * re-enter it directly), and resumable twin (or late stub); a pure lifted
;;  * loop emits only its fast form.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The helper's JavaScript name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {list} Its items.
;;  */
(define (render-lifted-loop u proc path lam)
  (let* ((shown (js-string (or (lambda-name lam) "loop")))
         ;; The fast form first: it determines suspension sites, depth, and
         ;; whether this lifted loop can suspend or tail-call.
         (fast (fast-form proc shown lam u path))
         (suspends? (weak-table-ref lifted-suspends lam))
         (twin (cond ((zero? (weak-table-ref site-counts lam)) #f)
                     ((unit-late u) (late-stub u proc shown lam path))
                     (else (twin-form (string-append proc "$r") shown lam u path))))
         (descriptor (string-append proc "$i")))
    (if suspends?
        (set-unit-factories! u (cons (append (list (string-append "const " descriptor " = R.compiledLambda("
                                                                  shown ", E);"))
                                             (if twin (in-enclosing-scopes u lam twin) '()))
                                     (unit-factories u))))
    (in-enclosing-scopes u lam
      (append (list (vector "" fast))
              (if suspends?
                  (list (string-append proc "[" (unit-runtime-name u '$RAW) "] = " proc "; "
                                       proc "[" (unit-runtime-name u '$PRIM) "] = " descriptor ";"))
                  '())))))

(define (factory-for! u proc path lam)
  (or (cond ((assq lam (unit-emitted u)) => cdr) (else #f))
      (let ((factory (string-append "$mk" proc)))
        (set-unit-emitted! u (cons (cons lam factory) (unit-emitted u)))
        (let ((items (render-factory u factory proc path lam)))
          (set-unit-factories! u (cons items (unit-factories u))))
        factory)))

;; /**
;;  * A nested procedure as a factory over its free variables, which makes its
;;  * fast form, and the procedure is that: its fast form alone, given its
;;  * lambda's descriptor, the unit's, which marks it a function taking Scheme
;;  * values and says what JavaScript needs of it (`CompiledLambda` in
;;  * src/core/interpreter/values.js), and itself as its raw entry, as a
;;  * primitive is, since a call site looks for the raw entry first and a
;;  * lookup that misses costs every call. A closure is made as often as the
;;  * code making it runs, and a procedure facing JavaScript over the fast
;;  * form, as the unit's own procedure has, was a second function made with
;;  * each and six properties set on it: what faces JavaScript is made the
;;  * first time the procedure crosses into JavaScript (`facingFunction`). A `letrec`
;;  * name the procedure refers to only itself by is declared here and
;;  * assigned before returning, so the recursive call resolves lexically -- a
;;  * named `let` is this shape, and usually a hot loop.
;;  *
;;  * Its resumable form is the unit's, made once rather than with each
;;  * closure, since a closure is made as often as the code making it runs: it
;;  * finds what the factory gives the fast form in the frames the fast form
;;  * saves (`captured-by-frames`). It goes among the unit's items here, before
;;  * the factory, or its stub where it is made later (`late-stub`). One that
;;  * never suspends has none.
;;  * @param {unit} u - The unit.
;;  * @param {string} factory - The factory's name.
;;  * @param {string} proc - The procedure's name.
;;  * @param {string} path - Its position in the tree of procedures.
;;  * @param {list} lam - Its lambda IR node.
;;  * @returns {list} Its items.
;;  */
(define (render-factory u factory proc path lam)
  (let* ((plan (unit-plan u))
         (names (function-names u lam))
         (params (map (lambda (v) (local-name names v)) (plan-free-of plan lam)))
         (own (map (lambda (v) (local-name names v)) (plan-self-of plan lam)))
         ;; A procedure made by a named `let` or an internal definition shows
         ;; as its name; any other, as `anonymous`, as the expander names it.
         (shown (js-string (or (lambda-name lam) "anonymous")))
         ;; The fast form first: it numbers the points it suspends at, which
         ;; the twin resumes at.
         (fast (fast-form proc shown lam u path))
         (twin (cond ((zero? (weak-table-ref site-counts lam)) #f)
                     ((unit-late u) (late-stub u proc shown lam path))
                     (else (twin-form (string-append proc "$r") shown lam u path))))
         (descriptor (string-append proc "$i"))
         (items (append
                  (if (null? own) '() (list (string-append "let " (string-join own ", ") ";")))
                  (list (vector "" fast)
                        (string-append proc "[" (unit-runtime-name u '$RAW) "] = " proc "; "
                                       proc "[" (unit-runtime-name u '$PRIM) "] = " descriptor ";"))
                  (map (lambda (self) (string-append self " = " proc ";")) own)
                  (list (string-append "return " proc ";")))))
    (set-unit-factories! u (cons (append (list (string-append "const " descriptor " = R.compiledLambda("
                                                              shown ", E" (if (lambda-rest lam) ", true" "")
                                                              ");"))
                                         (if twin (in-enclosing-scopes u lam twin) '()))
                                 (unit-factories u)))
    (cons (string-append "function " factory "(" (string-join params ", ") ") {")
          (in-enclosing-scopes u lam (list (vector "  " items) "}")))))

;; /**
;;  * The runtime values call sites and inline expansions use, each with the
;;  * local generated code names it by.
;;  *
;;  * Read from `R` once per procedure rather than at every call site: loading a
;;  * property of the runtime module on every call was worth up to 1.08x on
;;  * call-heavy code.
;;  */
(define runtime-constants
  '(($settle . "R.settleAt")
    ($UNWIND . "R.UNWIND") ($RAW . "R.SCHEME_RAW_CALL")
    ($add . "R.add") ($sub . "R.sub") ($mul . "R.mul") ($div . "R.div")
    ($min2 . "R.min2") ($max2 . "R.max2")
    ($bitAnd . "R.bitAnd") ($bitIor . "R.bitIor") ($bitXor . "R.bitXor") ($bitSet . "R.bitSet")
    ($lt . "R.lt") ($gt . "R.gt") ($le . "R.le") ($ge . "R.ge") ($numEq . "R.numEq")
    ($stack . "R.stack") ($flush . "R.flush") ($tailCall . "R.tailCall") ($PRIM . "R.SCHEME_PRIMITIVE")
    ($notProc . "R.notAProcedure") ($foreign . "R.callForeign")
    ($dbg . "R.debuggingCell(E)") ($fb . "R.fallbackCell(E)")
    ($READS . "R.RECORD_READS") ($WRITES . "R.RECORD_WRITES") ($TESTS . "R.RECORD_TESTS")
    ($MAKES . "R.RECORD_MAKES") ($RTYPE . "R.RECORD_TYPE")
    ($stored . "R.storedToScheme") ($storable . "R.storable")
    ($invoke0 . "R.invoke0") ($invoke1 . "R.invoke1") ($invoke2 . "R.invoke2")
    ($invoke3 . "R.invoke3") ($invoke4 . "R.invoke4") ($invoke5 . "R.invoke5")
    ($construct0 . "R.construct0") ($construct1 . "R.construct1") ($construct2 . "R.construct2")
    ($construct3 . "R.construct3") ($construct4 . "R.construct4") ($construct5 . "R.construct5")
    ($applyList . "R.applyList") ($applyList1 . "R.applyList1") ($applyList2 . "R.applyList2")
    ($applyList3 . "R.applyList3")))

;; /**
;;  * The declaration of the runtime values a unit's code uses, in the order
;;  * `runtime-constants` lists them.
;;  *
;;  * The emitter notes each one as it writes it (`runtime`), rather than
;;  * searching the finished code for them: the code of a large procedure runs
;;  * to hundreds of kilobytes, and reading it back a character at a time was
;;  * about a quarter of what compiling cost the canonical `scheme` program
;;  * under the tier.
;;  *
;;  * @param {list} used - The local names of the runtime values used, as
;;  *   symbols.
;;  * @returns {string} A `const` declaration, or "" if it uses none.
;;  */
(define (runtime-prelude used)
  (let ((declared (filter (lambda (c) (memq (car c) used)) runtime-constants)))
    (if (null? declared)
        ""
        (string-append "const "
                       (string-join (map (lambda (c) (string-append (symbol->string (car c)) " = " (cdr c)))
                                         declared)
                                    ", ")
                       ";"))))

;; /**
;;  * Generates the JavaScript for one lowered top-level procedure.
;;  *
;;  * The result is the body of a function taking the runtime `R`, the
;;  * environment `E` globals resolve in, and the constant pool `K`, and
;;  * returning the procedure. Each global is read through a cell, which its
;;  * resolver `G` finds on the first read, so a forward reference compiles and
;;  * a later redefinition or assignment is seen. A global with an inline
;;  * expansion also gets its primitive's cell and the primitive, for the
;;  * expansion's guard.
;;  *
;;  * @param {list} ir - The procedure's lambda IR node.
;;  * @param {list} globals - The globals it references, as symbols.
;;  * @param {list} library-globals - (key name . env) for each that is a
;;  *   library's own binding, read from the library's environment.
;;  * @param {string} name - Its display name.
;;  * @param {list} guarded - The globals with an expansion that are bound to
;;  *   their primitive here, which the caller finds out from the environment.
;;  * @param {boolean|symbol} [ways-back?] - Whether each procedure its code
;;  *   makes can be made an interpreted closure again (`way-back`), when the
;;  *   debugger says (#t), or, `fallback`, each procedure of it when an import
;;  *   taken for its primitive changes; not, by default.
;;  * @param {boolean} [scopes?] - Whether its source map is to have the scopes
;;  *   of its Scheme (scopes.scm); not, by default.
;;  * @param {list} [records] - The globals that hold a record's constructor,
;;  *   predicate, accessor or modifier where it will run, as (global kind .
;;  *   what) (`record-globals` in driver.scm); none, by default.
;;  * @param {list} [fixed] - Those of `guarded` whose binding nothing can
;;  *   change where it will run, so that their expansions test nothing of it
;;  *   (`fixed-primitives` in driver.scm); none, by default.
;;  * @returns {list} (source constants spans scopes unbacked?): the source,
;;  *   its constants, the span of each of its lines, or #f, which its source
;;  *   map is written from, the scopes it gives, or #f (`unit-scopes`), and
;;  *   whether, generated with ways back to fall back by, a procedure was left
;;  *   without one (`unit-unbacked?`).
;;  */
(define (generate-unit ir globals library-globals name guarded . options)
  (let* ((ways-back? (and (pair? options) (car options)))
         (scopes? (and (pair? options) (pair? (cdr options)) (cadr options)))
         (records (if (and (pair? options) (pair? (cdr options)) (pair? (cddr options))) (caddr options) '()))
         (fixed (if (and (pair? options) (pair? (cdr options)) (pair? (cddr options)) (pair? (cdddr options)))
                    (cadddr options)
                    '()))
         (late? (and (pair? options) (pair? (cdr options)) (pair? (cddr options)) (pair? (cdddr options))
                     (pair? (cddddr options)) (car (cddddr options))))
         (late (and late? (make-late-unit #f '() "scheme:///program")))
         (u (make-unit (plan-lifting ir) globals library-globals (global-indices globals) guarded fixed
                       '() '() '() (make-weak-table) '() (make-weak-table) ways-back?
                       (and scopes? (original-scopes ir globals library-globals))
                       records #f '() late (assigned-globals ir)))
         ;; The fast form first: it numbers the points it suspends at and
         ;; finds what a frame saves at each, and the twin resumes them.
         (key (js-string name))
         (fast (fast-form "$proc" key ir u ""))
         (twin (begin (if late (set-late-unit-unit! late u))
                      (if late
                          (late-stub u "$proc" key ir "")
                          (twin-form "$proc$r" key ir u ""))))
         (accessors (global-accessors u))
         (prelude (runtime-prelude (unit-runtime u)))
         (rendered
           ((if (unit-source-scopes u) render-items-with-ranges render-items)
             (in-file-scope u
               (append (if (string=? prelude "") '() (list prelude))
                       accessors
                       (frame-constructors u)
                       (map (lambda (factory) (vector "" factory)) (reverse (unit-factories u)))
                       ;; Placed after factories/lifted helpers so `const $F = { ... }` can
                       ;; reference `const`-bound lifted loop helpers without TDZ errors.
                       (if late (late-declarations u) '())
                       (list (vector "" fast)
                             (vector "" twin))
                       (let ((doubles (weak-table-ref raw-double-functions ir)))
                         (if doubles (list (vector "" doubles)) '()))
                       (list
                             (string-append "const $proc$js = R.markProcedure($proc, " key ", E"
                                            (if (lambda-rest ir) ", true" "") ");")
                             "$proc$js.$resume = $proc$r;"
                             "return $proc$js;")))))
         (scopes (unit-source-scopes u)))
    ;; Kept for the twins made later, which need none of the factories' text.
    (set-unit-factories! u '())
    (list (car rendered) (reverse (unit-constants u)) (cadr rendered)
          (and scopes
               (make-unit-scopes (original-scopes-file scopes) (original-scopes-root scopes) (caddr rendered)))
          (unit-unbacked? u))))

;; /**
;;  * The declarations of the cells and accessors of a unit's globals: a
;;  * global's cell, which its resolver `G` finds on the first read; for one
;;  * the unit assigns, its assigner `S`, which `A` makes on the first
;;  * assignment (`R.globalAssigner`); and for one whose primitive an
;;  * expansion guards, the primitive's cell and the primitive
;;  * (`generate-unit`).
;;  *
;;  * What the unit's procedures read on every use -- the cells, the
;;  * assigners, the primitives' cells -- is declared first, and what they
;;  * call only the first time, the resolvers and what makes each assigner,
;;  * after all of it. V8 gives each variable an inner function uses a slot of
;;  * the unit's context, in the order they are declared, and on ARM64 a slot
;;  * more than about 29 in takes an instruction more to read, its offset put
;;  * in a register first. Each global declared whole, its resolver and maker
;;  * beside its cell, put the later cells of a unit that names a dozen
;;  * globals past that: `triangl`'s `attempt`, two slots further on behind
;;  * the assigner of the global it assigns and its maker, ran 1.09-1.12
;;  * times slower in the process, where a unit also begins with the
;;  * runtime's aliases (benchmarks/results/triangl-context-2026-11-29/).
;;  *
;;  * The assigner is kept by a function of the unit's, as the cell is, and
;;  * not by the procedure assigning: written by the procedure itself, on a
;;  * branch taken once an iteration, the unit's variable made the rest of
;;  * the procedure slower on V8 -- `attempt` in
;;  * benchmarks/r7rs/src/triangl.scm, which assigns its answer, built ahead
;;  * of time 96.5 ms an iteration against 88.3 with the write in a function
;;  * (`benchmarks/results/followups-2026-11-29/`).
;;  * @param {unit} u - The unit.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (global-accessors u)
  (define (assigned? g) (memq g (unit-assigned u)))
  (define (literal g)
    (let ((library (assq g (unit-library-globals u))))
      (js-string (symbol->string (if library (cadr library) g)))))
  (define (holder g)
    (let ((library (assq g (unit-library-globals u))))
      (if library (constant u (cddr library)) "E")))
  (define (read-each-use g)
    (let ((i (global-index u g)))
      (cons (string-append "let C" i " = R.UNRESOLVED;"
                           (if (assigned? g) (string-append " let S" i " = null;") ""))
            (if (and (memq g (unit-guarded u)) (not (memq g (unit-fixed u))))
                (list (string-append "const W" i " = R.primitiveCell(" (literal g) "), P" i
                                     " = W" i ".primitive;"))
                '()))))
  (define (called-first-time g)
    (let ((i (global-index u g))
          (in (holder g))
          (name (literal g)))
      (string-append "const G" i " = () => (C" i " === R.UNRESOLVED ? (C" i " = R.globalCell(" in
                                    ", " name ")) : C" i ").v;"
                     (if (assigned? g)
                         (string-append " const A" i " = () => (S" i " = R.globalAssigner(" in ", "
                                        name "));")
                         ""))))
  (append (append-map read-each-use (unit-globals u))
          (map called-first-time (unit-globals u))))

;; ---------------------------------------------------------------------------
;; Resumable forms made when first needed
;; ---------------------------------------------------------------------------
;;
;; A resumable form runs only when a frame of its procedure is resumed, which
;; most procedures' frames never are, and generating it was half of what the
;; tier spent compiling -- the tier compiles as the program runs, so that was
;; up to two fifths of a short program's first run (task 143,
;; benchmarks/results/interpreted-share-2026-10-18/). So code the tier
;; compiles makes each procedure's resumable form the first time one of its
;; frames is resumed. The fast form needs nothing of it: it numbers the points
;; it suspends at and finds what a frame saves at each itself (`suspension`,
;; `note-fast-sites!`). In the resumable form's place is a stub, which faces
;; the runtime as the resumable form did -- a frame saved names it, and the
;; procedure's `$resume` is it -- and, called the first time, has the compiler
;; generate the resumable form from the IR the unit kept, and calls it, then
;; and every time after (`R.lateTwin`, `make-late-twin` in driver.scm).
;;
;; The resumable form made later is a function of its own, outside the unit,
;; so it is given what it would find there: the stub, by which it saves
;; frames, and for the unit's own procedure the procedure and its fast form,
;; to which it loops, as arguments each time -- a nested procedure's
;; resumable form finds its closure's in the frame, as one made with its fast
;; form does (`captured-by-frames`) -- and once, as it is made, the unit's
;; runtime and environment, its nested procedures' factories, and a constant
;; pool of its own. It declares its own cells of the globals it reads, which
;; are the same cells, and the constructors of the frames it saves.
;;
;; Only where the compiler runs beside the code: the prebuilt tables and a
;; program built ahead of time keep every resumable form, made with its fast
;; form, and so does code compiled for DevTools, whose source maps give the
;; scopes of both.

;; /**
;;  * The procedures of a unit whose resumable forms are made when first
;;  * needed, and what making one needs.
;;  * @property {unit} unit - The unit, its code generated.
;;  * @property {list} procedures - Each procedure, the latest first, as
;;  *   (lam name shown path given): its lambda IR node, its fast form's
;;  *   name, the name it shows as, its place in the tree of procedures, and the
;;  *   names of what its stub gives it (`late-stub`).
;;  * @property {string} url - Where the unit's code says it comes from
;;  *   (`source-url` in driver.scm), which its resumable forms' extends.
;;  */
(define-record-type late-unit
  (make-late-unit unit procedures url)
  late-unit?
  (unit late-unit-unit set-late-unit-unit!)
  (procedures late-unit-procedures set-late-unit-procedures!)
  (url late-unit-url set-late-unit-url!))

;; /**
;;  * The stub in a procedure's resumable form's place, which makes the
;;  * resumable form the first time it is called and calls it with what it
;;  * needs from around the stub: the stub itself, which the frames it saves
;;  * name, and for the unit's own procedure, the procedure and its fast form.
;;  * A nested procedure's resumable form finds those of its closure in the
;;  * frame (`captured-by-frames`), so its stub is the unit's, one for every
;;  * closure. `$T` and the procedure's number keep the form once made.
;;  * @param {unit} u - The unit.
;;  * @param {string} proc - The procedure's fast form's name.
;;  * @param {string} shown - The name it shows as, a JavaScript string literal.
;;  * @param {list} lam - Its lambda IR node.
;;  * @param {string} path - Its place in the tree of procedures.
;;  * @returns {list} Its items.
;;  */
(define (late-stub u proc shown lam path)
  (let* ((late (unit-late u))
         (index (length (late-unit-procedures late)))
         (cache (string-append "$T" (number->string index)))
         (given (cons (string-append proc "$r")
                      (if (string=? path "") (list (string-append proc "$js") proc) '()))))
    (set-late-unit-procedures! late (cons (list lam proc shown path given) (late-unit-procedures late)))
    (list (string-append "const " proc "$r = { " shown ": function ($pc, $f, $r) { return (" cache " ?? ("
                         cache " = R.lateTwin($L, " (number->string index) ", E, $F)))($pc, $f, $r, "
                         (string-join given ", ") "); } }[" shown "];"))))

;; /**
;;  * The lines a unit whose resumable forms are made later declares for its
;;  * stubs: the unit kept, a place for each made form, and its factories,
;;  * which the made forms call to make the procedures nested in theirs.
;;  * @param {unit} u - The unit, its code generated.
;;  * @returns {list} Lines of JavaScript.
;;  */
(define (late-declarations u)
  (let ((count (length (late-unit-procedures (unit-late u)))))
    (list (string-append "const $L = " (constant u (unit-late u)) ";")
          (string-append "let " (string-join (map (lambda (i) (string-append "$T" (number->string i)))
                                                  (iota count))
                                             ", ")
                         ";")
          (string-append "const $F = { " (string-join (map cdr (unit-emitted u)) ", ") " };"))))

;; /**
;;  * The code of a procedure's resumable form, made after its unit's: the body
;;  * of a function of the runtime `R`, the environment `E`, its constant pool
;;  * `K` and the unit's factories `F`, which returns the form, a function
;;  * taking what the stub gives it after its own three (`late-stub`). It is
;;  * generated as the unit would have generated it, in a unit of its own that
;;  * shares the first's names, lifting and globals, so that it names every
;;  * value as the fast form did.
;;  * @param {late-unit} late - The unit's procedures.
;;  * @param {integer} index - The procedure's number.
;;  * @returns {list} (source constants spans).
;;  */
(define (late-twin-code late index)
  (let* ((entries (late-unit-procedures late))
         (entry (list-ref entries (- (length entries) 1 index)))
         (base (late-unit-unit late))
         (u (make-unit (unit-plan base) (unit-globals base) (unit-library-globals base) (unit-global-indices base)
                       (unit-guarded base) (unit-fixed base) '() '() (unit-emitted base) (unit-sites base) '()
                       (unit-names base) (unit-ways-back? base) #f (unit-records base) #f '() #f
                       (unit-assigned base)))
         (lam (car entry))
         (proc (cadr entry))
         (twin (twin-form (string-append proc "$r") (caddr entry) lam u (cadddr entry)
                          (list-ref entry 4))))
    (if (pair? (unit-factories u))
        (error "emit: a resumable form made later met a procedure its unit had not made" proc))
    (let* ((factories (map cdr (unit-emitted u)))
           (prelude (runtime-prelude (unit-runtime u)))
           (rendered (render-items
                       (append (if (string=? prelude "") '() (list prelude))
                               (global-accessors u)
                               (frame-constructors u)
                               (if (null? factories)
                                   '()
                                   (list (string-append "const { " (string-join factories ", ") " } = F;")))
                               (list (vector "" twin) "return $late;")))))
      (list (car rendered) (reverse (unit-constants u)) (cadr rendered)))))

;; /**
;;  * The items of a unit as a range of the file's scope, if it has scopes,
;;  * each global it reads read through its cell.
;;  * @param {unit} u - The unit.
;;  * @param {list} items - The items.
;;  * @returns {list}
;;  */
(define (in-file-scope u items)
  (let ((scopes (unit-source-scopes u)))
    (if scopes
        (list (make-ranged-items (list (original-scopes-root scopes)) #f (lambda (g) (global-read u g)) 0 items))
        items)))
