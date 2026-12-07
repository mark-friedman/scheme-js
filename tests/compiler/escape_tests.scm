;; Which `call/cc`s are compiled as regions (src/compiler/escape.scm)
;;
;; Runs in the compiler's own environment, from source run through the real
;; expander (`analyze-lambda`, which the test runner provides). These check
;; which sites the analysis takes for escapes only, and what it relies on;
;; that a region gives the interpreter's answers, every way an escape can
;; travel, is checked in both tiers by tests/tiers/escape_tests.scm and built
;; ahead of time by tests/functional/ahead_program_tests.js.

;; Whether a reference holds a known library procedure for good: always, or
;; never. (Named apart from cp0_tests.scm's, since these files share one
;; environment.)
(define (escape-test-usable ref kind) #t)
(define (escape-test-unusable ref kind) #f)

;; The procedure a reference holds, if its unit defines it for good: none.
(define (escape-test-no-callee ref) #f)

;; /**
;;  * A local's name as written, without the suffix the expander's renaming
;;  * gives it.
;;  * @param {symbol} name - The name.
;;  * @returns {symbol}
;;  */
(define (written-local name)
  (let* ((text (symbol->string name))
         (cut-at (let find ((i 0))
                   (cond ((>= (+ i 1) (string-length text)) #f)
                         ((and (char=? (string-ref text i) #\_) (char=? (string-ref text (+ i 1)) #\$)) i)
                         (else (find (+ i 1)))))))
    (if cut-at (string->symbol (substring text 0 cut-at)) name)))

;; /**
;;  * The parameter of each receiver the analysis takes a definition's
;;  * `call/cc`s for, in the order of the text, as written.
;;  * @param {list} definition - A `define` form, as data.
;;  * @param {procedure} usable? - As `escape-sites` takes it.
;;  * @param {procedure} callee - As `escape-sites` takes it.
;;  * @returns {list} Symbols.
;;  */
(define (region-names definition usable? callee)
  (let-values (((sites taken) (escape-sites (analyze-lambda definition) usable? callee)))
    (map (lambda (site) (written-local (car (ast-1 (car (ast-2 site)))))) sites)))

;; /**
;;  * What a definition's regions rely on: the names of the references whose
;;  * procedures were found to call a continuation they are given and do
;;  * nothing else with it.
;;  * @param {list} definition - A `define` form, as data.
;;  * @param {procedure} callee - As `escape-sites` takes it.
;;  * @returns {list} Symbols.
;;  */
(define (relied-on definition callee)
  (let-values (((sites taken) (escape-sites (analyze-lambda definition) escape-test-unusable callee)))
    (delete-duplicates (map ast-1 taken))))

;; /**
;;  * A callee lookup that finds each of some definitions by name.
;;  * @param {list} definitions - `define` forms, as data.
;;  * @returns {procedure} Given a reference, the lambda of the definition of
;;  *   its name, or #f.
;;  */
(define (callees-of definitions)
  (let ((lambdas (map (lambda (definition) (cons (caadr definition) (analyze-lambda definition)))
                      definitions)))
    (lambda (ref)
      (and (eq? (ast-tag ref) 'var)
           (cond ((assq (ast-1 ref) lambdas) => cdr) (else #f))))))

(define passes-on
  (callees-of '((define (addc x y k) (if (zero? y) (k x) (addc (+ x 1) (- y 1) k)))
                (define (keeps x c) (set! kept c) (c x))
                (define (gives-back x c) c)
                (define (calls-later x c) (lambda () (c x)))
                (define (to-keeps x c) (keeps x c)))))

(test-group "escape: the continuation only called"
  (test "called in the receiver's body" '(k)
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) (k 1))))) escape-test-unusable escape-test-no-callee))
  (test "called, in tail position" '(k)
        (region-names '(define (f) (call/cc (lambda (k) (k 1)))) escape-test-unusable escape-test-no-callee))
  (test "never used at all" '(k)
        (region-names '(define (f x) (+ 1 (call/cc (lambda (k) (g x))))) escape-test-unusable escape-test-no-callee))
  (test "from a loop in the receiver" '(k)
        (region-names '(define (f n) (call/cc (lambda (k) (let loop ((i n)) (if (= i 0) (k 'done) (loop (- i 1)))))))
                      escape-test-unusable escape-test-no-callee))
  (test "from a let-bound procedure only called" '(k)
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) (let ((out (lambda (x) (k x)))) (out 1) 2)))))
                      escape-test-unusable escape-test-no-callee))
  (test "an inner binding of the same name is another variable" '(k)
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) (let ((k 5)) k))))) escape-test-unusable escape-test-no-callee))
  (test "to an outer region from an inner one: both" '(outer inner)
        (region-names '(define (f) (+ 1 (call/cc (lambda (outer) (+ 1 (call/cc (lambda (inner) (outer 5))))))))
                      escape-test-unusable escape-test-no-callee)))

(test-group "escape: the continuation kept, returned or handed on"
  (test "stored" '()
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) (set! g k) 1)))) escape-test-unusable escape-test-no-callee))
  (test "returned" '()
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) k)))) escape-test-unusable escape-test-no-callee))
  (test "assigned" '()
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) (set! k 1) 2)))) escape-test-unusable escape-test-no-callee))
  (test "given to a procedure the unit does not define" '()
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) (g k))))) escape-test-unusable escape-test-no-callee))
  (test "called from a lambda that is a value" '()
        (region-names '(define (f l) (+ 1 (call/cc (lambda (k) (map (lambda (x) (k x)) l)))))
                      escape-test-unusable escape-test-no-callee))
  (test "from a let-bound procedure that is itself a value" '()
        (region-names '(define (f) (+ 1 (call/cc (lambda (k) (let ((out (lambda (x) (k x)))) (g out))))))
                      escape-test-unusable escape-test-no-callee))
  (test "the receiver not written in place" '()
        (region-names '(define (f r) (+ 1 (call/cc r))) escape-test-unusable escape-test-no-callee))
  (test "a local named call/cc is not the primitive" '()
        (region-names '(define (f call/cc) (+ 1 (call/cc (lambda (k) (k 1))))) escape-test-unusable escape-test-no-callee)))

(test-group "escape: handed to procedures of the unit"
  (test "one that only calls it, passing it on to itself, as fibc's addc" '(k)
        (region-names '(define (f x) (+ 1 (call/cc (lambda (k) (addc x 3 k))))) escape-test-unusable passes-on))
  (test "which the region relies on" '(addc)
        (relied-on '(define (f x) (+ 1 (call/cc (lambda (k) (addc x 3 k))))) passes-on))
  (test "one that stores it" '()
        (region-names '(define (f x) (+ 1 (call/cc (lambda (k) (keeps x k))))) escape-test-unusable passes-on))
  (test "one that returns it" '()
        (region-names '(define (f x) (+ 1 (call/cc (lambda (k) (gives-back x k))))) escape-test-unusable passes-on))
  (test "one that makes a procedure calling it" '()
        (region-names '(define (f x) (+ 1 (call/cc (lambda (k) (calls-later x k))))) escape-test-unusable passes-on))
  (test "one that hands it to one that stores it" '()
        (region-names '(define (f x) (+ 1 (call/cc (lambda (k) (to-keeps x k))))) escape-test-unusable passes-on)))

(test-group "escape: in tail position"
  (test "a receiver ending in a call of a procedure is kept a capture" '()
        (region-names '(define (f n) (call/cc (lambda (k) (f (- n 1))))) escape-test-unusable escape-test-no-callee))
  (test "but not where the call/cc is not in tail position" '(k)
        (region-names '(define (f n) (+ 1 (call/cc (lambda (k) (f (- n 1)))))) escape-test-unusable escape-test-no-callee))
  (test "nor one ending in a constant" '(return)
        (region-names '(define (f l) (call/cc (lambda (return) (if (null? l) (return 0)) #f)))
                      escape-test-unusable escape-test-no-callee)))

(test-group "escape: guard, with-exception-handler and dynamic-wind"
  (test "guard, where with-exception-handler is the library's" '(guard-exit)
        (region-names '(define (f x) (guard (e (#t 0)) (g x))) escape-test-usable escape-test-no-callee))
  (test "guard, where it may not be" '()
        (region-names '(define (f x) (guard (e (#t 0)) (g x))) escape-test-unusable escape-test-no-callee))
  (test "called from a handler and a thunk the library's with-exception-handler is given" '(k)
        (region-names '(define (f x)
                         (+ 1 (call/cc (lambda (k) (with-exception-handler (lambda (e) (k e)) (lambda () (k x)))))))
                      escape-test-usable escape-test-no-callee))
  (test "and from a thunk the library's dynamic-wind is given" '(k)
        (region-names '(define (f x)
                         (call/cc (lambda (k) (dynamic-wind (lambda () #f) (lambda () (k x)) (lambda () #f)))))
                      escape-test-usable escape-test-no-callee))
  (test "an outer region's continuation called from an inner guard's clause" '(k guard-exit)
        (region-names '(define (f x) (+ 1 (call/cc (lambda (k) (guard (e (#t (k e))) (g x))))))
                      escape-test-usable escape-test-no-callee)))
