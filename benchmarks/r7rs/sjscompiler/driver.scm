;;; driver.scm -- the benchmark around the Scheme-JS compiler: compiling a
;;; corpus of lambdas to JavaScript, as the compiler compiles a program's
;;; procedures, and checking what it generated.

;; ---------------------------------------------------------------------------
;; Compiling the corpus
;; ---------------------------------------------------------------------------

;; The globals with an inline expansion (inline.scm), as the compiler's driver
;; finds them once (`expandable-globals` in src/compiler/driver.scm).
(define expandable (inline-expansion-names))

;; /**
;;  * The JavaScript the compiler generates for one lambda of the corpus, as its
;;  * driver generates a top-level procedure's (`emit-lowered` in
;;  * src/compiler/driver.scm): lowered, then generated with every global that
;;  * has an inline expansion taken to be bound to its primitive, as in a
;;  * program that redefines none.
;;  * @param {list} entry - (name lambda): the procedure's name, and its lambda
;;  *   as the expander's core form.
;;  * @returns {string} The JavaScript, or why the lowering refused the lambda.
;;  */
(define (compile-entry entry)
  (start-tables!)
  (let ((lowered (lower-lambda (cadr entry))))
    (if (lowering-failure? lowered)
        (lowering-failure-reason lowered)
        (let ((globals (lowered-globals lowered)))
          (car (generate-unit (lowered-ir lowered) globals (lowered-library-globals lowered) (car entry)
                              (filter (lambda (g) (memq g expandable)) globals)))))))

;; /**
;;  * The JavaScript for every lambda of the corpus, in its order.
;;  * @param {list} corpus - Its entries, as `compile-entry` takes them.
;;  * @returns {list} Strings.
;;  */
(define (compile-corpus corpus)
  (let loop ((corpus corpus) (out '()))
    (if (null? corpus)
        (reverse out)
        (loop (cdr corpus) (cons (compile-entry (car corpus)) out)))))

;; ---------------------------------------------------------------------------
;; Checking it
;; ---------------------------------------------------------------------------

;; /**
;;  * What the compiler generated, in three numbers: how many lambdas, how many
;;  * characters of JavaScript, and a hash of them. Both read the characters as
;;  * R7RS leaves them alike in every Scheme: in lower case, without digits, and
;;  * in any order.
;;  *
;;  * - R7RS leaves the order in which a call's arguments are evaluated to the
;;  *   implementation, and the compiler numbers its temporaries and constants
;;  *   as it makes them, some inside arguments. A Scheme that evaluates right
;;  *   to left -- Chibi does -- generates the same code with them numbered
;;  *   otherwise, and its declarations, which list them by number, in another
;;  *   order. So the digits are left out, and the hash adds a value for each
;;  *   character, whatever its place.
;;  * - R7RS leaves the case of the digits `number->string` writes in base 16 to
;;  *   the implementation, and the compiler writes some in the names it makes
;;  *   of identifiers JavaScript does not allow.
;;  *
;;  * Any other difference -- a character more or less, or another in its place
;;  * -- changes the count or the hash.
;;  * @param {list} sources - The JavaScript, a string for each lambda.
;;  * @returns {list} (lambdas characters hash)
;;  */
(define (digest sources)
  (let loop ((sources sources) (lambdas 0) (characters 0) (hash 0))
    (if (null? sources)
        (list lambdas characters hash)
        (let ((s (car sources)))
          (let scan ((i 0) (characters characters) (hash hash))
            (cond ((= i (string-length s))
                   (loop (cdr sources) (+ lambdas 1) characters hash))
                  ((char-numeric? (string-ref s i))
                   (scan (+ i 1) characters hash))
                  (else
                   (let ((code (char->integer (char-downcase (string-ref s i)))))
                     (scan (+ i 1) (+ characters 1) (modulo (+ hash (* code code code)) 1000003))))))))))

;; ---------------------------------------------------------------------------
;; The benchmark
;; ---------------------------------------------------------------------------

;; /**
;;  * Reads the count, the file of the corpus and its digest, reads the corpus,
;;  * and compiles it count times, timed as the suite times every program.
;;  * Reading the corpus is not timed: the work is the compiler's.
;;  */
(define (run-benchmark)
  (let* ((count (read))
         (input (read))
         (output (read))
         (s2 (number->string count))
         (name "sjscompiler")
         (corpus (call-with-input-file input read)))
    (run-r7rs-benchmark
     (string-append name ":" s2)
     count
     (lambda () (compile-corpus (hide count corpus)))
     (lambda (result) (equal? (digest result) output)))))
