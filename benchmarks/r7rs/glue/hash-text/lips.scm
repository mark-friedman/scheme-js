;;; lips.scm -- what hash-text.scm needs that R7RS-small lacks, for
;;; LIPS, which has no hash tables, iota or SRFI 152, and whose string-split and
;;; string-join take other arguments.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

;; iota, and what it calls:
;; Scheme-JS's, from src/extras/scheme/list_lib.scm.

;; /**
;;  * Signals an error unless an argument is a non-negative exact integer.
;;  * @param {string} who - The procedure checking, for the message.
;;  * @param {*} k - The argument.
;;  * @returns {unspecified}
;;  */
(define (check-count who k)
  (if (not (and (exact-integer? k) (>= k 0)))
      (error (string-append who ": expected a non-negative exact integer") k)))

;; /**
;;  * The numbers start, start+step, ... -- count of them.
;;  * @param {integer} count - How many.
;;  * @param {number} [start=0] - The first.
;;  * @param {number} [step=1] - The difference between successive numbers.
;;  * @returns {list} The numbers.
;;  */
(define (iota count . options)
  (check-count "iota" count)
  (let ((start (if (pair? options) (car options) 0))
        (step (if (and (pair? options) (pair? (cdr options))) (cadr options) 1)))
    (let loop ((i (- count 1)) (acc '()))
      (if (< i 0) acc (loop (- i 1) (cons (+ start (* i step)) acc))))))

;; make-comparator make-eq-comparator make-default-comparator:
;; written for this glue.

;; SRFI 128's comparators, as far as the program uses them: a table is made
;; from one, and needs only its equality, so here a comparator is its
;; equality predicate.

;; /**
;;  * A comparator of a type test, an equality, an ordering and a hash.
;;  * @returns {procedure} The equality.
;;  */
(define (make-comparator type-test equality ordering hash) equality)

;; /**
;;  * The comparator of `eq?`.
;;  * @returns {procedure}
;;  */
(define (make-eq-comparator) eq?)

;; /**
;;  * The default comparator, whose equality is `equal?`'s.
;;  * @returns {procedure}
;;  */
(define (make-default-comparator) equal?)

;; make-hash-table hash-table-set! hash-table-ref/default string-hash:
;; written for this glue.

;; SRFI 125's hash tables, as far as the program uses them, for a Scheme with
;; none: a vector of buckets, each a list of key-value pairs, with a hash of
;; the key choosing the bucket. The program's tables hold eight to sixteen
;; keys, and are never resized.

;; /**
;;  * A hash of a string: its characters' codes, folded.
;;  * @param {string} s - The string.
;;  * @returns {integer} A non-negative fixnum.
;;  */
(define (string-hash s)
  (let ((n (string-length s)))
    (let loop ((i 0) (h 0))
      (if (= i n)
          h
          (loop (+ i 1) (modulo (+ (* h 31) (char->integer (string-ref s i))) 1048573))))))

;; /**
;;  * A hash of any object that equal? objects share: strings and symbols by
;;  * their characters, pairs and vectors by their elements, numbers and
;;  * characters by their values.
;;  * @param {*} x - The object.
;;  * @returns {integer} A non-negative fixnum.
;;  */
(define (object-hash x)
  (cond ((string? x) (string-hash x))
        ((symbol? x) (string-hash (symbol->string x)))
        ((pair? x) (modulo (+ (* 31 (object-hash (car x))) (object-hash (cdr x))) 1048573))
        ((vector? x) (object-hash (vector->list x)))
        ((exact-integer? x) (modulo x 1048573))
        ((char? x) (char->integer x))
        ((eq? x #t) 1)
        ((eq? x #f) 2)
        ((null? x) 3)
        (else 0)))

;; How many buckets a table has.
(define hash-table-width 64)

;; /**
;;  * A hash table keyed by a comparator's equality.
;;  * @param {procedure} comparator - The comparator: its equality.
;;  * @returns {pair} The equality and the vector of buckets.
;;  */
(define (make-hash-table comparator)
  (cons comparator (make-vector hash-table-width '())))

;; /**
;;  * The key-value pair a table holds for a key, or #f.
;;  * @param {pair} table - The table.
;;  * @param {*} key - The key.
;;  * @returns {pair|boolean}
;;  */
(define (hash-table-entry table key)
  (let ((same? (car table)))
    (let loop ((entries (vector-ref (cdr table) (modulo (object-hash key) hash-table-width))))
      (cond ((null? entries) #f)
            ((same? (caar entries) key) (car entries))
            (else (loop (cdr entries)))))))

;; /**
;;  * Associates a value with a key in a table.
;;  * @param {pair} table - The table.
;;  * @param {*} key - The key.
;;  * @param {*} value - The value.
;;  */
(define (hash-table-set! table key value)
  (let ((entry (hash-table-entry table key)))
    (if entry
        (set-cdr! entry value)
        (let ((i (modulo (object-hash key) hash-table-width)))
          (vector-set! (cdr table) i (cons (cons key value) (vector-ref (cdr table) i)))))))

;; /**
;;  * The value a table holds for a key, or a default.
;;  * @param {pair} table - The table.
;;  * @param {*} key - The key.
;;  * @param {*} default - What to answer if the table has no such key.
;;  * @returns {*}
;;  */
(define (hash-table-ref/default table key default)
  (let ((entry (hash-table-entry table key)))
    (if entry (cdr entry) default)))

;; string-search, which string-split calls:
;; written for this glue.

;; /**
;;  * Where a string first occurs in another at or after a position, or #f.
;;  * @param {string} s - The string searched.
;;  * @param {string} pattern - What is looked for.
;;  * @param {integer} from - Where to begin.
;;  * @returns {integer|boolean} The index, or #f.
;;  */
(define (string-search s pattern from)
  (let ((n (string-length s))
        (m (string-length pattern)))
    (let search ((i from))
      (and (<= (+ i m) n)
           (let compare ((j 0))
             (cond ((= j m) i)
                   ((char=? (string-ref s (+ i j)) (string-ref pattern j)) (compare (+ j 1)))
                   (else (search (+ i 1)))))))))

;; string-contains string-prefix?:
;; written for this glue.

;; /**
;;  * SRFI 152's string-contains, without its ranges: where the second string
;;  * first occurs in the first, or #f.
;;  * @param {string} s - The string searched.
;;  * @param {string} pattern - What is looked for.
;;  * @returns {integer|boolean}
;;  */
(define (string-contains s pattern)
  (string-search s pattern 0))

;; /**
;;  * SRFI 152's string-prefix?, without its ranges: whether the first string
;;  * begins the second.
;;  * @param {string} prefix - What it may begin with.
;;  * @param {string} s - The string.
;;  * @returns {boolean}
;;  */
(define (string-prefix? prefix s)
  (let ((m (string-length prefix)))
    (and (<= m (string-length s))
         (let compare ((j 0))
           (or (= j m)
               (and (char=? (string-ref prefix j) (string-ref s j))
                    (compare (+ j 1))))))))

;; string-split:
;; written for this glue.

;; /**
;;  * SRFI 152's string-split, with its default grammar, infix, and no limit:
;;  * the pieces of a string between occurrences of a delimiter.
;;  * @param {string} s - The string.
;;  * @param {string} delimiter - What separates the pieces; not empty.
;;  * @returns {list} The pieces, in order: none for an empty string.
;;  */
(define (string-split s delimiter)
  (let ((n (string-length s))
        (m (string-length delimiter)))
    (if (= n 0)
        '()
        (let loop ((start 0) (pieces '()))
          (let ((at (string-search s delimiter start)))
            (if at
                (loop (+ at m) (cons (substring s start at) pieces))
                (reverse (cons (substring s start n) pieces))))))))

;; string-join:
;; Scheme-JS's, from src/extras/scheme/string_lib.scm.

;; /**
;;  * Strings joined by a delimiter. The grammar says where delimiters go:
;;  * `infix` between the strings, `strict-infix` the same but refusing an
;;  * empty list, `prefix` before each and `suffix` after each.
;;  * @param {list} strings - The strings.
;;  * @param {string} [delimiter=" "] - The delimiter.
;;  * @param {symbol} [grammar='infix] - Where it goes.
;;  * @returns {string} The result.
;;  */
(define (string-join strings . options)
  (let ((delimiter (if (pair? options) (car options) " "))
        (grammar (if (and (pair? options) (pair? (cdr options))) (cadr options) 'infix)))
    (cond ((and (null? strings) (eq? grammar 'strict-infix))
           (error "string-join: an empty list cannot be joined with a strict-infix grammar"))
          ((null? strings) "")
          ((eq? grammar 'prefix)
           (let loop ((xs strings) (acc ""))
             (if (null? xs) acc (loop (cdr xs) (string-append acc delimiter (car xs))))))
          ((eq? grammar 'suffix)
           (let loop ((xs strings) (acc ""))
             (if (null? xs) acc (loop (cdr xs) (string-append acc (car xs) delimiter)))))
          ((memq grammar '(infix strict-infix))
           (let loop ((xs (cdr strings)) (acc (car strings)))
             (if (null? xs) acc (loop (cdr xs) (string-append acc delimiter (car xs))))))
          (else (error "string-join: unknown grammar" grammar)))))
