;;; main.scm -- what sjscompiler.scm needs that R7RS-small lacks, for
;;; main's interpreter, from before the compiler, which has none of the three SRFIs.
;;;
;;; Made by benchmarks/r7rs/sjscompiler/make.scm, which says where each
;;; procedure comes from and why. The harness inserts it after the program's
;;; import declaration.

;; cons* iota take drop drop-right last count fold fold-right append-map filter-map map-in-order filter remove find any every list-index take-while delete delete-duplicates lset-union string-every string-contains-right string-concatenate string-concatenate-reverse string-join:
;; Scheme-JS's, from src/extras/scheme/.

;; /**
;;  * Signals an error unless an argument is a procedure.
;;  * @param {string} who - The procedure checking, for the message.
;;  * @param {*} f - The argument.
;;  * @returns {unspecified}
;;  */
(define (check-procedure who f)
  (if (not (procedure? f))
      (error (string-append who ": expected a procedure") f)))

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
;;  * The first element of each list, or #f if any list has run out.
;;  * @param {list} lists - The lists.
;;  * @returns {list|boolean} The elements, or #f.
;;  */
(define (cars-of lists)
  (let loop ((lists lists) (acc '()))
    (cond ((null? lists) (reverse acc))
          ((pair? (car lists)) (loop (cdr lists) (cons (car (car lists)) acc)))
          (else #f))))

;; /**
;;  * The rest of each list.
;;  * @param {list} lists - The lists, none of them empty.
;;  * @returns {list} Their cdrs.
;;  */
(define (cdrs-of lists) (map cdr lists))

;; /**
;;  * Like `list`, except that the last argument is the tail of the result.
;;  * @param {*} first - The first argument.
;;  * @param {...*} rest - The rest, the last of them the tail.
;;  * @returns {*} The list.
;;  */
(define (cons* first . rest)
  (if (null? rest)
      first
      (let ((backwards (reverse (cons first rest))))
        (fold cons (car backwards) (cdr backwards)))))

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

;; /**
;;  * The first k elements of a list.
;;  * @param {list} l - The list, which may be dotted or circular.
;;  * @param {integer} k - How many.
;;  * @returns {list} A new list.
;;  */
(define (take l k)
  (check-count "take" k)
  (let loop ((l l) (k k) (acc '()))
    (cond ((= k 0) (reverse acc))
          ((pair? l) (loop (cdr l) (- k 1) (cons (car l) acc)))
          (else (error "take: list has fewer elements than requested" k)))))

;; /**
;;  * All but the first k elements of a list: its kth tail, shared.
;;  * @param {list} l - The list.
;;  * @param {integer} k - How many to skip.
;;  * @returns {*} The tail.
;;  */
(define (drop l k)
  (check-count "drop" k)
  (let loop ((l l) (k k))
    (cond ((= k 0) l)
          ((pair? l) (loop (cdr l) (- k 1)))
          (else (error "drop: list has fewer elements than requested" k)))))

;; /**
;;  * All but the last k elements of a finite list.
;;  * @param {list} l - The list, which may be dotted.
;;  * @param {integer} k - How many to leave off.
;;  * @returns {list} A new list.
;;  */
(define (drop-right l k)
  (let loop ((lag l) (lead (drop l k)) (acc '()))
    (if (pair? lead)
        (loop (cdr lag) (cdr lead) (cons (car lag) acc))
        (reverse acc))))

;; /**
;;  * The last pair of a non-empty finite list.
;;  * @param {pair} l - The list.
;;  * @returns {pair} Its last pair.
;;  */
(define (last-pair l)
  (if (not (pair? l)) (error "last-pair: expected a non-empty list" l))
  (let loop ((l l))
    (if (pair? (cdr l)) (loop (cdr l)) l)))

;; /**
;;  * The last element of a non-empty finite list.
;;  * @param {pair} l - The list.
;;  * @returns {*} Its last element.
;;  */
(define (last l)
  (if (not (pair? l)) (error "last: expected a non-empty list" l))
  (car (last-pair l)))

;; /**
;;  * The lists in a list, appended.
;;  * @param {list} lists - The lists; the last may be any object.
;;  * @returns {*} The result.
;;  */
(define (concatenate lists) (reduce-right append '() lists))

;; /**
;;  * How many elements, or groups of elements taken in step, satisfy a
;;  * predicate.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {integer} The count.
;;  */
(define (count pred l . lists)
  (check-procedure "count" pred)
  (apply fold (lambda args
                (let ((n (last args)))
                  (if (apply pred (drop-right args 1)) (+ n 1) n)))
         0 l lists))

;; /**
;;  * Folds a procedure over lists from the left: `(kons elt ... acc)` for each
;;  * element, or group of elements taken in step, starting from `knil`.
;;  * @param {procedure} kons - Takes the elements and the accumulator.
;;  * @param {*} knil - The initial accumulator.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {*} The final accumulator.
;;  */
(define (fold kons knil l . lists)
  (check-procedure "fold" kons)
  (if (null? lists)
      (let loop ((l l) (acc knil))
        (if (pair? l) (loop (cdr l) (kons (car l) acc)) acc))
      (let loop ((ls (cons l lists)) (acc knil))
        (let ((cars (cars-of ls)))
          (if cars
              (loop (cdrs-of ls) (apply kons (append cars (list acc))))
              acc)))))

;; /**
;;  * Folds a procedure over lists from the right: `(kons elt ... acc)` from the
;;  * last element to the first.
;;  * @param {procedure} kons - Takes the elements and the accumulator.
;;  * @param {*} knil - The initial accumulator.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {*} The final accumulator.
;;  */
(define (fold-right kons knil l . lists)
  (check-procedure "fold-right" kons)
  (if (null? lists)
      (fold kons knil (reverse l))
      (fold (lambda (group acc) (apply kons (append group (list acc))))
            knil
            (reverse (apply map list l lists)))))

;; /**
;;  * `fold` without an initial value: the first element starts the
;;  * accumulator, and an empty list gives `ridentity`.
;;  * @param {procedure} f - Takes an element and the accumulator.
;;  * @param {*} ridentity - The result for an empty list.
;;  * @param {list} l - The list.
;;  * @returns {*} The result.
;;  */
(define (reduce f ridentity l)
  (check-procedure "reduce" f)
  (if (pair? l) (fold f (car l) (cdr l)) ridentity))

;; /**
;;  * `fold-right` without an initial value: `(f x1 (f x2 ... (f xn-1 xn)))`.
;;  * @param {procedure} f - Takes an element and the accumulator.
;;  * @param {*} ridentity - The result for an empty list.
;;  * @param {list} l - The list.
;;  * @returns {*} The result.
;;  */
(define (reduce-right f ridentity l)
  (check-procedure "reduce-right" f)
  (if (pair? l)
      (let ((backwards (reverse l)))
        (fold f (car backwards) (cdr backwards)))
      ridentity))

;; /**
;;  * Maps a list-returning procedure over lists and appends the results.
;;  * @param {procedure} f - Returns a list per element or group of elements.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {list} The results, appended.
;;  */
(define (append-map f l . lists)
  (check-procedure "append-map" f)
  (concatenate (apply map-in-order f l lists)))

;; /**
;;  * `map`, keeping only the true results.
;;  * @param {procedure} f - The procedure.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {list} The true results, in order.
;;  */
(define (filter-map f l . lists)
  (check-procedure "filter-map" f)
  (filter (lambda (x) x) (apply map-in-order f l lists)))

;; /**
;;  * `map`, with the procedure applied to the elements in order, first to last.
;;  * R7RS leaves `map`'s order unspecified, which matters when the procedure has
;;  * effects.
;;  * @param {procedure} f - The procedure.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {list} The results.
;;  */
(define (map-in-order f l . lists)
  (check-procedure "map-in-order" f)
  (if (null? lists)
      (let loop ((l l) (acc '()))
        (if (pair? l)
            (let ((y (f (car l)))) (loop (cdr l) (cons y acc)))
            (reverse acc)))
      (let loop ((ls (cons l lists)) (acc '()))
        (let ((cars (cars-of ls)))
          (if cars
              (let ((y (apply f cars))) (loop (cdrs-of ls) (cons y acc)))
              (reverse acc))))))

;; /**
;;  * The elements of a list that satisfy a predicate, in order.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - The list.
;;  * @returns {list} The elements kept.
;;  */
(define (filter pred l)
  (check-procedure "filter" pred)
  (let loop ((l l) (acc '()))
    (cond ((not (pair? l)) (reverse acc))
          ((pred (car l)) (loop (cdr l) (cons (car l) acc)))
          (else (loop (cdr l) acc)))))

;; /**
;;  * The elements of a list that do not satisfy a predicate, in order.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - The list.
;;  * @returns {list} The elements left.
;;  */
(define (remove pred l)
  (check-procedure "remove" pred)
  (filter (lambda (x) (not (pred x))) l))

;; /**
;;  * The first tail of a list whose car satisfies a predicate.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - The list.
;;  * @returns {pair|boolean} The tail, or #f.
;;  */
(define (find-tail pred l)
  (check-procedure "find-tail" pred)
  (let loop ((l l))
    (and (pair? l)
         (if (pred (car l)) l (loop (cdr l))))))

;; /**
;;  * The first element of a list that satisfies a predicate.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - The list.
;;  * @returns {*} The element, or #f.
;;  */
(define (find pred l)
  (let ((tail (find-tail pred l)))
    (and tail (car tail))))

;; /**
;;  * The first true result of a predicate over the elements of lists, or of
;;  * groups of elements taken in step. The last call is a tail call.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {*} The first true result, or #f.
;;  */
(define (any pred l . lists)
  (check-procedure "any" pred)
  (if (null? lists)
      (and (pair? l)
           (let loop ((l l))
             (if (pair? (cdr l))
                 (or (pred (car l)) (loop (cdr l)))
                 (pred (car l)))))
      (let loop ((ls (cons l lists)))
        (let ((cars (cars-of ls)))
          (and cars
               (let ((next (cdrs-of ls)))
                 (if (cars-of next)
                     (or (apply pred cars) (loop next))
                     (apply pred cars))))))))

;; /**
;;  * Whether a predicate holds for every element of lists, or group taken in
;;  * step: #f at the first failure, else the last result, or #t if there were
;;  * none. The last call is a tail call.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {*} The result.
;;  */
(define (every pred l . lists)
  (check-procedure "every" pred)
  (if (null? lists)
      (or (not (pair? l))
          (let loop ((l l))
            (if (pair? (cdr l))
                (and (pred (car l)) (loop (cdr l)))
                (pred (car l)))))
      (let loop ((ls (cons l lists)))
        (let ((cars (cars-of ls)))
          (or (not cars)
              (let ((next (cdrs-of ls)))
                (if (cars-of next)
                    (and (apply pred cars) (loop next))
                    (apply pred cars))))))))

;; /**
;;  * The index of the first element, or group taken in step, that satisfies a
;;  * predicate.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - A list.
;;  * @param {...list} lists - More lists.
;;  * @returns {integer|boolean} The index, or #f.
;;  */
(define (list-index pred l . lists)
  (check-procedure "list-index" pred)
  (let loop ((ls (cons l lists)) (i 0))
    (let ((cars (cars-of ls)))
      (and cars
           (if (apply pred cars) i (loop (cdrs-of ls) (+ i 1)))))))

;; /**
;;  * The longest prefix of a list whose elements satisfy a predicate.
;;  * @param {procedure} pred - The predicate.
;;  * @param {list} l - The list.
;;  * @returns {list} A new list.
;;  */
(define (take-while pred l)
  (check-procedure "take-while" pred)
  (let loop ((l l) (acc '()))
    (if (and (pair? l) (pred (car l)))
        (loop (cdr l) (cons (car l) acc))
        (reverse acc))))

;; /**
;;  * A list without the elements equal to x: each y for which `(= x y)`.
;;  * @param {*} x - The value to delete.
;;  * @param {list} l - The list.
;;  * @param {procedure} [=] - The equality, `equal?` by default.
;;  * @returns {list} The rest, in order.
;;  */
(define (delete x l . maybe=)
  (let ((same? (if (pair? maybe=) (car maybe=) equal?)))
    (filter (lambda (y) (not (same? x y))) l)))

;; /**
;;  * A list with later duplicates removed, keeping the first of each in order.
;;  * Each comparison is `(= earlier later)`.
;;  * @param {list} l - The list.
;;  * @param {procedure} [=] - The equality, `equal?` by default.
;;  * @returns {list} The distinct elements.
;;  */
(define (delete-duplicates l . maybe=)
  (let ((same? (if (pair? maybe=) (car maybe=) equal?)))
    (let loop ((l l) (kept '()))
      (cond ((not (pair? l)) (reverse kept))
            ((any (lambda (k) (same? k (car l))) kept) (loop (cdr l) kept))
            (else (loop (cdr l) (cons (car l) kept)))))))

;; /**
;;  * The union of sets: the first, with each element of the others not already
;;  * present added.
;;  * @param {procedure} = - The element equality.
;;  * @param {...list} lists - The sets.
;;  * @returns {list} The union.
;;  */
(define (lset-union = . lists)
  (check-procedure "lset-union" =)
  (reduce (lambda (l set)
            (cond ((null? l) set)
                  ((null? set) l)
                  ((eq? l set) set)
                  (else (fold (lambda (elt set)
                                (if (any (lambda (x) (= x elt)) set) set (cons elt set)))
                              set l))))
          '()
          lists))

;; /**
;;  * Signals an error unless an argument is a procedure.
;;  * @param {string} who - The procedure checking, for the message.
;;  * @param {*} f - The argument.
;;  * @returns {unspecified}
;;  */
(define (string-check-procedure who f)
  (if (not (procedure? f))
      (error (string-append who ": expected a procedure") f)))

;; /**
;;  * The start and end indices a procedure was given, defaulting to the whole
;;  * string, after checking them.
;;  * @param {string} who - The procedure checking, for the message.
;;  * @param {string} s - The string.
;;  * @param {list} range - The optional arguments: '(), (start) or (start end).
;;  * @returns {pair} (start . end).
;;  */
(define (string-range who s range)
  (if (not (string? s)) (error (string-append who ": expected a string") s))
  (let* ((n (string-length s))
         (start (if (pair? range) (car range) 0))
         (end (if (and (pair? range) (pair? (cdr range))) (cadr range) n)))
    (if (not (and (exact-integer? start) (exact-integer? end) (<= 0 start end n)))
        (error (string-append who ": index out of range") start end))
    (cons start end)))

;; /**
;;  * Whether a predicate holds for every character of a range: #f at the first
;;  * failure, else the last result, or #t for an empty range.
;;  * @param {procedure} pred - Takes a character.
;;  * @param {string} s - The string.
;;  * @param {integer} [start] - Where to begin.
;;  * @param {integer} [end] - Where to stop.
;;  * @returns {*} The result.
;;  */
(define (string-every pred s . range)
  (string-check-procedure "string-every" pred)
  (let* ((r (string-range "string-every" s range)) (end (cdr r)))
    (let loop ((i (car r)) (last #t))
      (if (>= i end)
          last
          (let ((v (pred (string-ref s i))))
            (and v (loop (+ i 1) v)))))))

;; /**
;;  * The ranges of two strings a procedure was given, from its optional
;;  * arguments start1 end1 start2 end2.
;;  * @param {string} who - The procedure, for messages.
;;  * @param {string} s1 - The first string.
;;  * @param {string} s2 - The second.
;;  * @param {list} range - The optional arguments.
;;  * @returns {list} (start1 end1 start2 end2).
;;  */
(define (two-ranges who s1 s2 range)
  (let ((r1 (string-range who s1 (if (pair? range) range '())))
        (r2 (string-range who s2 (if (and (pair? range) (pair? (cdr range))) (cddr range) '()))))
    (list (car r1) (cdr r1) (car r2) (cdr r2))))

;; /**
;;  * Whether s2[start2, end2) occurs in s1 at index i.
;;  * @param {string} s1 - The string searched.
;;  * @param {integer} i - Where in it.
;;  * @param {string} s2 - The string sought.
;;  * @param {integer} start2 - Where its range begins.
;;  * @param {integer} end2 - Where it ends.
;;  * @returns {boolean}
;;  */
(define (occurs-at? s1 i s2 start2 end2)
  (let loop ((k 0))
    (or (= (+ start2 k) end2)
        (and (char=? (string-ref s1 (+ i k)) (string-ref s2 (+ start2 k)))
             (loop (+ k 1))))))

;; /**
;;  * The index in s1 at which a range of s2 last occurs within a range of s1.
;;  * @param {string} s1 - The string searched.
;;  * @param {string} s2 - The string sought.
;;  * @param {...integer} range - start1 end1 start2 end2, all optional.
;;  * @returns {integer|boolean} The index, or #f.
;;  */
(define (string-contains-right s1 s2 . range)
  (let* ((r (two-ranges "string-contains-right" s1 s2 range))
         (start1 (car r)) (end1 (cadr r)) (start2 (caddr r)) (end2 (cadddr r)))
    (let loop ((i (- end1 (- end2 start2))))
      (cond ((< i start1) #f)
            ((occurs-at? s1 i s2 start2 end2) i)
            (else (loop (- i 1)))))))

;; /**
;;  * The strings in a list, appended. Built one at a time: that is linear, not
;;  * quadratic, because a JavaScript engine joins strings as a rope and
;;  * flattens it once, when it is read.
;;  * @param {list} strings - The strings.
;;  * @returns {string} The result.
;;  */
(define (string-concatenate strings)
  (let loop ((strings strings) (acc ""))
    (if (null? strings) acc (loop (cdr strings) (string-append acc (car strings))))))

;; /**
;;  * The strings in a list, reversed and appended, followed by the first end
;;  * characters of final-string.
;;  * @param {list} strings - The strings.
;;  * @param {string} [final-string=""] - What follows them.
;;  * @param {integer} [end] - How much of it.
;;  * @returns {string} The result.
;;  */
(define (string-concatenate-reverse strings . options)
  (let* ((final (if (pair? options) (car options) ""))
         (end (if (and (pair? options) (pair? (cdr options))) (cadr options) (string-length final))))
    (string-append (string-concatenate (reverse strings)) (substring final 0 end))))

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

;; bitwise-not bitwise-and bitwise-ior arithmetic-shift bit-set?:
;; SRFI 151's reference implementation, copied in by the harness from the
;; files benchmarks/r7rs/fetch_references.js fetches.
;;@reference srfi-151 srfi-151/bitwise-core.scm 1-34 35-35 55-71 73-76 78-82 85-100 102-118 137-143
;;@reference srfi-151 srfi-151/bitwise-33.scm 1-17 64-65
