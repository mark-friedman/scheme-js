;; SRFI 133: Vector Library (R7RS-compatible)

;; ===========================================================================
;; Argument Validation & Internal Helpers
;; ===========================================================================

;; /**
;;  * Signals an error unless `f` is a procedure.
;;  * @param {string} who - Calling procedure name.
;;  * @param {*} f - Candidate procedure.
;;  */
(define (check-procedure who f)
  (unless (procedure? f)
    (error (string-append who ": expected a procedure") f)))

;; /**
;;  * Signals an error unless `v` is a vector.
;;  * @param {string} who - Calling procedure name.
;;  * @param {*} v - Candidate vector.
;;  */
(define (check-vector who v)
  (unless (vector? v)
    (error (string-append who ": expected a vector") v)))

;; /**
;;  * Signals an error unless `k` is a non-negative exact integer.
;;  * @param {string} who - Calling procedure name.
;;  * @param {*} k - Candidate count.
;;  */
(define (check-count who k)
  (unless (and (exact-integer? k) (>= k 0))
    (error (string-append who ": expected a non-negative exact integer") k)))

;; /**
;;  * Validates a single element index `i` in `0 <= i < (vector-length vec)`.
;;  * @param {string} who - Calling procedure name.
;;  * @param {vector} vec - Target vector.
;;  * @param {*} i - Index.
;;  */
(define (check-index who vec i)
  (let ((len (vector-length vec)))
    (unless (and (exact-integer? i) (>= i 0) (< i len))
      (error (string-append who ": index out of range") i vec))))

;; /**
;;  * Validates an optional slice `[start, end)` against `vec` and returns `(values s e)`.
;;  * @param {string} who - Calling procedure name.
;;  * @param {vector} vec - Target vector.
;;  * @param {number|boolean} start - Start index or #f for 0.
;;  * @param {number|boolean} end - End index or #f for `(vector-length vec)`.
;;  * @returns {values} Two exact integers `start` and `end`.
;;  */
(define (check-range who vec start end)
  (check-vector who vec)
  (let* ((len (vector-length vec))
         (s (if start start 0))
         (e (if end end len)))
    (unless (and (exact-integer? s) (>= s 0) (<= s len))
      (error (string-append who ": start index out of range") s vec))
    (unless (and (exact-integer? e) (>= e s) (<= e len))
      (error (string-append who ": end index out of range") e vec))
    (values s e)))

;; /**
;;  * Validates every vector in `vecs` and returns the minimum length among all of them.
;;  * @param {string} who - Calling procedure name.
;;  * @param {vector} first - First vector.
;;  * @param {list} rest - Additional vectors.
;;  * @returns {integer} Minimum vector length.
;;  */
(define (min-vector-length who first rest)
  (check-vector who first)
  (let loop ((min-len (vector-length first)) (vs rest))
    (if (null? vs)
        min-len
        (let ((v (car vs)))
          (check-vector who v)
          (loop (min min-len (vector-length v)) (cdr vs))))))

;; ===========================================================================
;; Constructors & Unfolding
;; ===========================================================================

;; /**
;;  * Populates `vec[start..end)` from left to right using `f` and optional `seeds`.
;;  * @param {procedure} f - Generator `(f index seed ...)` returning element and next seeds.
;;  * @param {vector} vec - Destination vector mutated in place.
;;  * @param {integer} start - Inclusive start index.
;;  * @param {integer} end - Exclusive end index.
;;  * @param {...*} seeds - Zero or more initial state seeds.
;;  */
(define vector-unfold!
  (case-lambda
    ((f vec start end)
     (check-procedure "vector-unfold!" f)
     (let-values (((s e) (check-range "vector-unfold!" vec start end)))
       (let loop ((i s))
         (when (< i e)
           (vector-set! vec i (f i))
           (loop (+ i 1))))))
    ((f vec start end seed)
     (check-procedure "vector-unfold!" f)
     (let-values (((s e) (check-range "vector-unfold!" vec start end)))
       (let loop ((i s) (seed seed))
         (when (< i e)
           (let-values (((elt next-seed) (f i seed)))
             (vector-set! vec i elt)
             (loop (+ i 1) next-seed))))))
    ((f vec start end . seeds)
     (check-procedure "vector-unfold!" f)
     (let-values (((s e) (check-range "vector-unfold!" vec start end)))
       (let loop ((i s) (seeds seeds))
         (when (< i e)
           (call-with-values (lambda () (apply f i seeds))
             (lambda (elt . next-seeds)
               (vector-set! vec i elt)
               (loop (+ i 1) next-seeds)))))))))

;; /**
;;  * Populates `vec[start..end)` from right to left using `f` and optional `seeds`.
;;  * @param {procedure} f - Generator `(f index seed ...)` returning element and next seeds.
;;  * @param {vector} vec - Destination vector mutated in place.
;;  * @param {integer} start - Inclusive start index.
;;  * @param {integer} end - Exclusive end index.
;;  * @param {...*} seeds - Zero or more initial state seeds.
;;  */
(define vector-unfold-right!
  (case-lambda
    ((f vec start end)
     (check-procedure "vector-unfold-right!" f)
     (let-values (((s e) (check-range "vector-unfold-right!" vec start end)))
       (let loop ((i (- e 1)))
         (when (>= i s)
           (vector-set! vec i (f i))
           (loop (- i 1))))))
    ((f vec start end seed)
     (check-procedure "vector-unfold-right!" f)
     (let-values (((s e) (check-range "vector-unfold-right!" vec start end)))
       (let loop ((i (- e 1)) (seed seed))
         (when (>= i s)
           (let-values (((elt next-seed) (f i seed)))
             (vector-set! vec i elt)
             (loop (- i 1) next-seed))))))
    ((f vec start end . seeds)
     (check-procedure "vector-unfold-right!" f)
     (let-values (((s e) (check-range "vector-unfold-right!" vec start end)))
       (let loop ((i (- e 1)) (seeds seeds))
         (when (>= i s)
           (call-with-values (lambda () (apply f i seeds))
             (lambda (elt . next-seeds)
               (vector-set! vec i elt)
               (loop (- i 1) next-seeds)))))))))

;; /**
;;  * Allocates a vector of length `len` populated left-to-right by `(f index seed ...)`.
;;  * @param {procedure} f - Generator function.
;;  * @param {integer} len - Target length.
;;  * @param {...*} seeds - Initial seed values.
;;  * @returns {vector}
;;  */
(define vector-unfold
  (case-lambda
    ((f len)
     (check-procedure "vector-unfold" f)
     (check-count "vector-unfold" len)
     (let ((result (make-vector len)))
       (vector-unfold! f result 0 len)
       result))
    ((f len seed)
     (check-procedure "vector-unfold" f)
     (check-count "vector-unfold" len)
     (let ((result (make-vector len)))
       (vector-unfold! f result 0 len seed)
       result))
    ((f len . seeds)
     (check-procedure "vector-unfold" f)
     (check-count "vector-unfold" len)
     (let ((result (make-vector len)))
       (apply vector-unfold! f result 0 len seeds)
       result))))

;; /**
;;  * Allocates a vector of length `len` populated right-to-left by `(f index seed ...)`.
;;  * @param {procedure} f - Generator function.
;;  * @param {integer} len - Target length.
;;  * @param {...*} seeds - Initial seed values.
;;  * @returns {vector}
;;  */
(define vector-unfold-right
  (case-lambda
    ((f len)
     (check-procedure "vector-unfold-right" f)
     (check-count "vector-unfold-right" len)
     (let ((result (make-vector len)))
       (vector-unfold-right! f result 0 len)
       result))
    ((f len seed)
     (check-procedure "vector-unfold-right" f)
     (check-count "vector-unfold-right" len)
     (let ((result (make-vector len)))
       (vector-unfold-right! f result 0 len seed)
       result))
    ((f len . seeds)
     (check-procedure "vector-unfold-right" f)
     (check-count "vector-unfold-right" len)
     (let ((result (make-vector len)))
       (apply vector-unfold-right! f result 0 len seeds)
       result))))

;; /**
;;  * Returns a reversed fresh copy of `vec[start..end)`.
;;  * @param {vector} vec - Source vector.
;;  * @param {integer} [start=0] - Start index.
;;  * @param {integer} [end=(vector-length vec)] - End index.
;;  * @returns {vector}
;;  */
(define vector-reverse-copy
  (case-lambda
    ((vec)
     (vector-reverse-copy vec 0 #f))
    ((vec start)
     (vector-reverse-copy vec start #f))
    ((vec start end)
     (let-values (((s e) (check-range "vector-reverse-copy" vec start end)))
       (let* ((count (- e s))
              (result (make-vector count)))
         (let loop ((i 0) (src (- e 1)))
           (when (< i count)
             (vector-set! result i (vector-ref vec src))
             (loop (+ i 1) (- src 1))))
         result)))))

;; /**
;;  * Concatenates a proper list of vectors into a single fresh vector.
;;  * @param {list} list-of-vectors - Proper list of vectors.
;;  * @returns {vector}
;;  */
(define (vector-concatenate list-of-vectors)
  (let ((total (let sum ((xs list-of-vectors) (acc 0))
                 (cond ((null? xs) acc)
                       ((pair? xs)
                        (check-vector "vector-concatenate" (car xs))
                        (sum (cdr xs) (+ acc (vector-length (car xs)))))
                       (else
                        (error "vector-concatenate: expected a proper list" list-of-vectors))))))
    (let ((result (make-vector total)))
      (let copy-all ((xs list-of-vectors) (offset 0))
        (if (null? xs)
            result
            (let* ((v (car xs))
                   (len (vector-length v)))
              (vector-copy! result offset v 0 len)
              (copy-all (cdr xs) (+ offset len))))))))

;; /**
;;  * Concatenates slices `vec1[start1..end1) vec2[start2..end2) ...` into one vector.
;;  * @param {...*} args - Triples of `(vector start end)`.
;;  * @returns {vector}
;;  */
(define (vector-append-subvectors . args)
  (let parse ((xs args) (specs '()) (total 0))
    (cond ((null? xs)
           (let ((result (make-vector total)))
             (let copy ((rest (reverse specs)) (offset 0))
               (if (null? rest)
                   result
                   (let* ((spec (car rest))
                          (v (car spec))
                          (s (cadr spec))
                          (e (cddr spec)))
                     (vector-copy! result offset v s e)
                     (copy (cdr rest) (+ offset (- e s))))))))
          ((or (null? (cdr xs)) (null? (cddr xs)))
           (error "vector-append-subvectors: arguments must be (vector start end) triples" args))
          (else
           (let ((v (car xs))
                 (start (cadr xs))
                 (end (caddr xs)))
             (let-values (((s e) (check-range "vector-append-subvectors" v start end)))
               (parse (cdddr xs)
                      (cons (cons v (cons s e)) specs)
                      (+ total (- e s)))))))))

;; ===========================================================================
;; Predicates
;; ===========================================================================

;; /**
;;  * Returns #t if `vec` has length zero.
;;  * @param {vector} vec - Candidate vector.
;;  * @returns {boolean}
;;  */
(define (vector-empty? vec)
  (check-vector "vector-empty?" vec)
  (= (vector-length vec) 0))

;; /**
;;  * Element-wise comparison across zero or more vectors using `elt=`.
;;  * Returns #t if all vectors have identical length and pairwise equal elements.
;;  * @param {procedure} elt= - Binary element equality predicate.
;;  * @param {...vector} vecs - Vectors to compare.
;;  * @returns {boolean}
;;  */
(define (vector= elt= . vecs)
  (check-procedure "vector=" elt=)
  (for-each (lambda (v) (check-vector "vector=" v)) vecs)
  (or (null? vecs)
      (null? (cdr vecs))
      (let* ((first (car vecs))
             (len (vector-length first)))
        (let outer ((prev first) (rest (cdr vecs)))
          (or (null? rest)
              (let ((curr (car rest)))
                (and (= (vector-length curr) len)
                     (let inner ((i 0))
                       (cond ((= i len) (outer curr (cdr rest)))
                             ((elt= (vector-ref prev i) (vector-ref curr i))
                              (inner (+ i 1)))
                             (else #f))))))))))

;; ===========================================================================
;; Iteration
;; ===========================================================================

;; /**
;;  * Left-to-right fold across one or more vectors with state passed FIRST:
;;  * `(kons state elem1 elem2 ...)`. Stops at the shortest vector.
;;  * @param {procedure} kons - Accumulator function.
;;  * @param {*} knil - Initial accumulator state.
;;  * @param {vector} vec1 - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {*} Final accumulated state.
;;  */
(define vector-fold
  (case-lambda
    ((kons knil vec)
     (check-procedure "vector-fold" kons)
     (check-vector "vector-fold" vec)
     (let ((len (vector-length vec)))
       (let loop ((i 0) (state knil))
         (if (= i len)
             state
             (loop (+ i 1) (kons state (vector-ref vec i)))))))
    ((kons knil vec1 vec2)
     (check-procedure "vector-fold" kons)
     (check-vector "vector-fold" vec1)
     (check-vector "vector-fold" vec2)
     (let ((len (min (vector-length vec1) (vector-length vec2))))
       (let loop ((i 0) (state knil))
         (if (= i len)
             state
             (loop (+ i 1) (kons state (vector-ref vec1 i) (vector-ref vec2 i)))))))
    ((kons knil vec . vecs)
     (check-procedure "vector-fold" kons)
     (let ((len (min-vector-length "vector-fold" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i 0) (state knil))
         (if (= i len)
             state
             (loop (+ i 1)
                   (apply kons state (map (lambda (v) (vector-ref v i)) all-vecs)))))))))

;; /**
;;  * Right-to-left fold across one or more vectors with state passed FIRST:
;;  * `(kons state elem1 elem2 ...)`. Uses elements `0..min-len-1`.
;;  * @param {procedure} kons - Accumulator function.
;;  * @param {*} knil - Initial accumulator state.
;;  * @param {vector} vec1 - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {*} Final accumulated state.
;;  */
(define vector-fold-right
  (case-lambda
    ((kons knil vec)
     (check-procedure "vector-fold-right" kons)
     (check-vector "vector-fold-right" vec)
     (let loop ((i (- (vector-length vec) 1)) (state knil))
       (if (< i 0)
           state
           (loop (- i 1) (kons state (vector-ref vec i))))))
    ((kons knil vec1 vec2)
     (check-procedure "vector-fold-right" kons)
     (check-vector "vector-fold-right" vec1)
     (check-vector "vector-fold-right" vec2)
     (let ((len (min (vector-length vec1) (vector-length vec2))))
       (let loop ((i (- len 1)) (state knil))
         (if (< i 0)
             state
             (loop (- i 1) (kons state (vector-ref vec1 i) (vector-ref vec2 i)))))))
    ((kons knil vec . vecs)
     (check-procedure "vector-fold-right" kons)
     (let ((len (min-vector-length "vector-fold-right" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i (- len 1)) (state knil))
         (if (< i 0)
             state
             (loop (- i 1)
                   (apply kons state (map (lambda (v) (vector-ref v i)) all-vecs)))))))))

;; /**
;;  * Maps `f` across `vec` and `vecs`, writing each result back into `vec`.
;;  * Stops at the end of the shortest vector.
;;  * @param {procedure} f - Mapping procedure.
;;  * @param {vector} vec - First vector, mutated in place.
;;  * @param {...vector} vecs - Additional vectors.
;;  */
(define vector-map!
  (case-lambda
    ((f vec)
     (check-procedure "vector-map!" f)
     (check-vector "vector-map!" vec)
     (let ((len (vector-length vec)))
       (let loop ((i 0))
         (when (< i len)
           (vector-set! vec i (f (vector-ref vec i)))
           (loop (+ i 1))))))
    ((f vec1 vec2)
     (check-procedure "vector-map!" f)
     (check-vector "vector-map!" vec1)
     (check-vector "vector-map!" vec2)
     (let ((len (min (vector-length vec1) (vector-length vec2))))
       (let loop ((i 0))
         (when (< i len)
           (vector-set! vec1 i (f (vector-ref vec1 i) (vector-ref vec2 i)))
           (loop (+ i 1))))))
    ((f vec . vecs)
     (check-procedure "vector-map!" f)
     (let ((len (min-vector-length "vector-map!" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i 0))
         (when (< i len)
           (vector-set! vec i (apply f (map (lambda (v) (vector-ref v i)) all-vecs)))
           (loop (+ i 1))))))))

;; /**
;;  * Applies `f` across `vec` and `vecs` from left to right for side effects,
;;  * stopping when the shortest vector runs out.
;;  * @param {procedure} f - Callback procedure.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  */
(define vector-for-each
  (case-lambda
    ((f vec)
     (check-procedure "vector-for-each" f)
     (check-vector "vector-for-each" vec)
     (let ((len (vector-length vec)))
       (let loop ((i 0))
         (when (< i len)
           (f (vector-ref vec i))
           (loop (+ i 1))))))
    ((f vec1 vec2)
     (check-procedure "vector-for-each" f)
     (check-vector "vector-for-each" vec1)
     (check-vector "vector-for-each" vec2)
     (let ((len (min (vector-length vec1) (vector-length vec2))))
       (let loop ((i 0))
         (when (< i len)
           (f (vector-ref vec1 i) (vector-ref vec2 i))
           (loop (+ i 1))))))
    ((f vec . vecs)
     (check-procedure "vector-for-each" f)
     (let ((len (min-vector-length "vector-for-each" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i 0))
         (when (< i len)
           (apply f (map (lambda (v) (vector-ref v i)) all-vecs))
           (loop (+ i 1))))))))

;; /**
;;  * Counts how many index positions satisfy `pred?` up to the shortest vector.
;;  * @param {procedure} pred? - Predicate procedure.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {integer}
;;  */
(define vector-count
  (case-lambda
    ((pred? vec)
     (check-procedure "vector-count" pred?)
     (check-vector "vector-count" vec)
     (let ((len (vector-length vec)))
       (let loop ((i 0) (acc 0))
         (if (= i len)
             acc
             (loop (+ i 1) (if (pred? (vector-ref vec i)) (+ acc 1) acc))))))
    ((pred? vec . vecs)
     (check-procedure "vector-count" pred?)
     (let ((len (min-vector-length "vector-count" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i 0) (acc 0))
         (if (= i len)
             acc
             (loop (+ i 1)
                   (if (apply pred? (map (lambda (v) (vector-ref v i)) all-vecs))
                       (+ acc 1)
                       acc))))))))

;; /**
;;  * Returns a vector whose ith element is `(f prev-state (vector-ref vec i))`,
;;  * starting from `knil` (prefix scan).
;;  * @param {procedure} f - Binary step `(f state element)`.
;;  * @param {*} knil - Initial state.
;;  * @param {vector} vec - Input vector.
;;  * @returns {vector}
;;  */
(define (vector-cumulate f knil vec)
  (check-procedure "vector-cumulate" f)
  (check-vector "vector-cumulate" vec)
  (let* ((len (vector-length vec))
         (result (make-vector len)))
    (let loop ((i 0) (state knil))
      (if (= i len)
          result
          (let ((next (f state (vector-ref vec i))))
            (vector-set! result i next)
            (loop (+ i 1) next))))))

;; ===========================================================================
;; Searching & Partitioning
;; ===========================================================================

;; /**
;;  * Returns the lowest index where `(pred? elem ...)` is true, or #f.
;;  * @param {procedure} pred? - Predicate.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {integer|boolean}
;;  */
(define vector-index
  (case-lambda
    ((pred? vec)
     (check-procedure "vector-index" pred?)
     (check-vector "vector-index" vec)
     (let ((len (vector-length vec)))
       (let loop ((i 0))
         (cond ((= i len) #f)
               ((pred? (vector-ref vec i)) i)
               (else (loop (+ i 1)))))))
    ((pred? vec . vecs)
     (check-procedure "vector-index" pred?)
     (let ((len (min-vector-length "vector-index" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i 0))
         (cond ((= i len) #f)
               ((apply pred? (map (lambda (v) (vector-ref v i)) all-vecs)) i)
               (else (loop (+ i 1)))))))))

;; /**
;;  * Returns the highest index (< min-len) where `(pred? elem ...)` is true, or #f.
;;  * @param {procedure} pred? - Predicate.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {integer|boolean}
;;  */
(define vector-index-right
  (case-lambda
    ((pred? vec)
     (check-procedure "vector-index-right" pred?)
     (check-vector "vector-index-right" vec)
     (let loop ((i (- (vector-length vec) 1)))
       (cond ((< i 0) #f)
             ((pred? (vector-ref vec i)) i)
             (else (loop (- i 1))))))
    ((pred? vec . vecs)
     (check-procedure "vector-index-right" pred?)
     (let ((len (min-vector-length "vector-index-right" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i (- len 1)))
         (cond ((< i 0) #f)
               ((apply pred? (map (lambda (v) (vector-ref v i)) all-vecs)) i)
               (else (loop (- i 1)))))))))

;; /**
;;  * Returns the lowest index where `(pred? elem ...)` returns #f, or #f if all match.
;;  * @param {procedure} pred? - Predicate.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {integer|boolean}
;;  */
(define vector-skip
  (case-lambda
    ((pred? vec)
     (check-procedure "vector-skip" pred?)
     (check-vector "vector-skip" vec)
     (let ((len (vector-length vec)))
       (let loop ((i 0))
         (cond ((= i len) #f)
               ((not (pred? (vector-ref vec i))) i)
               (else (loop (+ i 1)))))))
    ((pred? vec . vecs)
     (check-procedure "vector-skip" pred?)
     (let ((len (min-vector-length "vector-skip" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i 0))
         (cond ((= i len) #f)
               ((not (apply pred? (map (lambda (v) (vector-ref v i)) all-vecs))) i)
               (else (loop (+ i 1)))))))))

;; /**
;;  * Returns the highest index (< min-len) where `(pred? elem ...)` returns #f, or #f.
;;  * @param {procedure} pred? - Predicate.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {integer|boolean}
;;  */
(define vector-skip-right
  (case-lambda
    ((pred? vec)
     (check-procedure "vector-skip-right" pred?)
     (check-vector "vector-skip-right" vec)
     (let loop ((i (- (vector-length vec) 1)))
       (cond ((< i 0) #f)
             ((not (pred? (vector-ref vec i))) i)
             (else (loop (- i 1))))))
    ((pred? vec . vecs)
     (check-procedure "vector-skip-right" pred?)
     (let ((len (min-vector-length "vector-skip-right" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i (- len 1)))
         (cond ((< i 0) #f)
               ((not (apply pred? (map (lambda (v) (vector-ref v i)) all-vecs))) i)
               (else (loop (- i 1)))))))))

;; /**
;;  * Returns the first true value produced by `(pred? elem ...)`, or #f.
;;  * @param {procedure} pred? - Predicate.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {*}
;;  */
(define vector-any
  (case-lambda
    ((pred? vec)
     (check-procedure "vector-any" pred?)
     (check-vector "vector-any" vec)
     (let ((len (vector-length vec)))
       (let loop ((i 0))
         (cond ((= i len) #f)
               ((pred? (vector-ref vec i)) => values)
               (else (loop (+ i 1)))))))
    ((pred? vec . vecs)
     (check-procedure "vector-any" pred?)
     (let ((len (min-vector-length "vector-any" vec vecs))
           (all-vecs (cons vec vecs)))
       (let loop ((i 0))
         (cond ((= i len) #f)
               ((apply pred? (map (lambda (v) (vector-ref v i)) all-vecs)) => values)
               (else (loop (+ i 1)))))))))

;; /**
;;  * Returns #t if empty, #f as soon as `(pred? elem ...)` is #f, or the final result.
;;  * @param {procedure} pred? - Predicate.
;;  * @param {vector} vec - First vector.
;;  * @param {...vector} vecs - Additional vectors.
;;  * @returns {*}
;;  */
(define vector-every
  (case-lambda
    ((pred? vec)
     (check-procedure "vector-every" pred?)
     (check-vector "vector-every" vec)
     (let ((len (vector-length vec)))
       (if (= len 0)
           #t
           (let ((last (- len 1)))
             (let loop ((i 0))
               (cond ((= i last) (pred? (vector-ref vec i)))
                     ((pred? (vector-ref vec i)) (loop (+ i 1)))
                     (else #f)))))))
    ((pred? vec . vecs)
     (check-procedure "vector-every" pred?)
     (let ((len (min-vector-length "vector-every" vec vecs))
           (all-vecs (cons vec vecs)))
       (if (= len 0)
           #t
           (let ((last (- len 1)))
             (let loop ((i 0))
               (let ((args (map (lambda (v) (vector-ref v i)) all-vecs)))
                 (cond ((= i last) (apply pred? args))
                       ((apply pred? args) (loop (+ i 1)))
                       (else #f))))))))))

;; /**
;;  * Binary search over sorted `vec[start..end)` using three-way comparator `cmp`.
;;  * Calls `(cmp (vector-ref vec mid) value)`: negative = less, zero = equal, positive = greater.
;;  * @param {vector} vec - Sorted vector.
;;  * @param {*} value - Target key.
;;  * @param {procedure} cmp - Comparator `(cmp elem value)`.
;;  * @param {integer} [start=0] - Start index.
;;  * @param {integer} [end=(vector-length vec)] - End index.
;;  * @returns {integer|boolean} Matching index or #f.
;;  */
(define vector-binary-search
  (case-lambda
    ((vec value cmp)
     (vector-binary-search vec value cmp 0 #f))
    ((vec value cmp start)
     (vector-binary-search vec value cmp start #f))
    ((vec value cmp start end)
     (check-procedure "vector-binary-search" cmp)
     (let-values (((s e) (check-range "vector-binary-search" vec start end)))
       (let loop ((lo s) (hi (- e 1)))
         (if (> lo hi)
             #f
             (let* ((mid (quotient (+ lo hi) 2))
                    (c (cmp (vector-ref vec mid) value)))
               (cond ((< c 0) (loop (+ mid 1) hi))
                     ((> c 0) (loop lo (- mid 1)))
                     (else mid)))))))))

;; /**
;;  * Stably partitions `vec` by `pred?`, returning `(values partitioned-vec count)`
;;  * where `count` is the number of elements satisfying `pred?`.
;;  * @param {procedure} pred? - Partition predicate.
;;  * @param {vector} vec - Input vector.
;;  * @returns {values} New vector and boundary count.
;;  */
(define (vector-partition pred? vec)
  (check-procedure "vector-partition" pred?)
  (check-vector "vector-partition" vec)
  (let* ((len (vector-length vec))
         (result (make-vector len)))
    (let loop ((i 0) (left '()) (right '()) (true-count 0))
      (if (< i len)
          (let ((x (vector-ref vec i)))
            (if (pred? x)
                (loop (+ i 1) (cons x left) right (+ true-count 1))
                (loop (+ i 1) left (cons x right) true-count)))
          (begin
            (let write-left ((xs (reverse left)) (idx 0))
              (when (pair? xs)
                (vector-set! result idx (car xs))
                (write-left (cdr xs) (+ idx 1))))
            (let write-right ((xs (reverse right)) (idx true-count))
              (when (pair? xs)
                (vector-set! result idx (car xs))
                (write-right (cdr xs) (+ idx 1))))
            (values result true-count))))))

;; ===========================================================================
;; Mutators
;; ===========================================================================

;; /**
;;  * Swaps elements at indices `i` and `j` of `vec` in place.
;;  * @param {vector} vec - Target vector.
;;  * @param {integer} i - First index.
;;  * @param {integer} j - Second index.
;;  */
(define (vector-swap! vec i j)
  (check-vector "vector-swap!" vec)
  (check-index "vector-swap!" vec i)
  (check-index "vector-swap!" vec j)
  (unless (= i j)
    (let ((tmp (vector-ref vec i)))
      (vector-set! vec i (vector-ref vec j))
      (vector-set! vec j tmp))))

;; /**
;;  * Reverses `vec[start..end)` in place.
;;  * @param {vector} vec - Target vector.
;;  * @param {integer} [start=0] - Start index.
;;  * @param {integer} [end=(vector-length vec)] - End index.
;;  */
(define vector-reverse!
  (case-lambda
    ((vec)
     (vector-reverse! vec 0 #f))
    ((vec start)
     (vector-reverse! vec start #f))
    ((vec start end)
     (let-values (((s e) (check-range "vector-reverse!" vec start end)))
       (let loop ((lo s) (hi (- e 1)))
         (when (< lo hi)
           (let ((tmp (vector-ref vec lo)))
             (vector-set! vec lo (vector-ref vec hi))
             (vector-set! vec hi tmp))
           (loop (+ lo 1) (- hi 1))))))))

;; /**
;;  * Copies `from[start..end)` in reverse order into `to` starting at `at`.
;;  * Safely handles overlapping source and destination regions.
;;  * @param {vector} to - Destination vector.
;;  * @param {integer} at - Destination start index.
;;  * @param {vector} from - Source vector.
;;  * @param {integer} [start=0] - Source start index.
;;  * @param {integer} [end=(vector-length from)] - Source end index.
;;  */
(define vector-reverse-copy!
  (case-lambda
    ((to at from)
     (vector-reverse-copy! to at from 0 #f))
    ((to at from start)
     (vector-reverse-copy! to at from start #f))
    ((to at from start end)
     (check-vector "vector-reverse-copy!" to)
     (let-values (((s e) (check-range "vector-reverse-copy!" from start end)))
       (let* ((count (- e s))
              (to-len (vector-length to)))
         (unless (and (exact-integer? at) (>= at 0) (<= (+ at count) to-len))
           (error "vector-reverse-copy!: destination range out of bounds" at count to))
         ;; Snapshot slice when copying within the same vector and ranges may intersect.
         (let* ((src (if (and (eq? to from) (< at e) (> (+ at count) s))
                         (vector-copy from s e)
                         from))
                (src-start (if (eq? src from) s 0))
                (src-end (+ src-start count)))
           (let loop ((dst at) (i (- src-end 1)))
             (when (>= i src-start)
               (vector-set! to dst (vector-ref src i))
               (loop (+ dst 1) (- i 1))))))))))

;; ===========================================================================
;; Conversions
;; ===========================================================================

;; /**
;;  * Converts `vec[start..end)` into a list in reverse order.
;;  * @param {vector} vec - Source vector.
;;  * @param {integer} [start=0] - Start index.
;;  * @param {integer} [end=(vector-length vec)] - End index.
;;  * @returns {list}
;;  */
(define reverse-vector->list
  (case-lambda
    ((vec)
     (reverse-vector->list vec 0 #f))
    ((vec start)
     (reverse-vector->list vec start #f))
    ((vec start end)
     (let-values (((s e) (check-range "reverse-vector->list" vec start end)))
       (let loop ((i s) (acc '()))
         (if (= i e)
             acc
             (loop (+ i 1) (cons (vector-ref vec i) acc))))))))

;; /**
;;  * Allocates a vector containing the elements of proper list `lis` in reverse order.
;;  * @param {list} lis - Proper list.
;;  * @returns {vector}
;;  */
(define (reverse-list->vector lis)
  (unless (list? lis)
    (error "reverse-list->vector: expected a proper list" lis))
  (let* ((len (length lis))
         (result (make-vector len)))
    (let loop ((xs lis) (i (- len 1)))
      (if (null? xs)
          result
          (begin
            (vector-set! result i (car xs))
            (loop (cdr xs) (- i 1)))))))
