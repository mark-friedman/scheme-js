;;; chez.scm -- what modular-adt.scm needs that R7RS-small lacks, for
;;; Chez Scheme, which has no SRFI 133.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

;; vector-unfold vector-fold, and what they call:
;; Scheme-JS's, from src/extras/scheme/vector_lib.scm.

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
