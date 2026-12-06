;;; main.scm -- what modular-adt.scm needs that R7RS-small lacks, for
;;; main's interpreter, which has no SRFI 133, and whose case-lambda takes no
;;; clause with a rest argument, as Scheme-JS's SRFI 133 has.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

;; vector-unfold vector-fold, in the forms the program calls:
;; written for this glue.

;; /**
;;  * SRFI 133's vector-unfold, with no seeds: a vector of a length whose
;;  * elements a procedure gives from their indices.
;;  * @param {procedure} f - Takes an index; answers that element.
;;  * @param {integer} len - The length.
;;  * @returns {vector}
;;  */
(define (vector-unfold f len)
  (let ((result (make-vector len)))
    (let loop ((i 0))
      (if (< i len)
          (begin
            (vector-set! result i (f i))
            (loop (+ i 1)))
          result))))

;; /**
;;  * SRFI 133's vector-fold, over one vector: the state passed through a
;;  * procedure with each element in turn, left to right.
;;  * @param {procedure} kons - Takes the state and an element; answers the next state.
;;  * @param {*} knil - The first state.
;;  * @param {vector} vec - The vector.
;;  * @returns {*} The last state.
;;  */
(define (vector-fold kons knil vec)
  (let ((len (vector-length vec)))
    (let loop ((i 0) (state knil))
      (if (= i len)
          state
          (loop (+ i 1) (kons state (vector-ref vec i)))))))
