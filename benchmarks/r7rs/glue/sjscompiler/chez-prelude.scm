;;; chez-prelude.scm -- Chez Scheme's prelude for sjscompiler.scm, in place of
;;; upstream's Petite Chez wrapper (src/Petite-Chez-prelude.scm), which it
;;; follows but for what the program needs that upstream's programs do not.
;;;
;;; - Its `define-record-type` takes a field with no modifier. Upstream's turns
;;;   every field into a mutable one and accepts only a field with both an
;;;   accessor and a modifier; the compiler's records mostly have none.
;;; - Its import of R6RS leaves out the five procedures SRFI 1 names the
;;;   program's glue defines (chez.scm): R6RS has `cons*`, `filter` and `find`
;;;   as well, a `fold-right` that takes only lists of one length, and a
;;;   `remove` that removes an element rather than what a predicate picks, and
;;;   a top-level program may not define what it imports.
;;;   It keeps R6RS's bitwise operations, which upstream leaves out, since the
;;;   program's are Chez's own, and takes R7RS's string ports and parameters,
;;;   which R6RS has not, from Chez.
;;; - R7RS's `error`, which takes a message and no caller's name, as R6RS's
;;;   does.
;;; - An `exact-integer?` that takes any object, as R7RS's does: upstream's
;;;   asks `exact?` first, which in R6RS takes only a number.

(import
  (only (chezscheme)
    current-time
    get-output-string
    machine-type
    make-parameter
    open-output-string
    parameterize
    scheme-version-number
    time-nanosecond
    time-second)
  (except
    (rename (rnrs) (define-record-type r6rs:define-record-type) (error r6rs:error))
    cons*
    filter
    find
    fold-right
    remove)
  (rnrs mutable-pairs)
  (rnrs mutable-strings)
  (rnrs r5rs))

;; R7RS's record definition as R6RS's: each field mutable if it has a
;; modifier, immutable if not, made by a constructor that takes every field
;; in order, as every record of the program's does.
(define-syntax define-record-type
  (syntax-rules ()
    ((define-record-type name (make-name param ...) name? field ...)
     (define-record-type-fields (name make-name name? (param ...)) (field ...) ()))))

(define-syntax define-record-type-fields
  (syntax-rules ()
    ((_ head () (spec ...))
     (define-record-type-made head spec ...))
    ((_ head ((field-name field-ref) more ...) (spec ...))
     (define-record-type-fields head (more ...) (spec ... (immutable field-name field-ref))))
    ((_ head ((field-name field-ref field-set!) more ...) (spec ...))
     (define-record-type-fields head (more ...) (spec ... (mutable field-name field-ref field-set!))))))

(define-syntax define-record-type-made
  (syntax-rules ()
    ((_ (name make-name name? (param ...)) spec ...)
     (r6rs:define-record-type (name make-name name?)
       (protocol
         (lambda (new)
           (lambda (param ...)
             (new param ...))))
       (fields spec ...)))))

(define (exact-integer? z)
  (and (integer? z) (exact? z)))

(define (error message . irritants)
  (apply r6rs:error #f message irritants))

(define read-line
  get-line)

(define (square x)
  (* x x))

(define write-string
  (case-lambda
    ((string)
      (put-string (current-output-port) string))
    ((string port)
      (put-string port string))
    ((string port start)
      (put-string port string start))
    ((string port start end)
      (put-string port string start (fx+ (fx- end start) 1)))))
