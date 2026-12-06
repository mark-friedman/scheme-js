;;; chez-prelude.scm -- Chez Scheme's prelude for the modern programs, the same
;;; for each, in place of upstream's Petite Chez wrapper
;;; (src/Petite-Chez-prelude.scm), which it follows but for what R7RS-small has
;;; and Chez, an R6RS Scheme, has not, as sjscompiler's (glue/sjscompiler/)
;;; does:
;;;
;;; - Its `define-record-type` is R7RS's, a field immutable unless it has a
;;;   modifier; upstream's accepts only a field with both an accessor and a
;;;   modifier.
;;; - R7RS's `error`, which takes a message and no caller's name, as R6RS's
;;;   does; and an `exact-integer?` that takes any object.
;;; - From Chez, its `define-values`, `make-parameter` and `parameterize`, and
;;;   R7RS's string ports.
;;; - R7RS's `floor/` and `truncate/`, and its promises -- `delay-force`, with
;;;   `delay` and `force` -- as R7RS's report defines them: R6RS's `delay` and
;;;   `force` are left out, as a top-level program may not define what it
;;;   imports.

(import
  (only (chezscheme)
    current-time
    get-output-string
    machine-type
    open-output-string
    define-values
    make-parameter
    parameterize
    scheme-version-number
    time-nanosecond
    time-second)
  (except
    (rename (rnrs) (define-record-type r6rs:define-record-type) (error r6rs:error)))
  (rnrs mutable-pairs)
  (rnrs mutable-strings)
  (except (rnrs r5rs) delay force))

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

;; /**
;;  * R7RS's floor/: the quotient rounded toward negative infinity, and the
;;  * remainder with the divisor's sign.
;;  * @param {integer} n - The dividend.
;;  * @param {integer} d - The divisor.
;;  * @returns {values} The quotient and the remainder.
;;  */
(define (floor/ n d)
  (let ((r (modulo n d)))
    (values (quotient (- n r) d) r)))

;; /**
;;  * R7RS's truncate/: the quotient rounded toward zero, and the remainder
;;  * with the dividend's sign.
;;  * @param {integer} n - The dividend.
;;  * @param {integer} d - The divisor.
;;  * @returns {values} The quotient and the remainder.
;;  */
(define (truncate/ n d)
  (values (quotient n d) (remainder n d)))

;; R7RS's promises, as section 7.3 of its report defines them: delay-force
;; makes a promise of a thunk whose result is a promise, which force iterates
;; in constant space. The report's two-argument make-promise is called
;; make-lazy-promise here, since R7RS's own make-promise takes one.
(define-syntax delay-force
  (syntax-rules ()
    ((delay-force expression)
     (make-lazy-promise #f (lambda () expression)))))

(define-syntax delay
  (syntax-rules ()
    ((delay expression)
     (delay-force (make-lazy-promise #t expression)))))

(define make-lazy-promise
  (lambda (done? proc)
    (list (cons done? proc))))

(define (force promise)
  (if (promise-done? promise)
      (promise-value promise)
      (let ((promise* ((promise-value promise))))
        (unless (promise-done? promise)
          (promise-update! promise* promise))
        (force promise))))

(define promise-done?
  (lambda (x) (car (car x))))

(define promise-value
  (lambda (x) (cdr (car x))))

(define promise-update!
  (lambda (new old)
    (set-car! (car old) (promise-done? new))
    (set-cdr! (car old) (promise-value new))
    (set-car! new (car old))))
