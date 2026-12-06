;;; lips.scm -- what lazy-streams.scm needs that R7RS-small lacks, for
;;; LIPS, whose delay-force does not iterate: R7RS's promises, as its report
;;; defines them.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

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
