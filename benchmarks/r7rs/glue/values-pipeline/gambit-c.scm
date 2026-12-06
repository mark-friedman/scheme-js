;;; gambit-c.scm -- what values-pipeline.scm needs that R7RS-small lacks, for
;;; Gambit compiled to C, whose define-values is only at top level, and whose
;;; compiler has no let-values or let*-values.
;;;
;;; Written for the program: each Scheme's own libraries where it has them,
;;; else Scheme-JS's portable Scheme, else code written here, each piece
;;; saying which. The harness inserts it after the program's import
;;; declaration.

;; define-values, let-values and let*-values:
;; Gambit has define-values only at top level.

;; R7RS's define-values, for a proper list of variables, as section 7.3 of
;; R7RS's report defines it: the first variable holds the list of the values
;; while each of the others takes the next, and then its own. The report's
;; pattern has more after an ellipsis, which Gambit's syntax-rules refuses, so
;; here a second macro walks the variables; and it introduces no name, since
;; Gambit's does not rename a definition a macro introduces.
(define-syntax define-values
  (syntax-rules ()
    ((define-values (var) expr)
     (define var expr))
    ((define-values (var0 var1 ...) expr)
     (begin
       (define var0 (call-with-values (lambda () expr) list))
       (define-values-rest var0 (var1 ...))))))

(define-syntax define-values-rest
  (syntax-rules ()
    ((define-values-rest var0 (varn))
     (define varn
       (let ((v (cadr var0)))
         (set! var0 (car var0))
         v)))
    ((define-values-rest var0 (var1 var2 ...))
     (begin
       (define var1
         (let ((v (cadr var0)))
           (set-cdr! var0 (cddr var0))
           v))
       (define-values-rest var0 (var2 ...))))))

;; Gambit's compiler, unlike its interpreter, has no let-values or
;; let*-values: it compiles either as a call to an unbound variable. Both are
;; given here by its receive; let-values only with one binding, where it and
;; let*-values agree.
(define-syntax let-values
  (syntax-rules ()
    ((_ ((formals expression)) body ...) (receive formals expression body ...))))
(define-syntax let*-values
  (syntax-rules ()
    ((_ () body ...) (let () body ...))
    ((_ ((formals expression) binding ...) body ...)
     (receive formals expression (let*-values (binding ...) body ...)))))
