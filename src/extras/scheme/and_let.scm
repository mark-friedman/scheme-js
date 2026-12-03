;; SRFI 2: and-let* (AND with local bindings)

;; /**
;;  * Sequentially binds and guards a chain of clauses, short-circuiting to #f
;;  * as soon as any clause evaluates to #f. Without a body, returns the value
;;  * of the final claw (or #t when the claw list is empty).
;;  *
;;  * @syntax (and-let* (claw ...) body ...)
;;  * @returns {*} The last body expression's value, the last claw's value, or #f.
;;  */
(define-syntax and-let*
  (syntax-rules ()
    ((and-let* ())
     #t)
    ((and-let* () body1 body2 ...)
     (let () body1 body2 ...))
    ((and-let* ((var expr)))
     (let ((var expr)) var))
    ((and-let* ((expr)))
     expr)
    ((and-let* (var))
     var)
    ((and-let* ((var expr) claw ...) body ...)
     (let ((var expr))
       (if var
           (and-let* (claw ...) body ...)
           #f)))
    ((and-let* ((expr) claw ...) body ...)
     (if expr
         (and-let* (claw ...) body ...)
         #f))
    ((and-let* (var claw ...) body ...)
     (if var
         (and-let* (claw ...) body ...)
         #f))))
