;;; SYMBOLIC-REWRITER -- a symbolic AST simplifier using SRFI 241's match
;;; (literals, guards, ellipses and catamorphisms), quasiquote, `equal?` and
;;; `memv` against literals, SRFI 2's and-let*, SRFI 26's cut, guard and
;;; parameterize, and a macro-generated 64-clause case dispatcher.
;;;
;;; One of the suite's modern programs, written for Scheme-JS
;;; (benchmarks/modern/symbolic_rewriter.scm) in the idioms R7RS and its SRFIs
;;; added, and put in the suite's form here: it reads its size and expected
;;; result as the others do, and run-r7rs-benchmark times and checks it. What
;;; R7RS-small lacks -- match, and-let* and cut -- each Scheme's glue gives
;;; (glue/symbolic-rewriter/).

(import (scheme base) (scheme read) (scheme write) (scheme time))

(define max-rewrite-depth (make-parameter 16))

(define-syntax define-tag-dispatcher
  (syntax-rules ()
    ((_ name (tag val) ...)
     (define (name tag-arg)
       (case tag-arg
         ((tag) val) ...
         (else 0))))))

(define-tag-dispatcher tag-weight
  (t00 1)  (t01 2)  (t02 3)  (t03 4)  (t04 5)  (t05 6)  (t06 7)  (t07 8)
  (t08 9)  (t09 10) (t10 11) (t11 12) (t12 13) (t13 14) (t14 15) (t15 16)
  (t16 17) (t17 18) (t18 19) (t19 20) (t20 21) (t21 22) (t22 23) (t23 24)
  (t24 25) (t25 26) (t26 27) (t27 28) (t28 29) (t29 30) (t30 31) (t31 32)
  (t32 33) (t33 34) (t34 35) (t35 36) (t36 37) (t37 38) (t38 39) (t39 40)
  (t40 41) (t41 42) (t42 43) (t43 44) (t44 45) (t45 46) (t46 47) (t47 48)
  (t48 49) (t49 50) (t50 51) (t51 52) (t52 53) (t53 54) (t54 55) (t55 56)
  (t56 57) (t57 58) (t58 59) (t59 60) (t60 61) (t61 62) (t62 63) (t63 64))

(define tag-table
  '#(t00 t01 t02 t03 t04 t05 t06 t07 t08 t09 t10 t11 t12 t13 t14 t15
     t16 t17 t18 t19 t20 t21 t22 t23 t24 t25 t26 t27 t28 t29 t30 t31
     t32 t33 t34 t35 t36 t37 t38 t39 t40 t41 t42 t43 t44 t45 t46 t47
     t48 t49 t50 t51 t52 t53 t54 t55 t56 t57 t58 t59 t60 t61 t62 t63))

(define (simplify-expr expr depth)
  (when (> depth (max-rewrite-depth))
    (error "depth-exceeded" depth))
  (let ((recur (cut simplify-expr <> (+ depth 1))))
    (match expr
      (,n (guard (number? n)) n)
      (,s (guard (symbol? s)) (if (memv s '(zero nil)) 0 s))
      ((add 0 ,(b)) b)
      ((add ,(a) 0) a)
      ;; The operands' simplified forms are tested in the body: SRFI 241 binds
      ;; a catamorphism's variables only after the clause's guards have passed,
      ;; so a guard cannot see them.
      ((add ,(a) ,(b))
       (cond ((and (number? a) (number? b)) (+ a b))
             ((equal? a 0) b)
             ((equal? b 0) a)
             ((equal? a '(const-one)) `(add 1 ,b))
             (else `(add ,a ,b))))
      ((mul 0 ,_) 0)
      ((mul ,_ 0) 0)
      ((mul 1 ,(b)) b)
      ((mul ,(a) 1) a)
      ((mul ,(a) ,(b))
       (if (and (number? a) (number? b)) (* a b) `(mul ,a ,b)))
      ((seq ,xs ...)
       (let ((simplified (map recur xs)))
         `(seq ,@simplified)))
      (,_ expr))))

(define (score-ast expr)
  (match expr
    (,n (guard (number? n)) n)
    (,s (guard (symbol? s)) (+ 1 (tag-weight s)))
    ((add ,(a) ,(b)) (+ 3 a b))
    ((mul ,(a) ,(b)) (+ 5 a b))
    ((seq ,(xs) ...) (apply + 7 xs))
    (,_ 1)))

(define (build-sample i)
  (let* ((t1 (vector-ref tag-table (modulo i 64)))
         (t2 (vector-ref tag-table (modulo (+ (* i 7) 13) 64)))
         (x (+ 1 (modulo i 9))))
    `(seq (add (mul ,x 1) (add 0 3))
          (mul (add 2 4) (add zero ,t1))
          (add (mul 0 ,t2) ,t2))))

(define (rewrite-all n)
  (parameterize ((max-rewrite-depth 32))
    (let loop ((i 0) (acc 0))
      (if (= i n)
          acc
          (let ((ast (build-sample i)))
            (define val
              (guard (err (#t 1))
                (or (and-let* ((rw (simplify-expr ast 0))
                               ((pair? rw)))
                      (score-ast rw))
                    0)))
            (loop (+ i 1) (modulo (+ acc val) 1000000007)))))))

(define (run-benchmark)
  (let* ((count (read))
         (input1 (read))
         (output (read))
         (s2 (number->string count))
         (s1 (number->string input1))
         (name "symbolic-rewriter"))
    (run-r7rs-benchmark
     (string-append name ":" s1 ":" s2)
     count
     (lambda () (rewrite-all (hide count input1)))
     (lambda (result) (equal? result output)))))
