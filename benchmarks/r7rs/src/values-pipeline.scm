;;; VALUES-PIPELINE -- Multiple return values (`let-values`, `define-values`,
;;; `call-with-values`), internal `define`, and `letrec*`.
;;;
;;; One of the suite's modern programs, written for Scheme-JS
;;; (benchmarks/modern/values_pipeline.scm) in the idioms R7RS added, and put in
;;; the suite's form here: it reads its size and expected result as the others
;;; do, and run-r7rs-benchmark times and checks it.

(import (scheme base) (scheme read) (scheme write) (scheme time))

(define (stage-split x seed)
  (let*-values (((q1 r1) (floor/ (+ x seed 13) 17))
                ((q2 r2) (truncate/ (+ (* q1 3) r1 7) 11)))
    (values (+ q1 q2) (modulo (+ r1 (* r2 5)) 997) (max q2 r1))))

(define (stage-stats lo hi total v)
  (values (min lo v) (max hi v) (modulo (+ total v) 1000000007)))

(define (pipeline n)
  (define-values (init-lo init-hi init-sum) (values 1000000 -1000000 0))
  (letrec* ((step-mask 131071)
            (mix (lambda (a b c) (modulo (+ (* a 7) (* b 13) c) step-mask))))
    (define (loop i lo hi sum acc)
      (if (= i n)
          (modulo (+ (- hi lo) sum acc) 1000000007)
          (let-values (((a b c) (stage-split i acc)))
            (let-values (((lo2 hi2 sum2) (stage-stats lo hi sum (mix a b c))))
              (loop (+ i 1) lo2 hi2 sum2 (modulo (+ acc a b c) step-mask))))))
    (loop 0 init-lo init-hi init-sum 1)))

(define (run-benchmark)
  (let* ((count (read))
         (input1 (read))
         (output (read))
         (s2 (number->string count))
         (s1 (number->string input1))
         (name "values-pipeline"))
    (run-r7rs-benchmark
     (string-append name ":" s1 ":" s2)
     count
     (lambda () (pipeline (hide count input1)))
     (lambda (result) (equal? result output)))))
