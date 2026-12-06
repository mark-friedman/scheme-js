;;; LAZY-STREAMS -- Iterative `(scheme lazy)` `delay-force` stream pipeline
;;; exercising both throughput and O(1) space safety over long streams.
;;;
;;; One of the suite's modern programs, written for Scheme-JS
;;; (benchmarks/modern/lazy_streams.scm) in the idioms R7RS added, and put in
;;; the suite's form here: it reads its size and expected result as the others
;;; do, and run-r7rs-benchmark times and checks it.

(import (scheme base) (scheme lazy) (scheme read) (scheme write) (scheme time))

(define (stream-null? s) (null? (force s)))
(define (stream-car s) (car (force s)))
(define (stream-cdr s) (cdr (force s)))

(define (stream-from n)
  (delay (cons n (stream-from (+ n 1)))))

(define (stream-map proc s)
  (delay-force
   (let ((p (force s)))
     (if (null? p)
         (delay '())
         (delay (cons (proc (car p)) (stream-map proc (cdr p))))))))

(define (stream-filter pred? s)
  (delay-force
   (let ((p (force s)))
     (cond ((null? p) (delay '()))
           ((pred? (car p))
            (delay (cons (car p) (stream-filter pred? (cdr p)))))
           (else
            (stream-filter pred? (cdr p)))))))

(define (stream-take-sum s count)
  (let loop ((s s) (k count) (acc 0))
    (if (or (= k 0) (stream-null? s))
        acc
        (loop (stream-cdr s)
              (- k 1)
              (modulo (+ acc (stream-car s)) 1000000007)))))

(define (stream-pipeline n)
  (stream-take-sum
   (stream-map (lambda (x) (+ (* x 3) 1))
               (stream-filter (lambda (x) (not (= (modulo x 3) 0)))
                              (stream-from 1)))
   n))

(define (run-benchmark)
  (let* ((count (read))
         (input1 (read))
         (output (read))
         (s2 (number->string count))
         (s1 (number->string input1))
         (name "lazy-streams"))
    (run-r7rs-benchmark
     (string-append name ":" s1 ":" s2)
     count
     (lambda () (stream-pipeline (hide count input1)))
     (lambda (result) (equal? result output)))))
