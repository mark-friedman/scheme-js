;;; LAZY-STREAMS -- Iterative `(scheme lazy)` `delay-force` stream pipeline
;;; exercising both throughput and O(1) space safety over long streams.

(import (scheme base)
        (scheme lazy)
        (scheme write)
        (scheme time)
        (scheme process-context))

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

(define (run-benchmark n)
  (let* ((naturals (stream-from 1))
         (odds (stream-filter (lambda (x) (not (= (modulo x 3) 0))) naturals))
         (scaled (stream-map (lambda (x) (+ (* x 3) 1)) odds)))
    (stream-take-sum scaled n)))

(unless (member "--no-main" (command-line))
  (let* ((tail (member "--size" (command-line)))
         (n (if (and tail (pair? (cdr tail)))
                (string->number (cadr tail))
                80000))
         (t0 (current-jiffy))
         (ans (run-benchmark n))
         (ms (* 1000.0 (/ (- (current-jiffy) t0) (jiffies-per-second)))))
    (display "BENCH_RESULT lazy-streams ")
    (display ans)
    (display " ")
    (display ms)
    (newline)))
