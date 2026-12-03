;;; EVENT-LOOP -- High-frequency 0..3-arg JS -> Scheme callbacks,
;;; `Array.prototype.map`, `guard`/`parameterize` inside callbacks, and
;;; `async-lambda` Promise chains.

(import (scheme base)
        (scheme case-lambda)
        (srfi 133)
        (scheme-js interop)
        (scheme-js promise))

(define event-weight (make-parameter 3))

(define (on-tick) 1)

(define on-move
  (case-lambda
    ((x) (modulo (* x 2) 997))
    ((x dy . rest) (modulo (+ (* x 2) dy) 997))))

(define (on-score id pos bonus)
  (parameterize ((event-weight 5))
    (guard (e (#t 1))
      (when (= (modulo id 13) 0)
        (error "transient"))
      (modulo (+ (* pos (event-weight)) bonus) 10007))))

(define (step-async x)
  (js-promise-then
   (js-promise-resolve (+ x 1))
   (lambda (a)
     (js-promise-then
      (js-promise-resolve (* a 2))
      (lambda (b) (modulo b 997))))))

(define (sum-async-batch n)
  (let ((rounds (max 10 (quotient n 20))))
    (let loop ((i 0) (ps '()))
      (if (= i rounds)
          (js-promise-then
           (js-promise-all (reverse ps))
           (lambda (vals)
             (vector-fold (lambda (acc v) (modulo (+ acc v) 1000000007))
                          0
                          vals)))
          (loop (+ i 1) (cons (step-async i) ps))))))

(define (run-host-benchmark driver events)
  (let ((sync-acc (driver.dispatchCallbacks events on-tick on-move on-score)))
    (js-promise-then
     (sum-async-batch events)
     (lambda (async-sum)
       (modulo (+ sync-acc async-sum) 1000000007)))))
