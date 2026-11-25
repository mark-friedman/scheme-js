;;; benchmarks/r7rs/src/cpstak.scm with a timing loop of its own in place of the
;;; suite's harness, to build alone with `node repl.js --build` and profile.
(import (scheme base) (scheme write) (scheme time))
(define (cpstak x y z)
  (define (tak x y z k)
    (if (not (< y x))
        (k z)
        (tak (- x 1) y z
             (lambda (v1)
               (tak (- y 1) z x
                    (lambda (v2)
                      (tak (- z 1) x y
                           (lambda (v3) (tak v1 v2 v3 k)))))))))
  (tak x y z (lambda (a) a)))
(define (go n) (if (= n 0) 'done (begin (cpstak 18 12 6) (go (- n 1)))))
(go 20)
(let ((t0 (current-jiffy)))
  (go 200)
  (display (/ (- (current-jiffy) t0) 200.0)) (display " ms/iter ") (display (cpstak 18 12 6)) (newline))
