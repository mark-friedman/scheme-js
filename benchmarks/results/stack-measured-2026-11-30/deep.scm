;; A recursion that is not a tail call, 100,000 deep, as in
;; tests/functional/small_stack_tests.js: built ahead of time with
;; `node repl.js --build deep.scm -o deep.js` and run by `workers.mjs run`, which
;; takes a line beginning "Elapsed time" for a run that finished.
(import (scheme base) (scheme write))
(define (count-up n) (if (= n 0) '() (cons n (count-up (- n 1)))))
(display "Elapsed time: ")
(write (length (count-up 100000)))
(newline)
