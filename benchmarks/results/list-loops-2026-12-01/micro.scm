;; micro.scm -- what an element of each rewritten list procedure costs, built
;; ahead of time: `map` over one list and over two, `for-each` over two,
;; `list-copy` and `make-list`, on lists from 3 elements to 100,000, so that
;; a recursion's frames outgrow the stack and move to the heap past ten
;; thousand or so. Each line is nanoseconds an element, the best of five
;; timings of about a fifth of a second each.
(import (scheme base) (scheme write) (scheme time))

;; /**
;;  * The integers from 0 below n.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (numbers-below n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

;; /**
;;  * Prints the best of five timings of an operation on a list, a call of it
;;  * repeated to about three million elements a timing.
;;  * @param {string} name - What is timed.
;;  * @param {procedure} op - Takes the list and the repetition's number.
;;  * @param {integer} n - The list's length.
;;  */
(define (time-it name op n)
  (let* ((lst (numbers-below n))
         (reps (max 1 (quotient 3000000 n))))
    (op lst 0)
    (let best ((tries 0) (fastest #f))
      (if (< tries 5)
          (let ((start (current-jiffy)))
            (let loop ((i 0)) (if (< i reps) (begin (op lst i) (loop (+ i 1)))))
            (let ((ns (/ (* 1e9 (- (current-jiffy) start)) (jiffies-per-second) reps n)))
              (best (+ tries 1) (if (or (not fastest) (< ns fastest)) ns fastest))))
          (begin
            (display name) (display " ") (display n) (display ": ")
            (display (/ (round (* 10 fastest)) 10)) (display " ns an element") (newline))))))

(for-each
  (lambda (n)
    (time-it "map, one list" (lambda (l k) (map (lambda (x) (+ x k)) l)) n)
    (time-it "map, two lists" (lambda (l k) (map (lambda (x y) (+ x y k)) l l)) n)
    (time-it "for-each, two lists" (lambda (l k) (for-each (lambda (x y) (+ x y k)) l l)) n)
    (time-it "list-copy" (lambda (l k) (list-copy l)) n)
    (time-it "make-list" (lambda (l k) (make-list n k)) n))
  '(3 10 1000 10000 100000))
