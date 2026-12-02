;; forms.scm -- task 175: forms of `map` over one list, as a program's own
;; procedures, so that one run times them all, interpreted (`node repl.js
;; --no-compile forms.scm`) or built ahead of time (`node repl.js --build
;; forms.scm -o forms.mjs`, then `node forms.mjs`). Each line is nanoseconds
;; an element, the best of five timings of TOTAL elements (300,000 unless the
;; environment sets it), on lists of 2, 10 and 100 elements:
;;
;;   old   the recursion `map` was before task 173;
;;   cur   173's loop, its results reversed by a copy of list.scm's `reverse`,
;;         as `map` runs when nothing is compiled;
;;   glob  the loop, reversed by a procedure of its own with no check;
;;   nl    the loop, reversed by a named `let` in its exit;
;;   rev2  the loop, reversed by `reverse` rewritten as its check and `glob`'s
;;         procedure;
;;   inl   the loop, reversed by a second lambda of its `letrec`;
;;   vec   the elements read from `(list->vector lst)` and the results written
;;         to a vector of their own, made a list by `vector->list`;
;;   prim  the loop, reversed by the library's `reverse`: since task 176, a
;;         primitive in JavaScript, where before it was `cur`'s.

(import (scheme base) (scheme write) (scheme time) (scheme process-context))

;; list.scm's reverse, copied so that it runs as the program runs.
(define (my-reverse lst)
  (if (not (list? lst))
      (error "reverse: not a list" lst))
  (let loop ((l lst) (result '()))
    (if (null? l)
        result
        (loop (cdr l) (cons (car l) result)))))

(define (map-old proc lst)
  (letrec ((loop (lambda (l)
                   (if (null? l)
                       '()
                       (cons (proc (car l)) (loop (cdr l)))))))
    (loop lst)))

(define (map-cur proc lst)
  (letrec ((loop (lambda (l results)
                   (if (null? l)
                       (my-reverse results)
                       (loop (cdr l) (cons (proc (car l)) results))))))
    (loop lst '())))

(define (map-inl proc lst)
  (letrec ((loop (lambda (l results)
                   (if (null? l)
                       (rev results '())
                       (loop (cdr l) (cons (proc (car l)) results)))))
           (rev (lambda (r acc)
                  (if (null? r) acc (rev (cdr r) (cons (car r) acc))))))
    (loop lst '())))

(define (reverse-onto r acc)
  (if (null? r) acc (reverse-onto (cdr r) (cons (car r) acc))))

(define (my-reverse2 lst)
  (if (not (list? lst))
      (error "reverse: not a list" lst))
  (reverse-onto lst '()))

(define (map-rev2 proc lst)
  (letrec ((loop (lambda (l results)
                   (if (null? l)
                       (my-reverse2 results)
                       (loop (cdr l) (cons (proc (car l)) results))))))
    (loop lst '())))

(define (map-nl proc lst)
  (letrec ((loop (lambda (l results)
                   (if (null? l)
                       (let rev ((r results) (acc '()))
                         (if (null? r) acc (rev (cdr r) (cons (car r) acc))))
                       (loop (cdr l) (cons (proc (car l)) results))))))
    (loop lst '())))

(define (map-prim proc lst)
  (letrec ((loop (lambda (l results)
                   (if (null? l)
                       (reverse results)
                       (loop (cdr l) (cons (proc (car l)) results))))))
    (loop lst '())))

(define (map-glob proc lst)
  (letrec ((loop (lambda (l results)
                   (if (null? l)
                       (reverse-onto results '())
                       (loop (cdr l) (cons (proc (car l)) results))))))
    (loop lst '())))

(define (map-vec proc lst)
  (let* ((inputs (list->vector lst))
         (n (vector-length inputs))
         (out (make-vector n)))
    (letrec ((loop (lambda (i)
                     (if (< i n)
                         (begin (vector-set! out i (proc (vector-ref inputs i)))
                                (loop (+ i 1)))))))
      (loop 0))
    (vector->list out)))

(define (numbers-below n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

(define (time-it name m n total)
  (let* ((lst (numbers-below n))
         (reps (max 1 (quotient total n)))
         (f (lambda (x) x)))
    (m f lst)
    (let best ((tries 0) (fastest #f))
      (if (< tries 5)
          (let ((start (current-jiffy)))
            (let loop ((i 0)) (if (< i reps) (begin (m f lst) (loop (+ i 1)))))
            (let ((ns (/ (* 1e9 (- (current-jiffy) start)) (jiffies-per-second) reps n)))
              (best (+ tries 1) (if (or (not fastest) (< ns fastest)) ns fastest))))
          (begin (display name) (display " ") (display n) (display ": ")
                 (display (/ (round (* 10 fastest)) 10)) (newline))))))

(define total (let ((t (get-environment-variable "TOTAL"))) (if t (string->number t) 300000)))
(for-each
  (lambda (n)
    (time-it "old " map-old n total)
    (time-it "cur " map-cur n total)
    (time-it "glob" map-glob n total)
    (time-it "prim" map-prim n total)
    (time-it "nl  " map-nl n total)
    (time-it "rev2" map-rev2 n total)
    (time-it "inl " map-inl n total)
    (time-it "vec " map-vec n total))
  '(2 10 100))
