;; equal? on arguments larger than its first budget
;;
;; equal? compares its arguments as trees for their first 1,000 pairs and
;; vectors; past that, which only large or circular arguments reach, it goes on
;; with stretches compared as trees and stretches compared as graphs in turn,
;; so that sharing and cycles are found without the whole of a large argument
;; being compared the slow way. These tests are all past the first budget, and
;; check that the answer is the same as a tree's, that sharing and cycles are
;; found wherever they begin, and that a difference is found wherever it is.

;; /**
;;  * A list of n elements, each the object given: the same object n times.
;;  * @param {integer} n - How many.
;;  * @param {*} x - The element.
;;  * @returns {list}
;;  */
(define (repeated n x)
  (let loop ((n n) (acc '()))
    (if (= n 0) acc (loop (- n 1) (cons x acc)))))

;; /**
;;  * A directed acyclic graph of lists with much sharing: a list of n of the
;;  * same graph of size n - 1. Unfolded into a tree it has n! leaves.
;;  * @param {integer} n - The size.
;;  * @returns {list}
;;  */
(define (shared-tree n)
  (if (= n 0) '() (repeated n (shared-tree (- n 1)))))

;; /**
;;  * A balanced tree with nothing shared, each level's branching its height.
;;  * @param {integer} n - The height.
;;  * @param {*} leaf - What its deepest lists hold.
;;  * @returns {list}
;;  */
(define (unshared-tree n leaf)
  (if (= n 0)
      leaf
      (let loop ((i n) (acc '()))
        (if (= i 0) acc (loop (- i 1) (cons (unshared-tree (- n 1) leaf) acc))))))

;; /**
;;  * A chain of pairs n deep through their cars, the innermost car `bottom`.
;;  * @param {integer} n - The depth.
;;  * @param {*} bottom - The innermost car.
;;  * @returns {pair}
;;  */
(define (car-chain n bottom)
  (let loop ((n n) (acc bottom))
    (if (= n 0) acc (loop (- n 1) (cons acc 'a)))))

;; /**
;;  * A circular list: the elements of `lead`, then those of `cycle` over and
;;  * over.
;;  * @param {list} lead - The elements before the cycle.
;;  * @param {list} cycle - The cycle's elements, at least one.
;;  * @returns {pair}
;;  */
(define (lead-then-cycle lead cycle)
  (let* ((lst (append lead (list-copy cycle)))
         (last-pair (list-tail lst (- (length lst) 1))))
    (set-cdr! last-pair (list-tail lst (length lead)))
    lst))

(test-group "large arguments, as trees would have them"
  (test "a tree with nothing shared" #t (equal? (unshared-tree 7 'x) (unshared-tree 7 'x)))
  (test "a tree with nothing shared, one leaf different" #f
        (equal? (unshared-tree 7 'x)
                (let ((t (unshared-tree 7 'x)))
                  (set-car! (list-tail t 6) (unshared-tree 6 'y))
                  t)))
  (test "a long list of vectors" #t
        (equal? (repeated 3000 (make-vector 3 'v)) (map (lambda (i) (vector 'v 'v 'v)) (repeated 3000 0))))
  (test "a long list of vectors, the last different" #f
        (equal? (append (repeated 3000 (vector 'v)) (list (vector 'v)))
                (append (repeated 3000 (vector 'v)) (list (vector 'w))))))

(test-group "sharing, found past the first budget"
  (test "two graphs of n! leaves as trees" #t (equal? (shared-tree 30) (shared-tree 30)))
  (test "two such graphs, one element of the outermost list different" #f
        (equal? (shared-tree 30) (let ((g (shared-tree 30))) (set-car! (list-tail g 29) (list 'z)) g)))
  (test "one shared, one not, with the same unfolding" #t
        (equal? (repeated 2000 (unshared-tree 3 'x))
                (map (lambda (i) (unshared-tree 3 'x)) (repeated 2000 0))))
  (test "one shared, one not, the last different" #f
        (equal? (repeated 2000 (unshared-tree 3 'x))
                (append (map (lambda (i) (unshared-tree 3 'x)) (repeated 1999 0))
                        (list (unshared-tree 3 'y))))))

(test-group "deep chains through cars"
  (test "5,000 deep" #t (equal? (car-chain 5000 'end) (car-chain 5000 'end)))
  (test "5,000 deep, the bottom different" #f (equal? (car-chain 5000 'end) (car-chain 5000 'other)))
  (test "50,000 deep" #t (equal? (car-chain 50000 '()) (car-chain 50000 '()))))

(test-group "cycles that begin past the first budget"
  (test "a cycle after 5,000 elements" #t
        (equal? (lead-then-cycle (repeated 5000 'a) '(b c)) (lead-then-cycle (repeated 5000 'a) '(b c))))
  (test "a cycle after 5,000 elements, different" #f
        (equal? (lead-then-cycle (repeated 5000 'a) '(b c)) (lead-then-cycle (repeated 5000 'a) '(b d))))
  (test "a cycle of 3,000 elements" #t
        (equal? (lead-then-cycle '() (repeated 3000 'a)) (lead-then-cycle '() (repeated 3000 'a))))
  (test "cycles of 1 and of 3,000 with the same unfolding" #t
        (equal? (lead-then-cycle '() '(a)) (lead-then-cycle '() (repeated 3000 'a))))
  (test "a cycle and a long list with the same start" #f
        (equal? (lead-then-cycle '() '(a)) (repeated 3000 'a)))
  (test "a vector holding itself, inside a long list" #t
        (let ((v (vector 1 #f)) (w (vector 1 #f)))
          (vector-set! v 1 v)
          (vector-set! w 1 w)
          (equal? (append (repeated 2000 'x) (list v)) (append (repeated 2000 'x) (list w))))))
