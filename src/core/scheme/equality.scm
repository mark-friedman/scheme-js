;; Equality Procedures
;; Structural equality testing
;;
;; R7RS 6.1: equal? compares pairs, vectors, strings and bytevectors by their
;; unfoldings into (possibly infinite) trees, and must terminate even when
;; its arguments are circular. This is the algorithm of Adams and Dybvig,
;; "Efficient Nondestructive Equality Checking for Trees and Graphs" (ICFP
;; 2008). Comparing as trees is the fast way, and does not terminate on a
;; cycle, so it is tried first within a budget of pairs and vectors.
;; Arguments larger than the budget, which are the only ones that can be
;; circular, are compared again with two ways interleaved: a stretch of pairs
;; and vectors compared as trees, then a shorter one compared as graphs --
;; each pair or vector put in a class with those it has been assumed equal to,
;; and two already in one class taken as equal -- then as trees again. A
;; stretch compared as graphs comes round often enough to find a cycle once
;; the comparison has gone round it, and sharing the same way, while most of a
;; large argument is compared at a tree's speed.
;;
;; Both comparisons walk pairs in a loop, keeping the cdrs still to compare on
;; a list of their own, rather than calling themselves for each car: a
;; structure deep through its cars, as deep as it likes, takes no stack.
;; Only a vector's elements are compared by a call, so only vectors nested
;; deep in vectors take stack.

;; /**
;;  * How many pairs and vectors equal? compares as trees before it compares
;;  * with the two ways interleaved.
;;  * @type {integer}
;;  */
(define equal-tree-budget 1000)

;; /**
;;  * How many pairs and vectors a stretch compared as graphs takes, and how
;;  * many a stretch compared as trees. Any lengths terminate: each stretch as
;;  * graphs either puts objects in classes, which it can do only finitely often,
;;  * or finds two assumed equal and goes no further down them. The paper takes
;;  * 40 and 80; here a pair is put in its class through a JavaScript `Map`, so
;;  * a step as graphs costs four or five as trees, and 400 as trees made a
;;  * comparison deep through 5,000 cars 1.8 times as fast as 80 did, and one of
;;  * a tree of 13,700 pairs 1.7 times, where 1,000 gained little more.
;;  * @type {integer}
;;  */
(define equal-graph-stretch 40)
(define equal-tree-stretch 400)

;; /**
;;  * Deep equality check.
;;  * Recursively compares pairs, vectors, strings and bytevectors; uses eqv?
;;  * for other types. Terminates on circular arguments.
;;  *
;;  * @param {*} a - First object.
;;  * @param {*} b - Second object.
;;  * @returns {boolean} #t if objects are structurally equal, #f otherwise.
;;  */
(define (equal? a b)
  (let ((k (equal-walk #f a b equal-tree-budget '())))
    (cond ((not k) #f)
          ((< k 0) (and (equal-walk (%make-hash-store 'eq) a b 0 '()) #t))
          (else #t))))

;; /**
;;  * Whether two objects differ in a way equal? sees without looking inside
;;  * them: as leaves, or as aggregates of different kinds or sizes.
;;  * Strings are compared by characters, since a string that may be changed
;;  * is an object, which eqv? would compare by identity.
;;  *
;;  * @param {*} a - First object.
;;  * @param {*} b - Second object.
;;  * @returns {symbol} same if eqv? or equal leaves, differ if not equal,
;;  *   pair or vector if both are one, of the same length for vectors.
;;  */
(define (equal-compare-shallow a b)
  (cond ((eqv? a b) 'same)
        ((and (pair? a) (pair? b)) 'pair)
        ((and (vector? a) (vector? b))
         (if (= (vector-length a) (vector-length b)) 'vector 'differ))
        ((and (string? a) (string? b))
         (if (string=? a b) 'same 'differ))
        ((and (bytevector? a) (bytevector? b))
         (if (equal-bytevectors? a b) 'same 'differ))
        (else 'differ)))

;; /**
;;  * Whether two bytevectors hold the same bytes.
;;  * @param {bytevector} a - First bytevector.
;;  * @param {bytevector} b - Second bytevector.
;;  * @returns {boolean}
;;  */
(define (equal-bytevectors? a b)
  (let ((len (bytevector-length a)))
    (and (= len (bytevector-length b))
         (let loop ((i 0))
           (or (= i len)
               (and (= (bytevector-u8-ref a i) (bytevector-u8-ref b i))
                    (loop (+ i 1))))))))

;; =============================================================================
;; Classes of objects assumed equal
;; =============================================================================
;;
;; While comparing as graphs, each pair or vector compared is put in a class
;; with those it has been assumed equal to: a union-find forest, its classes
;; found from objects through an eq? store. A class's parent is the class it
;; was merged into, or #f while it is a root; a root's size is what merging
;; uses to put the smaller class under the larger.

(define-record-type equal-class
  (make-equal-class parent size)
  equal-class?
  (parent equal-class-parent set-equal-class-parent!)
  (size equal-class-size set-equal-class-size!))

;; /**
;;  * The root of a class's tree, every class on the way made a child of it.
;;  * @param {equal-class} class - The class.
;;  * @returns {equal-class}
;;  */
(define (equal-class-root class)
  (let ((up (equal-class-parent class)))
    (if up
        (let ((top (equal-class-root up)))
          (set-equal-class-parent! class top)
          top)
        class)))

;; /**
;;  * Merges two roots' classes, the smaller under the larger.
;;  * @param {equal-class} rx - A root.
;;  * @param {equal-class} ry - Another root.
;;  */
(define (equal-class-merge! rx ry)
  (let ((size (+ (equal-class-size rx) (equal-class-size ry))))
    (if (> (equal-class-size rx) (equal-class-size ry))
        (begin (set-equal-class-parent! ry rx) (set-equal-class-size! rx size))
        (begin (set-equal-class-parent! rx ry) (set-equal-class-size! ry size)))))

;; /**
;;  * Whether two objects were already assumed equal, as members of one class;
;;  * from now on they are. Two objects neither of which has a class yet are
;;  * given one between them.
;;  * @param {hash-store} classes - The objects' classes, by eq?.
;;  * @param {*} x - An object.
;;  * @param {*} y - Another.
;;  * @returns {boolean}
;;  */
(define (equal-assumed! classes x y)
  (let ((cx (%hash-store-ref classes x #f))
        (cy (%hash-store-ref classes y #f)))
    (cond ((and cx cy)
           (let ((rx (equal-class-root cx))
                 (ry (equal-class-root cy)))
             (or (eq? rx ry)
                 (begin (equal-class-merge! rx ry) #f))))
          (cx (%hash-store-set! classes y (equal-class-root cx)) #f)
          (cy (%hash-store-set! classes x (equal-class-root cy)) #f)
          (else
           (let ((class (make-equal-class #f 1)))
             (%hash-store-set! classes x class)
             (%hash-store-set! classes y class)
             #f)))))

;; =============================================================================
;; The comparison
;; =============================================================================
;;
;; One count, `k`, says how a pair or vector is compared. Comparing as trees
;; alone, with no classes, it is what is left of the budget, and the
;; comparison gives up, answering -1, when the budget is spent. Interleaved, it
;; is, above zero, what is left of a stretch as trees, counting down; from zero
;; down, how far a stretch as graphs has gone, until it reaches the stretch's
;; end and a stretch as trees begins again.

;; /**
;;  * Compares what is pending on `pending`, two objects at a time, or gives
;;  * `k` if there is nothing: `(equal-resume walk pending k)`, `walk` being
;;  * the loop that compares two objects.
;;  */
(define-syntax equal-resume
  (syntax-rules ()
    ((_ walk pending k)
     (if (null? pending) k (walk (car pending) (car (cdr pending)) k (cdr (cdr pending)))))))

;; /**
;;  * Compares two objects, then each two pending: as trees alone if `classes`
;;  * is #f, else as trees and graphs interleaved, the classes kept there.
;;  * @param {hash-store|boolean} classes - The classes so far, or #f.
;;  * @param {*} a - First object.
;;  * @param {*} b - Second object.
;;  * @param {integer} k - The count.
;;  * @param {list} pending - Objects still to compare, two by two.
;;  * @returns {integer|boolean} The count left, or #f if any two differ; -1
;;  *   comparing as trees alone, if the budget ran out first.
;;  */
(define (equal-walk classes a b k pending)
  (let walk ((a a) (b b) (k k) (pending pending))
    (cond ((eq? a b) (equal-resume walk pending k))
          ((and (pair? a) (pair? b))
           (cond ((and (<= k 0) (not classes)) -1)
                 ((and classes (<= k 0) (> k (- equal-graph-stretch)) (equal-assumed! classes a b))
                  (equal-resume walk pending 0))
                 (else
                  (let ((k (if (= k (- equal-graph-stretch)) (- equal-tree-stretch 1) (- k 1))))
                    (if (eq? (car a) (car b))
                        (walk (cdr a) (cdr b) k pending)
                        (walk (car a) (car b) k (cons (cdr a) (cons (cdr b) pending))))))))
          (else
           (let ((kind (equal-compare-shallow a b)))
             (cond ((eq? kind 'same) (equal-resume walk pending k))
                   ((not (eq? kind 'vector)) #f)
                   ((and (<= k 0) (not classes)) -1)
                   ((and classes (<= k 0) (> k (- equal-graph-stretch)) (equal-assumed! classes a b))
                    (equal-resume walk pending 0))
                   (else
                    (let ((len (vector-length a)))
                      (let elements ((i 0)
                                     (k (if (= k (- equal-graph-stretch)) (- equal-tree-stretch 1) (- k 1))))
                        (cond ((not k) #f)
                              ((and (< k 0) (not classes)) k)
                              ((= i len) (equal-resume walk pending k))
                              (else
                               (elements (+ i 1)
                                         (equal-walk classes (vector-ref a i) (vector-ref b i) k '())))))))))))))
