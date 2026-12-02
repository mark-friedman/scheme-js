;; Walking a list R7RS requires to be a list
;;
;; `memq`, `memv`, `member`, `assq`, `assv`, `assoc` and `list-set!` check
;; their list as they walk it, not by walking all of it first, so a search that
;; finds its element near the front stops there; `length` and `reverse`, which
;; walk all of it anyway, are tested for the same errors. A tail that
;; is neither a pair nor the empty list is an error where it is reached; a
;; circular list is an error once a walk has passed its first 32 pairs, when
;; the rest is checked at once. A list's first 32 pairs and the rest are walked
;; differently, so the tests go either side of that boundary.

;; /**
;;  * A list of the integers from 0 below n.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (numbers-below n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

;; /**
;;  * A circular list: the integers from 0 below `lead`, then those from `lead`
;;  * below `lead` plus `cycle` over and over.
;;  * @param {integer} lead - How many pairs before the cycle.
;;  * @param {integer} cycle - How many pairs the cycle has, at least one.
;;  * @returns {pair}
;;  */
(define (circular-numbers lead cycle)
  (let* ((lst (numbers-below (+ lead cycle)))
         (last-pair (list-tail lst (+ lead cycle -1))))
    (set-cdr! last-pair (list-tail lst lead))
    lst))

;; /**
;;  * An association list of each integer below n with its square.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (squares-below n)
  (map (lambda (i) (cons i (* i i))) (numbers-below n)))

(test-group "a search stops where it finds its element"
  (test "memq in a list with an improper tail after it" '(a b . c) (memq 'a '(a b . c)))
  (test "memv likewise" '(2 . 3) (memv 2 '(1 2 . 3)))
  (test "member likewise" '("b" . c) (member "b" '("a" "b" . c)))
  (test "assq in an association list whose tail is improper" '(b . 2) (assq 'b '((a . 1) (b . 2) . junk)))
  (test "assq before an element that is not a pair" '(a . 1) (assq 'a '((a . 1) 5)))
  (test "memq in a circular list, within its first 32 pairs" 8 (car (memq 8 (circular-numbers 3 7))))
  (test "assv in a circular list"
        '(3 . 9)
        (let ((alist (squares-below 5)))
          (set-cdr! (list-tail alist 4) alist)
          (assv 3 alist))))

(test-group "a search reaches every element, either side of the first 32"
  (for-each
   (lambda (n)
     (let ((lst (numbers-below n)))
       (test (string-append "memq the last of " (number->string n)) (list (- n 1)) (memq (- n 1) lst))
       (test (string-append "memq none of " (number->string n)) #f (memq -1 lst))
       (test (string-append "assq the last of " (number->string n))
             (cons (- n 1) (* (- n 1) (- n 1)))
             (assq (- n 1) (squares-below n)))
       (test (string-append "assoc none of " (number->string n)) #f (assoc -1 (squares-below n)))))
   '(1 31 32 33 34 100))
  (test "memq the empty list" #f (memq 'a '()))
  (test "assq the empty list" #f (assq 'a '())))

(test-group "a comparison is made once for each element"
  (let ((calls 0))
    (test "member with no match" #f
          (member 'x (numbers-below 40) (lambda (a b) (set! calls (+ calls 1)) #f)))
    (test "member compared each of 40 once" 40 calls))
  (let ((calls 0))
    (test "assoc finds the 34th" '(33 . 1089)
          (assoc 33 (squares-below 40) (lambda (a b) (set! calls (+ calls 1)) (= a b))))
    (test "assoc compared the 34 before and at it once each" 34 calls)))

(test-group "a list that is not one is an error where it is found"
  (test-error "memq, an improper tail reached" "memq: expected list" (memq 'z '(a b . c)))
  (test-error "memv, an improper tail past 32" "memv: expected list"
              (memv -1 (append (numbers-below 40) 'end)))
  (test-error "member, a non-list" "member: expected list" (member 'a 42))
  (test-error "assq, an element that is not a pair" "assq: expected pair in alist" (assq 'b '((a . 1) 5 (b . 2))))
  (test-error "assv, an improper tail" "assv: expected list" (assv 9 '((1 . 1) . junk)))
  (test-error "assoc, a non-list" "assoc: expected list" (assoc 'a "abc")))

(test-group "a circular list is an error, not a search for ever"
  (test-error "memq, a cycle of one" "memq: expected list" (memq -1 (circular-numbers 0 1)))
  (test-error "memv, a cycle within the first 32" "memv: expected list" (memv -1 (circular-numbers 3 7)))
  (test-error "member, a cycle past the first 32" "member: expected list" (member -1 (circular-numbers 50 10)))
  (test-error "member, a cycle longer than 32" "member: expected list" (member -1 (circular-numbers 5 100)))
  (test-error "memq, an element past the first 32 pairs of a circular list" "memq: expected list"
              (memq 40 (circular-numbers 30 20)))
  (test-error "assq, a circular association list" "assq: expected list"
              (let ((alist (squares-below 40)))
                (set-cdr! (list-tail alist 39) alist)
                (assq -1 alist))))

(test-group "length and reverse"
  (for-each
   (lambda (n)
     (test (string-append "length of " (number->string n)) n (length (numbers-below n)))
     (test (string-append "reverse of " (number->string n))
           (if (= n 0) '() (cons (- n 1) (reverse (numbers-below (- n 1)))))
           (reverse (numbers-below n))))
   '(0 1 31 32 33 100))
  (test-error "length, a non-list" "length: expected list" (length 5))
  (test-error "length, an improper list" "length: expected list" (length '(1 2 . 3)))
  (test-error "length, an improper list past 32" "length: expected list" (length (append (numbers-below 40) 'end)))
  (test-error "length, a short cycle" "length: expected list" (length (circular-numbers 2 3)))
  (test-error "length, a long cycle" "length: expected list" (length (circular-numbers 40 40)))
  (test-error "reverse, an improper list" "reverse: expected list" (reverse '(1 . 2)))
  (test-error "reverse, a cycle" "reverse: expected list" (reverse (circular-numbers 10 30)))
  (test-error "reverse, a non-list" "reverse: expected list" (reverse 5))
  (test "reverse of the empty list" '() (reverse '()))
  (test "reverse, a new list, not its argument" #f
        (let ((one (list 1))) (eq? one (reverse one))))
  (test "reverse of 100,000, first and last" '(99999 0 100000)
        (let ((reversed (reverse (numbers-below 100000))))
          (list (car reversed) (list-ref reversed 99999) (length reversed)))))

(test-group "list-set!"
  (test "the 34th of 40" 'x (let ((lst (numbers-below 40))) (list-set! lst 33 'x) (list-ref lst 33)))
  (test "the first of an improper list" '(x 2 . 3) (let ((lst (cons 1 (cons 2 3)))) (list-set! lst 0 'x) lst))
  (test-error "past the end" "list-set!: index out of range" (list-set! (list 1 2 3) 3 'x))
  (test-error "a negative index" "list-set!: index out of range" (list-set! (list 1 2 3) -1 'x))
  (test-error "past an improper tail" "list-set!: expected list" (list-set! (cons 1 2) 1 'x))
  (test-error "a non-integer index" "list-set!: expected integer index" (list-set! (list 1 2) 'a 'x)))
