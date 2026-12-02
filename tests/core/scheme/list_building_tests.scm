;; Lists built and walked as long as a program makes them
;;
;; `map`, `for-each`, `list-copy` and `make-list` (src/core/scheme/list.scm)
;; build or walk their lists in loops, so that each element costs the same
;; however long the list, and nothing is kept on the stack for each one; the
;; expander walks a body's forms and a quasiquoted list the same way
;; (src/core/scheme/expander.scm), and `syntax-rules` the input an ellipsis
;; matches (src/core/scheme/syntax_rules.scm). These check that each gives what
;; it gave as a recursion: the procedure applied to the elements in order,
;; first to last; a list `map` returned left as it was when a continuation
;; taken in its procedure returns from it again; several lists taken to the
;; shortest, a circular one included; an improper tail kept or an error where
;; it is reached; and lists far longer than the stack is deep.

;; /**
;;  * A list of the integers from 0 below n.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (numbers-below n)
  (let loop ((i (- n 1)) (acc '()))
    (if (< i 0) acc (loop (- i 1) (cons i acc)))))

;; /**
;;  * A circular list of the given elements.
;;  * @param {...*} items - The elements, at least one.
;;  * @returns {pair}
;;  */
(define (circular . items)
  (let ((lst (list-copy items)))
    (set-cdr! (list-tail lst (- (length lst) 1)) lst)
    lst))

;; /**
;;  * The sum of a list's numbers.
;;  * @param {list} lst - The numbers.
;;  * @returns {number}
;;  */
(define (sum lst)
  (let loop ((l lst) (total 0))
    (if (null? l) total (loop (cdr l) (+ total (car l))))))

(test-group "map over one list"
  (test "each element's result, in order" '(1 4 9) (map (lambda (x) (* x x)) '(1 2 3)))
  (test "the empty list" '() (map (lambda (x) x) '()))
  (test "the procedure applied first to last"
        '(a b c)
        (let ((seen '()))
          (map (lambda (x) (set! seen (cons x seen)) x) '(a b c))
          (reverse seen)))
  (test "a new list" #f (let ((lst (list 1 2))) (eq? lst (map (lambda (x) x) lst))))
  (test "a list of 100,000"
        '(100000 1 100000 5000050000)
        (let ((result (map (lambda (x) (+ x 1)) (numbers-below 100000))))
          (list (length result) (car result) (list-ref result 99999) (sum result))))
  (test "a second return from map leaves the list the first returned as it was"
        '((1 2 3) (1 20 3))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x)
                               (if (= x 2) (call-with-current-continuation (lambda (c) (set! k c) x)) x))
                             '(1 2 3))))
            (set! results (cons result results))
            (if (= (length results) 1) (k 20))
            (reverse results))))
  (test "each of three returns leaves the lists returned before as they were"
        '((1 2 3) (1 20 3) (1 200 3))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x)
                               (if (= x 2) (call-with-current-continuation (lambda (c) (set! k c) x)) x))
                             '(1 2 3))))
            (set! results (cons result results))
            (case (length results)
              ((1) (k 20))
              ((2) (k 200)))
            (reverse results))))
  (test "a continuation taken at the first element"
        '((1 2 3) (10 2 3))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x)
                               (if (= x 1) (call-with-current-continuation (lambda (c) (set! k c) x)) x))
                             '(1 2 3))))
            (set! results (cons result results))
            (if (= (length results) 1) (k 10))
            (reverse results))))
  (test "a continuation taken at the last element"
        '((1 2 3) (1 2 30))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x)
                               (if (= x 3) (call-with-current-continuation (lambda (c) (set! k c) x)) x))
                             '(1 2 3))))
            (set! results (cons result results))
            (if (= (length results) 1) (k 30))
            (reverse results))))
  (test "a list returned and then changed is not what a second return builds on"
        '((changed 2 3) (1 20 3))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x)
                               (if (= x 2) (call-with-current-continuation (lambda (c) (set! k c) x)) x))
                             '(1 2 3))))
            (set! results (cons result results))
            (when (= (length results) 1)
              (set-car! result 'changed)
              (k 20))
            (reverse results))))
  (test-error "a procedure that is not one" "map: expected procedure" (map 5 '(1)))
  (test-error "a list that is not one" "map: expected list" (map (lambda (x) x) 5))
  (test-error "an improper tail, where it is reached" "expected pair" (map (lambda (x) x) '(1 2 . 3))))

(test-group "map over several lists"
  (test "two lists" '(11 22 33) (map + '(1 2 3) '(10 20 30)))
  (test "to the shorter, the first" '((1 . a)) (map cons '(1) '(a b)))
  (test "to the shorter, the second" '((1 . a) (2 . b)) (map cons '(1 2 3) '(a b)))
  (test "a circular second list" '(11 12 13) (map + '(1 2 3) (circular 10)))
  (test "a circular first list" '(11 22) (map + (circular 1 2) '(10 20)))
  (test "the procedure applied first to last"
        '((1 . a) (2 . b))
        (let ((seen '()))
          (map (lambda (x y) (set! seen (cons (cons x y) seen)) x) '(1 2) '(a b))
          (reverse seen)))
  (test "three lists, to the shortest" '(111 222) (map + '(1 2 3) '(10 20) '(100 200 300)))
  (test "four lists, one circular" '(1111 2222) (map + '(1 2) (circular 10 20) '(100 200 300) '(1000 2000)))
  (test "two lists of 100,000"
        '(100000 9999900000)
        (let ((result (map + (numbers-below 100000) (numbers-below 100000))))
          (list (length result) (sum result))))
  (test "a second return leaves the first list as it was"
        '((11 22 33) (11 200 33))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x y)
                               (if (= x 2) (call-with-current-continuation (lambda (c) (set! k c) (+ x y))) (+ x y)))
                             '(1 2 3) '(10 20 30))))
            (set! results (cons result results))
            (if (= (length results) 1) (k 200))
            (reverse results))))
  (test "three lists, a second return leaves the first list as it was"
        '((111 222 333) (111 2000 333))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x y z)
                               (if (= x 2)
                                   (call-with-current-continuation (lambda (c) (set! k c) (+ x y z)))
                                   (+ x y z)))
                             '(1 2 3) '(10 20 30) '(100 200 300))))
            (set! results (cons result results))
            (if (= (length results) 1) (k 2000))
            (reverse results))))
  (test "three lists, a list returned and then changed is not what a second return builds on"
        '((changed 222 333) (111 2000 333))
        (let ((k #f) (results '()))
          (let ((result (map (lambda (x y z)
                               (if (= x 2)
                                   (call-with-current-continuation (lambda (c) (set! k c) (+ x y z)))
                                   (+ x y z)))
                             '(1 2 3) '(10 20 30) '(100 200 300))))
            (set! results (cons result results))
            (when (= (length results) 1)
              (set-car! result 'changed)
              (k 2000))
            (reverse results))))
  (test-error "a second argument that is not a list" "map: expected list" (map + '(1) 5))
  (test-error "an improper tail in the second, where it is reached" "expected pair"
              (map + '(1 2 3) '(1 2 . 3))))

(test-group "for-each"
  (test "one list, first to last"
        '(a b c)
        (let ((seen '()))
          (for-each (lambda (x) (set! seen (cons x seen))) '(a b c))
          (reverse seen)))
  (test "one list of 100,000"
        4999950000
        (let ((total 0))
          (for-each (lambda (x) (set! total (+ total x))) (numbers-below 100000))
          total))
  (test "two lists, first to last, to the shorter"
        '((1 . a) (2 . b))
        (let ((seen '()))
          (for-each (lambda (x y) (set! seen (cons (cons x y) seen))) '(1 2 3) '(a b))
          (reverse seen)))
  (test "a circular second list"
        '(11 12)
        (let ((seen '()))
          (for-each (lambda (x y) (set! seen (cons (+ x y) seen))) '(1 2) (circular 10))
          (reverse seen)))
  (test "three lists"
        '(111 222)
        (let ((seen '()))
          (for-each (lambda (x y z) (set! seen (cons (+ x y z) seen))) '(1 2) '(10 20 30) '(100 200))
          (reverse seen)))
  (test "two lists of 100,000"
        9999900000
        (let ((total 0))
          (for-each (lambda (x y) (set! total (+ total x y))) (numbers-below 100000) (numbers-below 100000))
          total))
  (test-error "a procedure that is not one" "for-each: expected procedure" (for-each 5 '(1)))
  (test-error "a list that is not one" "for-each: expected list" (for-each (lambda (x) x) 5))
  (test-error "an improper tail, where it is reached" "expected pair" (for-each (lambda (x) x) '(1 2 . 3)))
  (test-error "an improper tail in the second, where it is reached" "expected pair"
              (for-each + '(1 2 3) '(1 . 2))))

(test-group "list-copy"
  (test "a list's elements" '(1 2 3) (list-copy '(1 2 3)))
  (test "new pairs"
        '(1 2 3)
        (let* ((lst (list 1 2 3)) (copy (list-copy lst)))
          (set-car! copy 'changed)
          lst))
  (test "an improper list's last tail kept" '(1 2 . 3) (list-copy '(1 2 . 3)))
  (test "the empty list" '() (list-copy '()))
  (test "what is not a pair, as it is" 5 (list-copy 5))
  (test "a list of 100,000" #t (let ((lst (numbers-below 100000))) (equal? lst (list-copy lst)))))

(test-group "make-list"
  (test "unfilled" '(#f #f #f) (make-list 3))
  (test "filled" '(x x) (make-list 2 'x))
  (test "none" '() (make-list 0 'x))
  (test "an integer held inexact" '(x x) (make-list 2.0 'x))
  (test "100,000" '(100000 y) (let ((lst (make-list 100000 'y))) (list (length lst) (list-ref lst 99999))))
  (test-error "not an integer" "make-list: expected integer" (make-list 'a))
  (test-error "negative" "make-list: expected non-negative integer" (make-list -1)))

;; The expander's walks, through `eval`: each form here is built as data, too
;; long to write out.

(test-group "a body's forms, expanded in order"
  (test "20,000 expressions in a body"
        20000
        (eval (cons 'let (cons '((n 0)) (append (map (lambda (i) '(set! n (+ n 1))) (numbers-below 20000)) '(n))))
              (interaction-environment)))
  (test "2,000 definitions, each using the one before"
        1999
        (eval (cons 'let
                    (cons '()
                          (append (map (lambda (i)
                                         (let ((name (string->symbol (string-append "x" (number->string i)))))
                                           (if (= i 0)
                                               (list 'define name 0)
                                               (list 'define name
                                                     (list '+ (string->symbol (string-append "x" (number->string (- i 1)))) 1)))))
                                       (numbers-below 2000))
                                  '(x1999))))
              (interaction-environment)))
  (test "a call of 20,000 operands" 199990000 (eval (cons '+ (numbers-below 20000)) (interaction-environment))))

(test-group "a quasiquoted list"
  (test "spliced, copied" #f (let ((x (list 1 2))) (eq? `(,@x) x)))
  (test "spliced before its tail, copied" #f (let ((x (list 1 2))) (eq? (cdr `(0 ,@x)) x)))
  (test "an unquoted tail" '(a 9) (let ((b '(9))) `(a . ,b)))
  (test "an unquoted tail, shared" #t (let ((b (list 9))) (eq? b (cdr `(a . ,b)))))
  (test "a literal tail" '(1 2 . 3) (let ((x 2)) `(1 ,x . 3)))
  (test "nested" '(a (quasiquote (b (unquote (c 1))))) (let ((x 1)) `(a `(b ,(c ,x)))))
  (test "a vector" '(#(a 1) #(2 3 z)) (let ((x 1) (y '(2 3))) (list `#(a ,x) `#(,@y z))))
  (test "evaluated first to last"
        '((1 2 3 . 4) (1 2 3 4))
        (let ((log '()))
          (let ((note (lambda (x) (set! log (cons x log)) x)))
            (let ((result `(,(note 1) ,@(list (note 2)) ,(note 3) . ,(note 4))))
              (list result (reverse log))))))
  (test-error "spliced as a tail" "unquote-splicing"
              (eval '(let ((b '(1))) (quasiquote (a unquote-splicing b))) (interaction-environment)))
  (let* ((n 20000)
         (template (map (lambda (i)
                          (cond ((= (modulo i 1000) 1) '(unquote x))
                                ((= (modulo i 1000) 2) '(unquote-splicing y))
                                (else i)))
                        (numbers-below n)))
         (expected (let loop ((items (reverse template)) (acc '()))
                     (cond ((null? items) acc)
                           ((equal? (car items) '(unquote x)) (loop (cdr items) (cons 'a acc)))
                           ((equal? (car items) '(unquote-splicing y)) (loop (cdr items) (cons 'b (cons 'c acc))))
                           (else (loop (cdr items) (cons (car items) acc)))))))
    (test "20,000 elements, unquoted and spliced among them"
          #t
          (equal? expected
                  (eval (list 'let '((x 'a) (y '(b c))) (list 'quasiquote template)) (interaction-environment))))
    (test "20,000 elements and an unquoted tail"
          #t
          (equal? (append expected 'z)
                  (eval (list 'let '((x 'a) (y '(b c)) (z 'z))
                              (list 'quasiquote (append template '(unquote z))))
                        (interaction-environment))))
    (test "a vector of 20,000"
          #t
          (equal? (list->vector expected)
                  (eval (list 'let '((x 'a) (y '(b c))) (list 'quasiquote (list->vector template)))
                        (interaction-environment))))))

(test-group "syntax-rules over long input"
  (test "an ellipsis matching 20,000 forms"
        #t
        (equal? (numbers-below 20000)
                (eval (list 'let '()
                            '(define-syntax my-list (syntax-rules () ((_ x ...) (list x ...))))
                            (cons 'my-list (numbers-below 20000)))
                      (interaction-environment))))
  (test "an ellipsis before a last item"
        #t
        (equal? (cons 19999 (numbers-below 19999))
                (eval (list 'let '()
                            '(define-syntax last-first (syntax-rules () ((_ x ... y) (list y x ...))))
                            (cons 'last-first (numbers-below 20000)))
                      (interaction-environment))))
  (test "500 clauses, the last matching"
        499
        (let ((keys (map (lambda (i) (string->symbol (string-append "k" (number->string i)))) (numbers-below 500))))
          (eval (list 'let '()
                      (list 'define-syntax 'pick
                            (cons 'syntax-rules
                                  (cons keys (map (lambda (key i) (list (list '_ key) i)) keys (numbers-below 500)))))
                      '(pick k499))
                (interaction-environment)))))
