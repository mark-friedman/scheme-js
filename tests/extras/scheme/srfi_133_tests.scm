;; SRFI 133: Vector Library (R7RS-compatible)

(import (scheme base)
        (srfi 133))

(test-group "SRFI 133 - constructors"
  (test "make-vector" #(a a a) (make-vector 3 'a))
  (test "vector" #(1 2 3) (vector 1 2 3))

  (test "vector-unfold 0 seeds"
        #(0 1 4 9)
        (vector-unfold (lambda (i) (* i i)) 4))
  (test "vector-unfold 0 seeds length 0"
        #()
        (vector-unfold (lambda (i) i) 0))
  (test "vector-unfold 1 seed"
        #(0 -1 -2 -3 -4)
        (vector-unfold (lambda (i x) (values x (- x 1))) 5 0))
  (test "vector-unfold 2 seeds"
        #((0 1) (1 2) (3 4) (7 8))
        (vector-unfold (lambda (i a b) (values (list a b) (+ a b) (* b 2))) 4 0 1))

  (test "vector-unfold-right 0 seeds"
        #(0 1 4 9)
        (vector-unfold-right (lambda (i) (* i i)) 4))
  (test "vector-unfold-right 1 seed builds right-to-left"
        #(3 2 1 0)
        (vector-unfold-right (lambda (i x) (values x (+ x 1))) 4 0))
  (test "vector-unfold-right 2 seeds"
        #((2 20) (1 10) (0 0))
        (vector-unfold-right (lambda (i a b) (values (list a b) (+ a 1) (+ b 10))) 3 0 0))

  (test "vector-copy full and subrange"
        #(b c)
        (vector-copy #(a b c d) 1 3))
  (test "vector-reverse-copy full"
        #(d c b a)
        (vector-reverse-copy #(a b c d)))
  (test "vector-reverse-copy subrange"
        #(d c b)
        (vector-reverse-copy #(a b c d e) 1 4))
  (test "vector-reverse-copy empty slice"
        #()
        (vector-reverse-copy #(a b c) 2 2))

  (test "vector-append" #(1 2 3 4 5) (vector-append #(1 2) #() #(3 4 5)))
  (test "vector-concatenate" #(1 2 3 4) (vector-concatenate '(#(1 2) #() #(3 4))))
  (test "vector-concatenate empty" #() (vector-concatenate '()))

  (test "vector-append-subvectors"
        #(b c x y z)
        (vector-append-subvectors #(a b c d) 1 3 #(w x y z) 1 4))
  (test "vector-append-subvectors empty"
        #()
        (vector-append-subvectors)))

(test-group "SRFI 133 - predicates and selectors"
  (test "vector? true" #t (vector? #(1)))
  (test "vector? false" #f (vector? '(1)))
  (test "vector-empty? on empty" #t (vector-empty? #()))
  (test "vector-empty? on non-empty" #f (vector-empty? #(1)))

  (test "vector= 0 vectors" #t (vector= eq?))
  (test "vector= 1 vector" #t (vector= eq? #(a b)))
  (test "vector= equal vectors" #t (vector= eqv? #(1 2 3) #(1 2 3) #(1 2 3)))
  (test "vector= unequal elements" #f (vector= eqv? #(1 2 3) #(1 9 3)))
  (test "vector= different lengths" #f (vector= eqv? #(1 2) #(1 2 3)))
  (test "vector= custom comparator"
        #t
        (vector= (lambda (a b) (= (modulo a 2) (modulo b 2)))
                 #(1 2 3)
                 #(7 4 9)))

  (test "vector-length" 3 (vector-length #(10 20 30)))
  (test "vector-ref" 20 (vector-ref #(10 20 30) 1)))

(test-group "SRFI 133 - iteration"
  ;; State is FIRST in kons: (kons state elem1 ...)
  (test "vector-fold single vector state-first"
        '(c b a)
        (vector-fold (lambda (acc x) (cons x acc)) '() #(a b c)))
  (test "vector-fold two vectors of different lengths stops at shortest"
        '((b 2) (a 1))
        (vector-fold (lambda (acc x y) (cons (list x y) acc)) '() #(a b c) #(1 2)))

  (test "vector-fold-right single vector state-first"
        '(a b c)
        (vector-fold-right (lambda (acc x) (cons x acc)) '() #(a b c)))
  (test "vector-fold-right two vectors unequal lengths stops at min length"
        '((a 1) (b 2))
        (vector-fold-right (lambda (acc x y) (cons (list x y) acc)) '() #(a b c d) #(1 2)))

  (test "vector-map 1 and 2 vectors"
        #(5 7 9)
        (vector-map + #(1 2 3 4) #(4 5 6)))
  (test "vector-map! mutates first vector in place"
        #(11 22 33 4)
        (let ((v (vector 1 2 3 4)))
          (vector-map! + v #(10 20 30))
          v))

  (test "vector-for-each order and unequal lengths"
        '((a 1) (b 2))
        (let ((acc '()))
          (vector-for-each (lambda (x y) (set! acc (cons (list x y) acc)))
                           #(a b c)
                           #(1 2))
          (reverse acc)))

  (test "vector-count single vector"
        3
        (vector-count even? #(1 2 3 4 5 6)))
  (test "vector-count multiple vectors"
        2
        (vector-count < #(1 5 3 8) #(4 2 7 1)))

  (test "vector-cumulate prefix sum"
        #(1 3 6 10 15)
        (vector-cumulate + 0 #(1 2 3 4 5)))
  (test "vector-cumulate empty"
        #()
        (vector-cumulate + 0 #())))

(test-group "SRFI 133 - searching"
  (test "vector-index found" 1 (vector-index even? #(1 4 3 6)))
  (test "vector-index not found" #f (vector-index even? #(1 3 5)))
  (test "vector-index multiple vectors" 2 (vector-index < #(5 6 2 9) #(1 2 8 3)))

  (test "vector-index-right found" 3 (vector-index-right even? #(1 4 3 6 5)))
  (test "vector-index-right not found" #f (vector-index-right even? #(1 3 5)))

  (test "vector-skip found" 2 (vector-skip even? #(2 4 5 6)))
  (test "vector-skip all satisfy" #f (vector-skip even? #(2 4 6)))
  (test "vector-skip-right found" 2 (vector-skip-right even? #(2 4 5 6 8)))
  (test "vector-skip-right multiple vectors"
        1
        (vector-skip-right = #(1 2 3 4) #(1 9 3 4)))

  (test "vector-any returns truthy value"
        42
        (vector-any (lambda (x) (and (even? x) (* x 21))) #(1 3 2 4)))
  (test "vector-any empty" #f (vector-any even? #()))
  (test "vector-any none match" #f (vector-any even? #(1 3 5)))

  (test "vector-every empty" #t (vector-every even? #()))
  (test "vector-every returns last value"
        12
        (vector-every (lambda (x) (and (even? x) (+ x 10))) #(4 2)))
  (test "vector-every short-circuits on #f"
        '(#f 2)
        (let ((calls 0))
          (define r (vector-every (lambda (x) (set! calls (+ calls 1)) (even? x)) #(2 3 4 6)))
          (list r calls)))

  (test "vector-binary-search found"
        3
        (vector-binary-search #(10 20 30 40 50) 40 (lambda (a b) (- a b))))
  (test "vector-binary-search missing"
        #f
        (vector-binary-search #(10 20 30 40 50) 25 (lambda (a b) (- a b))))
  (test "vector-binary-search subrange miss"
        #f
        (vector-binary-search #(10 20 30 40 50) 20 (lambda (a b) (- a b)) 2 5))
  (test "vector-binary-search subrange hit"
        2
        (vector-binary-search #(10 20 30 40 50) 30 (lambda (a b) (- a b)) 1 4))
  (test "vector-binary-search empty"
        #f
        (vector-binary-search #() 10 (lambda (a b) (- a b))))

  (test "vector-partition returns vector then count and preserves stability"
        '(#(2 4 6 1 3 5) 3)
        (call-with-values (lambda () (vector-partition even? #(1 2 3 4 5 6))) list))
  (test "vector-partition all false"
        '(#(1 3) 0)
        (call-with-values (lambda () (vector-partition even? #(1 3))) list)))

(test-group "SRFI 133 - mutators and conversions"
  (test "vector-unfold!"
        #(0 10 12 14 9)
        (let ((v (vector 0 1 2 3 9)))
          (vector-unfold! (lambda (i) (+ 10 (* (- i 1) 2))) v 1 4)
          v))
  (test "vector-unfold! with seed"
        #(99 100 101 102 99)
        (let ((v (make-vector 5 99)))
          (vector-unfold! (lambda (i s) (values s (+ s 1))) v 1 4 100)
          v))
  (test "vector-unfold-right! with seed"
        #(99 102 101 100 99)
        (let ((v (make-vector 5 99)))
          (vector-unfold-right! (lambda (i s) (values s (+ s 1))) v 1 4 100)
          v))

  (test "vector-swap!"
        #(1 4 3 2)
        (let ((v (vector 1 2 3 4)))
          (vector-swap! v 1 3)
          v))
  (test "vector-reverse! full"
        #(4 3 2 1)
        (let ((v (vector 1 2 3 4)))
          (vector-reverse! v)
          v))
  (test "vector-reverse! subrange"
        #(1 4 3 2 5)
        (let ((v (vector 1 2 3 4 5)))
          (vector-reverse! v 1 4)
          v))
  (test "vector-reverse-copy! non-overlapping"
        #(0 d c b 0)
        (let ((dst (vector 0 0 0 0 0)))
          (vector-reverse-copy! dst 1 #(a b c d) 1 4)
          dst))
  (test "vector-reverse-copy! overlapping same vector"
        #(1 4 3 2 5)
        (let ((v (vector 1 2 3 4 5)))
          (vector-reverse-copy! v 1 v 1 4)
          v))

  (test "reverse-vector->list full" '(d c b a) (reverse-vector->list #(a b c d)))
  (test "reverse-vector->list subrange" '(c b) (reverse-vector->list #(a b c d) 1 3))
  (test "reverse-list->vector" #(c b a) (reverse-list->vector '(a b c)))
  (test "reverse-list->vector empty" #() (reverse-list->vector '()))
  (test "string<->vector roundtrip"
        '(#(#\a #\b) "ab")
        (let ((v (string->vector "ab")))
          (list v (vector->string v)))))

(test-group "SRFI 133 - argument checks"
  (test-error "vector-fold rejects non-procedure" "vector-fold" (vector-fold 123 0 #(1 2)))
  (test-error "vector-fold rejects non-vector" "vector-fold" (vector-fold + 0 '(1 2)))
  (test-error "vector-unfold rejects negative length" "vector-unfold" (vector-unfold values -1))
  (test-error "vector-swap! rejects out-of-range index" "vector-swap!" (vector-swap! (vector 1 2) 0 5))
  (test-error "vector-reverse! rejects bad range" "vector-reverse!" (vector-reverse! (vector 1 2 3) 2 1))
  (test-error "vector-append-subvectors requires triples" "vector-append-subvectors" (vector-append-subvectors #(1 2) 0))
  (test-error "reverse-list->vector rejects improper list" "reverse-list->vector" (reverse-list->vector '(1 . 2))))
