;;; Tier tests for P2.4: `case` compiled to JS `switch` jump tables,
;;; code-point ranges, collapsed `eqv?` disjunctions, and large symbol maps,
;;; including continuation capture/resumption inside `switch` arms.

(import (scheme base))

(define (classify-char c)
  (case c
    ((#\a #\b #\c #\d #\e #\f #\g #\h #\i #\j) 'low-letter)
    ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) 'digit)
    ((#\( #\)) 'paren)
    ((#\x03B1 #\x1F600) 'unicode)
    (else 'other)))

(define (is-digit-case? c)
  (case c
    ((#\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9) #t)
    (else #f)))

(define (classify-int n)
  (case n
    ((-2 -1) 'neg)
    ((0) 'zero)
    ((1 2 3) 'small)
    ((100) 'hundred)
    (else 'other)))

(define (dup-and-arrow x)
  (case x
    ((#\a #\b) => char->integer)
    ((#\b #\c) 'second-should-not-win-for-b)
    (else => (lambda (v) (list 'else v)))))

(define (small-sym-case s)
  (let ((v (case s
             ((alpha beta gamma) 1)
             ((delta epsilon) 2)
             (else 3))))
    (* v 10)))

(define (large-sym-case s)
  (case s
    ((s00) 0)  ((s01) 1)  ((s02) 2)  ((s03) 3)  ((s04) 4)  ((s05) 5)
    ((s06) 6)  ((s07) 7)  ((s08) 8)  ((s09) 9)  ((s10) 10) ((s11) 11)
    ((s12) 12) ((s13) 13) ((s14) 14) ((s15) 15) ((s16) 16) ((s17) 17)
    ((s18) 18) ((s19) 19) ((s20) 20) ((s21) 21) ((s22) 22) ((s23) 23)
    ((s24) 24) ((s25) 25) ((s26) 26) ((s27) 27) ((s28) 28) ((s29) 29)
    (else -1)))

(define (loop-with-char-case str)
  (let ((n (string-length str)))
    (let loop ((i 0) (score 0))
      (if (= i n)
          score
          (let ((c (string-ref str i)))
            (case c
              ((#\a #\b #\c #\d) (loop (+ i 1) (+ score 1)))
              ((#\0 #\1 #\2 #\3) (loop (+ i 1) (+ score 10)))
              ((#\!) score)
              (else (loop (+ i 1) score))))))))

(define saved-k #f)

(define (char-switch-capture c x)
  (+ x
     (case c
       ((#\a #\b #\c) (+ 10 (call/cc (lambda (k) (set! saved-k k) 5))))
       ((#\x #\y #\z) 100)
       (else 0))))

(define (sym-map-capture s x)
  (+ x
     (case s
       ((k00) 0)  ((k01) 1)  ((k02) 2)  ((k03) 3)  ((k04) 4)  ((k05) 5)
       ((k06) 6)  ((k07) 7)  ((k08) 8)  ((k09) 9)  ((k10) 10) ((k11) 11)
       ((k12) (call/cc (lambda (k) (set! saved-k k) 12)))
       ((k13) 13) ((k14) 14) ((k15) 15) ((k16) 16) ((k17) 17)
       ((k18) 18) ((k19) 19) ((k20) 20) ((k21) 21) ((k22) 22) ((k23) 23)
       ((k24) 24) ((k25) 25)
       (else -1))))

(test-group "P2.4 - character, integer, and symbol case dispatch"
  (test "multi-clause character case matches ASCII, Unicode, and rejects non-chars"
        '(low-letter low-letter digit paren unicode unicode other other other)
        (list (classify-char #\a)
              (classify-char #\j)
              (classify-char #\5)
              (classify-char #\()
              (classify-char #\x03B1)
              (classify-char #\x1F600)
              (classify-char #\z)
              (classify-char 97)
              (classify-char #f)))

  (test "single-clause contiguous character range case"
        '(#t #t #f #f #f)
        (list (is-digit-case? #\0)
              (is-digit-case? #\9)
              (is-digit-case? #\/)
              (is-digit-case? #\:)
              (is-digit-case? 48)))

  (test "exact integer case uses switch and distinguishes inexact flonums"
        '(neg zero small hundred other other other)
        (list (classify-int -1)
              (classify-int 0)
              (classify-int 2)
              (classify-int 100)
              (classify-int 1.0)
              (classify-int 0.0)
              (classify-int #f)))

  (test "duplicate datums favor first clause and => passes key"
        '(97 98 second-should-not-win-for-b (else #\z))
        (list (dup-and-arrow #\a)
              (dup-and-arrow #\b)
              (dup-and-arrow #\c)
              (dup-and-arrow #\z)))

  (test "small multi-datum symbol case in value position"
        '(10 10 20 30 30)
        (list (small-sym-case 'alpha)
              (small-sym-case 'gamma)
              (small-sym-case 'epsilon)
              (small-sym-case 'zeta)
              (small-sym-case "alpha")))

  (test "large 30-clause symbol case dispatches via Map table"
        '(0 15 29 -1 -1)
        (list (large-sym-case 's00)
              (large-sym-case 's15)
              (large-sym-case 's29)
              (large-sym-case 'unknown)
              (large-sym-case 0)))

  (test "switch inside placed loop handles both continue and early return"
        '(23 12)
        (list (loop-with-char-case "ab01c")
              (loop-with-char-case "ab0!99"))))

(test-group "P2.4 - continuation capture and resumption inside switch arms"
  (test "continuation resumes cleanly inside value-position character switch"
        '(25 40 110)
        (let ((results '()))
          (set! saved-k #f)
          ;; Warm up the procedure so the tier compiles it before capturing.
          (char-switch-capture #\x 1)
          (char-switch-capture #\x 2)
          (let ((v (char-switch-capture #\b 10)))
            (set! results (cons v results))
            (when saved-k
              (let ((k saved-k))
                (set! saved-k #f)
                (k 20))))
          (append (reverse results) (list (char-switch-capture #\z 10)))))

  (test "continuation resumes cleanly inside 26-clause symbol Map switch"
        '(17 105)
        (let ((results '()))
          (set! saved-k #f)
          (sym-map-capture 'k00 1)
          (sym-map-capture 'k01 2)
          (let ((v (sym-map-capture 'k12 5)))
            (set! results (cons v results))
            (when saved-k
              (let ((k saved-k))
                (set! saved-k #f)
                (k 100))))
          (reverse results))))
