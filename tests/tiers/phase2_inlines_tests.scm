;; phase2_inlines_tests.scm -- inline expansions for unary `-`, `/`, `min`/`max`,
;; `(scheme inexact)` & rounding, numeric predicates, `eof-object?`, `list`,
;; `set-car!`/`set-cdr!`, bytevectors, and N-ary `string-append`.
;;
;; Runs twice, interpreted and with the tier attached
;; (tests/run_tiered_scheme_tests_lib.js), verifying that every inline fast path
;; agrees with the interpreter on exactness, signed zeros, NaN, out-of-range
;; fallbacks, and errors.

(define (compiled? proc)
  (eq? #t (js-ref proc "$compiled")))

;; Loop wrappers so the tier compiles every helper eagerly on definition.
(define (test-neg x)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (- x)))))

(define (test-div2 a b)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (/ a b)))))

(define (test-div-k a)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (/ a 2.0)))))

(define (test-div1 x)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (/ x)))))

(define (test-min2 a b)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (min a b)))))

(define (test-max2 a b)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (max a b)))))

(define (test-min-k a)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (min a 0.0)))))

(define (test-min4 a b c d)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (min a b c d)))))

(define (test-max4 a b c d)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (max a b c d)))))

(define (test-abs x)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (abs x)))))

(define (test-rounding x)
  (let loop ((i 0) (r '()))
    (if (= i 1) r (loop (+ i 1) (list (floor x) (ceiling x) (truncate x) (round x))))))

(define (test-sqrt x)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (sqrt x)))))

(define (test-log x)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (log x)))))

(define (test-trig x)
  (let loop ((i 0) (r '()))
    (if (= i 1) r (loop (+ i 1) (list (sin x) (cos x) (tan x) (exp x) (atan x) (atan x 1.0))))))

(define (test-exactness x)
  (let loop ((i 0) (r '()))
    (if (= i 1)
        r
        (loop (+ i 1)
              (list (number? x) (real? x)
                    (and (number? x) (exact? x))
                    (and (number? x) (inexact? x)))))))

(define (test-inexact-conv x)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (inexact x)))))

(define (test-exact-conv x)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (exact x)))))

(define (test-eof x)
  (let loop ((i 0) (r #f)) (if (= i 1) r (loop (+ i 1) (eof-object? x)))))

(define (test-lists a b c d)
  (let loop ((i 0) (r '()))
    (if (= i 1)
        r
        (loop (+ i 1)
              (list (list) (list a) (list a b c d) (list a b c d a b c d) (list a b c d a b c d a))))))

(define (test-pair-mutate a b)
  (let loop ((i 0) (p (cons 0 0)))
    (if (= i 1)
        p
        (begin (set-car! p a) (set-cdr! p b) (loop (+ i 1) p)))))

(define (test-bv bv idx val)
  (let loop ((i 0) (r '()))
    (if (= i 1)
        r
        (begin
          (bytevector-u8-set! bv idx val)
          (loop (+ i 1) (list (bytevector? bv) (bytevector-length bv) (bytevector-u8-ref bv idx)))))))

(define (test-str-append a b c)
  (let loop ((i 0) (r ""))
    (if (= i 1)
        r
        (loop (+ i 1) (string-append "<" a ":" b ":" c ">")))))

(define (raises? thunk)
  (guard (e (else #t)) (thunk) #f))

(test-group "P2.1 inlines - unary minus and division"
  (test "procedures compiled under tier"
        (list *tier-attached* *tier-attached* *tier-attached*)
        (map compiled? (list test-neg test-div2 test-min2)))
  (test "unary minus on exact integers and zero"
        '(0 -5 5 9007199254740991)
        (map test-neg '(0 5 -5 -9007199254740991)))
  (test "unary minus on exact zero is exact +0"
        '(#t #t)
        (let ((z (test-neg 0))) (list (exact? z) (eqv? z 0))))
  (test "unary minus on inexact reals and Flonum signed zero"
        '(#t #t #t #t)
        (let ((z1 (test-neg 0.0))
              (z2 (test-neg -0.0))
              (z3 (test-neg 2.0))
              (z4 (test-neg 1.5)))
          (list (and (inexact? z1) (equal? (number->string z1) "-0.0"))
                (and (inexact? z2) (equal? (number->string z2) "0.0"))
                (and (inexact? z3) (= z3 -2.0))
                (and (inexact? z4) (= z4 -1.5)))))
  (test "unary minus on BigInt, Rational, Complex, and error"
        (list (- 100000000000000000000) -1/3 -1-2i #t)
        (list (test-neg 100000000000000000000)
              (test-neg 1/3)
              (test-neg 1+2i)
              (raises? (lambda () (test-neg 'bad)))))
  (test "binary division exact divisible, exact rational, and inexact"
        (list 5 #t 0 #t 1/2 #t 3.0 #t 5.0 #t 4.5 #t)
        (let ((q1 (test-div2 10 2))
              (q2 (test-div2 0 -1))
              (q3 (test-div2 1 2))
              (q4 (test-div2 1.5 0.5))
              (q5 (test-div-k 10))
              (q6 (test-div2 9.0 2)))
          (list q1 (exact? q1) q2 (exact? q2) q3 (exact? q3)
                q4 (inexact? q4) q5 (inexact? q5) q6 (inexact? q6))))
  (test "division by zero: exact errors, inexact yields inf/nan"
        '(#t #t #t)
        (list (raises? (lambda () (test-div2 1 0)))
              (infinite? (test-div2 1.0 0))
              (nan? (test-div2 0.0 0))))
  (test "unary reciprocal"
        (list 1 1/2 2.0 #t 0.5 #t #t)
        (let ((r1 (test-div1 0.5))
              (r2 (test-div1 2.0)))
          (list (test-div1 1) (test-div1 2) r1 (inexact? r1) r2 (inexact? r2)
                (raises? (lambda () (test-div1 0)))))))

(test-group "P2.1 inlines - min and max"
  (test "2-arg exact integers" '(-3 7) (list (test-min2 7 -3) (test-max2 7 -3)))
  (test "exactness contagion in min/max"
        '(#t 1.0 #t 2.0 #t 0.0)
        (let ((a (test-min2 1 2.5))
              (b (test-max2 2 1.5))
              (c (test-min-k 5)))
          (list (inexact? a) a (inexact? b) b (inexact? c) c)))
  (test "4-arg folded min and max with contagion"
        '(1 #t 9.0 #t)
        (let ((a (test-min4 5 2 1 8))
              (b (test-max4 1 9.0 3 4)))
          (list a (exact? a) b (inexact? b))))
  (test "NaN propagation, BigInt, Rational, and errors"
        (list #t #t 1/3 100000000000000000001 #t #t)
        (list (nan? (test-min2 1 +nan.0))
              (nan? (test-max2 +nan.0 1))
              (test-min2 1/2 1/3)
              (test-max2 100000000000000000000 100000000000000000001)
              (raises? (lambda () (test-min2 1 1+2i)))
              (raises? (lambda () (test-min4 1 2 3 'bad))))))

(test-group "P2.1 inlines - inexact, rounding, and predicates"
  (test "abs preserves exactness and handles Flonum -0.0"
        '(5 #t 2.0 #t #t 1/2)
        (let ((a (test-abs -5))
              (b (test-abs -2.0))
              (c (test-abs -0.0)))
          (list a (exact? a) b (inexact? b)
                (and (inexact? c) (equal? (number->string c) "0.0"))
                (test-abs -1/2))))
  (test "floor, ceiling, truncate, round (half-to-even)"
        '((2.0 3.0 2.0 2.0) (3.0 4.0 3.0 4.0) (-3.0 -2.0 -2.0 -2.0) (7 7 7 7))
        (list (test-rounding 2.5) (test-rounding 3.5) (test-rounding -2.5) (test-rounding 7)))
  (test "exactness of rounding on exact integers"
        '(#t #t #t #t)
        (map exact? (test-rounding 7)))
  (test "sqrt preserves exact squares and inlines inexact reals; log matches interpreter"
        (list 2 #t 2.0 #t 1.5 #t 0+2i 0.0 #t 0.0 #t)
        (let ((s1 (test-sqrt 4))
              (s2 (test-sqrt 4.0))
              (s3 (test-sqrt 2.25))
              (l1 (test-log 1))
              (l2 (test-log 1.0)))
          (list s1 (exact? s1) s2 (inexact? s2) s3 (inexact? s3)
                (test-sqrt -4)
                l1 (inexact? l1) l2 (inexact? l2))))
  (test "trig and exp return inexact reals"
        '(#t #t #t #t #t #t)
        (map inexact? (test-trig 0.0)))
  (test "inexact and exact conversions"
        '(3.0 #t 3 #t 0 #t)
        (let ((a (test-inexact-conv 3))
              (b (test-exact-conv 3.0))
              (c (test-exact-conv -0.0)))
          (list a (inexact? a) b (exact? b) c (exact? c))))
  (test "number?, real?, exact?, inexact?, eof-object?"
        '((#t #t #t #f) (#t #t #f #t) (#t #t #f #t) (#t #f #t #f) (#f #f #f #f) #t #f)
        (list (test-exactness 5)
              (test-exactness 5.0)
              (test-exactness 1.5)
              (test-exactness 1+2i)
              (test-exactness 'sym)
              (test-eof (eof-object))
              (test-eof '()))))

(test-group "P2.1 inlines - list, pair mutators, bytevectors, string-append"
  (test "list for 0, 1, 4, 8, and 9 arguments"
        '(() (1) (1 2 3 4) (1 2 3 4 1 2 3 4) (1 2 3 4 1 2 3 4 1))
        (test-lists 1 2 3 4))
  (test "set-car! and set-cdr!"
        '(hello . world)
        (test-pair-mutate 'hello 'world))
  (test "bytevector?, bytevector-length, bytevector-u8-ref, bytevector-u8-set!"
        '((#t 4 255) #t #t #t)
        (let ((bv (make-bytevector 4 0)))
          (list (test-bv bv 2 255)
                (raises? (lambda () (test-bv bv 4 1)))
                (raises? (lambda () (test-bv bv 0 256)))
                (raises? (lambda () (test-bv bv 0 -1))))))
  (test "N-ary string-append returns a fresh mutable string"
        '("<a:b:c>" "!a:b:c>")
        (let ((s (test-str-append "a" (string-copy "b") "c")))
          (let ((before (string-copy s)))
            (string-set! s 0 #\!)
            (list before s)))))
