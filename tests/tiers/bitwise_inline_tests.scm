;; bitwise_inline_tests.scm -- SRFI 151 inline expansions (`bitwise-and`,
;; `bitwise-ior`, `bitwise-xor`, `bitwise-not`, `arithmetic-shift`, `bit-set?`)
;; and Rational / 2-arg tower fast paths, run in both tiers.

(import (srfi 151))

(define (compiled? proc)
  (eq? #t (js-ref proc "$compiled")))

(define (raises? thunk)
  (guard (e (else #t)) (thunk) #f))

(define (test-band a b)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (bitwise-and a b)))))

(define (test-bior a b)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (bitwise-ior a b)))))

(define (test-bxor a b)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (bitwise-xor a b)))))

(define (test-bnot a)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (bitwise-not a)))))

(define (test-ash a k)
  (let loop ((i 0) (r 0)) (if (= i 1) r (loop (+ i 1) (arithmetic-shift a k)))))

(define (test-bset idx a)
  (let loop ((i 0) (r #f)) (if (= i 1) r (loop (+ i 1) (bit-set? idx a)))))

(define (test-rat-ops a b)
  (let loop ((i 0) (r '()))
    (if (= i 1)
        r
        (loop (+ i 1) (list (+ a b) (- a b) (* a b) (/ a b) (< a b) (<= a b) (> a b) (>= a b) (= a b))))))

(test-group "P2.2 - SRFI 151 bitwise inlines and %bit-set?"
  (test "procedures compiled under tier"
        (list *tier-attached* *tier-attached* *tier-attached*)
        (map compiled? (list test-band test-ash test-bset)))
  (test "bitwise-and/ior/xor within 32 bits (positive and negative)"
        '(4 15 11 -8 -1 7)
        (list (test-band 12 7) (test-bior 12 7) (test-bxor 12 7)
              (test-band -5 -4) (test-bior -5 7) (test-bxor -5 -4)))
  (test "bitwise-and/ior/xor across 53-bit and BigInt boundaries"
        (list 0 (+ 4398046511104 7) 4398046511107
              18446744073709551616 (+ 18446744073709551616 7)
              (- 9007199254740992))
        (list (test-band 4398046511104 7)
              (test-bior 4398046511104 7)
              (test-bxor 4398046511104 3)
              (test-band 18446744073709551619 18446744073709551616)
              (test-bior 18446744073709551616 7)
              (test-band (+ (- 9007199254740992) 4294967296)
                         (+ (- 9007199254740992) 8589934592))))
  (test "bitwise-not across 32-bit, 53-bit, and BigInt boundaries"
        (list -1 0 -2147483648 2147483647 (- 9007199254740992) -18446744073709551617 #t)
        (list (test-bnot 0) (test-bnot -1) (test-bnot 2147483647) (test-bnot -2147483648)
              (test-bnot 9007199254740991) (test-bnot 18446744073709551616)
              (raises? (lambda () (test-bnot 1.5)))))
  (test "arithmetic-shift left/right, 32-bit overflow, and BigInt"
        (list 16 1073741824 2147483648 -2147483648 3 -1 0 -1 18446744073709551616)
        (list (test-ash 1 4) (test-ash 1 30) (test-ash 1 31) (test-ash -1 31)
              (test-ash 12 -2) (test-ash -5 -40) (test-ash 5 -40) (test-ash -1 -100)
              (test-ash 1 64)))
  (test "bit-set? across 32-bit, 53-bit, negative, and huge BigInt indices"
        '(#t #f #t #t #f #t #t #f #t #f #t #t #t)
        (list (test-bset 0 5) (test-bset 1 5) (test-bset 2 5)
              (test-bset 31 -1) (test-bset 0 -2) (test-bset 1 -2)
              (test-bset 42 4398046511104) (test-bset 41 4398046511104)
              (test-bset 60 -1) (test-bset 60 12345)
              (test-bset 64 18446744073709551616)
              (not (test-bset 1000000 18446744073709551616))
              (test-bset 1000000 -18446744073709551616)))
  (test "bit-set? error checking"
        '(#t #t #t)
        (list (raises? (lambda () (test-bset -1 5)))
              (raises? (lambda () (test-bset 1.5 5)))
              (raises? (lambda () (test-bset 0 1.5))))))

(test-group "P2.2 - Rational safe-integer fast path and 2-arg tower slow paths"
  (test "rational arithmetic and ordering on small fractions"
        (list 5/6 -1/6 1/6 2/3 #t #t #f #f #f)
        (test-rat-ops 1/3 1/2))
  (test "rational arithmetic reducing to exact integer"
        (list 1 0 1/4 1 #f #t #f #t #t)
        (test-rat-ops 1/2 1/2))
  (test "rational with negative denominator normalization and large BigInt numerators"
        (list -1/6 1/6
              (+ 1/3 (/ 1 100000000000000000000))
              #t)
        (list (+ 1/3 -1/2)
              (- 1/2 1/3)
              (+ (/ 1 100000000000000000000) 1/3)
              (< (/ 1 100000000000000000001) (/ 1 100000000000000000000)))))
