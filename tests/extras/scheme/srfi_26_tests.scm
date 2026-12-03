;; SRFI 26: cut and cute

(import (scheme base)
        (srfi 26))

(test-group "SRFI 26 - cut"
  (test "nullary cut" '() ((cut list)))
  (test "single value non-slot expression" 42 ((cut values 42)))
  (test "single fixed slot" 6 ((cut + 1 <>) 5))
  (test "multiple fixed slots in order" '(1 2 3 4) ((cut list 1 <> 3 <>) 2 4))
  (test "three slots preserve order" '(c b a) ((cut list <> <> <>) 'c 'b 'a))

  ;; Slot in operator position
  (test "slot as operator" 6 ((cut <> 2 3) *))
  (test "operator and arguments all slots" 6 ((cut <> <> <>) - 10 4))

  ;; Rest-slot <...>
  (test "rest slot only" '(1 2 3) ((cut list <...>) 1 2 3))
  (test "rest slot with empty args" '() ((cut list <...>)))
  (test "fixed slots plus rest slot" '(1 2 3 4) ((cut list 1 <> <...>) 2 3 4))
  (test "operator slot with rest slot" 10 ((cut <> 1 <> <...>) + 2 3 4))

  ;; cut re-evaluates non-slot expressions on every invocation
  (test "cut re-evaluates non-slot arguments each call"
        '((1 a) (2 b) (3 c))
        (let ((count 0))
          (define f (cut list (begin (set! count (+ count 1)) count) <>))
          (list (f 'a) (f 'b) (f 'c))))

  ;; cut inside map
  (test "cut with map"
        '(10 20 30)
        (map (cut * 10 <>) '(1 2 3))))

(test-group "SRFI 26 - cute"
  (test "cute basic specialization" 15 ((cute + 10 <>) 5))
  (test "cute evaluates non-slot arguments once at creation"
        '((1 10 a) (1 10 b))
        (let ((op-count 0)
              (arg-count 0))
          (define f
            (cute (begin (set! op-count (+ op-count 1)) list)
                  op-count
                  (begin (set! arg-count (+ arg-count 1)) 10)
                  <>))
          ;; Note: op-count is read at creation time too, so check total increments via calls
          (define r1 (f 'a))
          (define r2 (f 'b))
          (list r1 r2)))

  (test "cute increments counter only once"
        '(1 (1 a) (1 b))
        (let ((n 0))
          (define f (cute list (begin (set! n (+ n 1)) n) <>))
          (define r1 (f 'a))
          (define r2 (f 'b))
          (list n r1 r2)))

  (test "cute with multiple non-slot args and rest slot <...>"
        '(2 (1 2 a b c) (1 2 x))
        (let ((n 0))
          (define f
            (cute list
                  (begin (set! n (+ n 1)) n)
                  (begin (set! n (+ n 1)) n)
                  <>
                  <...>))
          (define r1 (f 'a 'b 'c))
          (define r2 (f 'x))
          (list n r1 r2)))

  ;; Hygiene against shadowed names
  (test "hygienic when lambda let and apply are locally bound"
        '(10 20 30)
        (let ((lambda 'not-lambda)
              (let 'not-let)
              (apply 'not-apply))
          ((cute list <> <...>) 10 20 30))))
