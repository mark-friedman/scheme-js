;;; Tier tests for P2.3: buffered port reading, Uint16Array SchemeString,
;;; makeChar interning, inlined string-length/string-ref/string-set!, and
;;; SRFI 152 host fast paths.

(import (scheme base)
        (scheme read)
        (scheme write)
        (srfi 152))

(define (assert-raises thunk)
  (guard (e (#t #t))
    (thunk)
    #f))

(test-group "P2.3 - buffered port reading and cursor fidelity"
  (define (read-all-from-string s)
    (let ((p (open-input-string s)))
      (let loop ((acc '()))
        (let ((x (read p)))
          (if (eof-object? x)
              (reverse acc)
              (loop (cons x acc)))))))

  (test "reads mixed R7RS datums from buffered string port"
        '(1 -42 3/5 "hello\nworld" #(a b) #u8(1 2 255) (x . y) #t #f)
        (read-all-from-string "1 -42 3/5 \"hello\\nworld\" #(a b) #u8(1 2 255) (x . y) #t #f"))

  (test "handles comments, datum comments, bar symbols, and directives"
        '(a b c |foo bar| hello)
        (read-all-from-string "  ; line comment\n a #| nested #| block |# comment |# b #;(ignored 1 2) c |foo bar| #!fold-case HELLO"))

  (test "fold-case directive persists across consecutive read calls on port"
        '(abc def GHI)
        (let ((p (open-input-string "#!fold-case ABC DEF #!no-fold-case GHI")))
          (let* ((a (read p))
                 (b (read p))
                 (c (read p)))
            (list a b c))))

  (test "preserves exact delimiter cursor for subsequent read-char / peek-char"
        (list 'foo #\space 'bar #\; 'baz #t)
        (let ((p (open-input-string "foo bar;comment\nbaz")))
          (let* ((d1 (read p))
                 (c1 (read-char p))
                 (d2 (read p))
                 (c2 (peek-char p))
                 (d3 (read p))
                 (eof? (eof-object? (read-char p))))
            (list d1 c1 d2 c2 d3 eof?))))

  (test "reads block comment directly adjacent to atom on buffered port"
        '(foo bar)
        (read-all-from-string "foo#|comment|#bar"))

  (test "reads circular datum labels on buffered port"
        #t
        (let ((x (car (read-all-from-string "#0=(1 . #0#)"))))
          (and (= (car x) 1) (eq? (cdr x) x))))

  (test "signals read error cleanly on malformed buffered port input"
        #t
        (assert-raises (lambda () (read (open-input-string "(1 2"))))))

(test-group "P2.3 - Uint16Array SchemeString, makeChar, and string inlines"
  (define (slen s) (string-length s))
  (define (sref s i) (string-ref s i))
  (define (sset! s i c) (string-set! s i c))

  (test "string-length inline handles literals and mutable SchemeStrings"
        '(0 5 10)
        (list (slen "") (slen "hello") (slen (make-string 10 #\x))))

  (test "string-ref inline returns eq? interned ASCII and BMP Chars"
        '(#t #t #t #t)
        (let ((m (string-copy "ab\x03B1;\x4E2D;")))
          (list (eq? (sref "abc" 0) #\a)
                (eq? (sref m 1) #\b)
                (eq? (sref m 2) #\x03B1)
                (eq? (sref m 3) #\x4E2D))))

  (test "Uint16Array BMP mutations, short slices, long slices, and string-fill!"
        '("abXde" "bX" "abXde" "ZZZZZ" "a\x03B1;Z\x4E2D;Z")
        (let ((s (make-string 5 #\a)))
          (sset! s 1 #\b)
          (sset! s 2 #\X)
          (sset! s 3 #\d)
          (sset! s 4 #\e)
          (let ((whole1 (string-copy s))
                (short (substring s 1 3))
                (long (substring s 0 5)))
            (string-fill! s #\Z)
            (let ((filled (string-copy s)))
              (sset! s 0 #\a)
              (sset! s 1 #\x03B1)
              (sset! s 3 #\x4E2D)
              (list whole1 short long filled (string-copy s))))))

  (test "SchemeString promotes cleanly when mutated with astral code points"
        (list #t #\x1F600 "a\x1F600;c")
        (let ((s (string-copy "abc")))
          (sset! s 1 #\x)
          (sset! s 1 #\x1F600)
          (list (= (slen s) 4)
                (sref s 1)
                (string-copy s))))

  (test "string-set! on immutable literal and out-of-bounds indices raise errors"
        '(#t #t #t #t)
        (let ((m (string-copy "abc")))
          (list (assert-raises (lambda () (sset! "abc" 0 #\z)))
                (assert-raises (lambda () (sset! m -1 #\z)))
                (assert-raises (lambda () (sset! m 3 #\z)))
                (assert-raises (lambda () (sref m 3)))))))

(test-group "P2.3 - SRFI 152 host fast paths"
  (let ((mut (string-copy "alpha:beta:gamma:delta")))
    (string-set! mut 0 #\A)
    (test "string-prefix? full and sub-range"
          '(#t #f #t #t #f)
          (list (string-prefix? "Alpha" mut)
                (string-prefix? "alpha" mut)
                (string-prefix? "beta" mut 0 4 6 10)
                (string-prefix? "" mut)
                (string-prefix? "Alpha:beta:gamma:delta!" mut)))

    (test "string-suffix? full and sub-range"
          '(#t #f #t #t #f)
          (list (string-suffix? "delta" mut)
                (string-suffix? "gamma" mut)
                (string-suffix? "gamma" mut 0 5 0 16)
                (string-suffix? "" mut)
                (string-suffix? "xAlpha:beta:gamma:delta" mut)))

    (test "string-contains full and sub-range"
          '(6 #f 11 #f 6)
          (list (string-contains mut "beta")
                (string-contains mut "omega")
                (string-contains mut "gamma" 6 17)
                (string-contains mut "gamma" 6 15)
                (string-contains mut "xbetay" 0 22 1 5)))

    (test "string-split 2-arg fast path and full options"
          '(("Alpha" "beta" "gamma" "delta")
            ("Alpha" "beta:gamma:delta")
            ("a" "b")
            ("a" "b")
            ())
          (list (string-split mut ":")
                (string-split mut ":" 'infix 1)
                (string-split ":a:b" ":" 'prefix)
                (string-split "a:b:" ":" 'suffix)
                (string-split "" ":")))

    (test "string-join infix, strict-infix, prefix, suffix, and empty"
          '("a/b/c" "a b c" "/a/b" "a/b/" "" #t)
          (list (string-join '("a" "b" "c") "/")
                (string-join '("a" "b" "c"))
                (string-join '("a" "b") "/" 'prefix)
                (string-join '("a" "b") "/" 'suffix)
                (string-join '() "/")
                (assert-raises (lambda () (string-join '() "/" 'strict-infix)))))))
