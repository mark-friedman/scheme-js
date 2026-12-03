;; SRFI 241: Match (Simple Pattern-Matching Syntax to Express Catamorphisms on Scheme Data)

(import (scheme base)
        (srfi 241))

(test-group "SRFI 241 - literals, wildcards, and pattern variables"
  (test "matches booleans, numbers, chars, strings, empty list"
        'ok
        (match '(#t 42 #\a "hi" ())
          ((#t 42 #\a "hi" ()) 'ok)
          (,_ 'fail)))

  (test "matches quoted symbol literals bare inside pattern"
        '(got foo 7)
        (match '(foo bar 7)
          ((foo bar ,n) (list 'got 'foo n))))

  (test "wildcard ignores value"
        2
        (match '(1 2 3)
          ((,_ ,x ,_) x)))

  (test "dotted pair pattern"
        '(1 (2 3))
        (match '(1 2 3)
          ((,a . ,d) (list a d))))

  (test "non-matching pattern falls through and exhaust raises error"
        #t
        (guard (e (else (error-object? e)))
          (match 42
            ((,x . ,y) x)
            ("abc" 'str))
          #f)))

(test-group "SRFI 241 - ellipsis and vector patterns"
  (test "zero or more elements"
        '()
        (match '()
          ((,x ...) x)))

  (test "all elements collected in order"
        '(1 2 3)
        (match '(1 2 3)
          ((,x ...) x)))

  (test "head plus ellipsis"
        '(a (b c d))
        (match '(a b c d)
          ((,head ,tail ...) (list head tail))))

  (test "ellipsis followed by trailing suffix patterns"
        '((1 2) 3 4)
        (match '(1 2 3 4)
          ((,init ... ,a ,b) (list init a b))))

  (test "ellipsis fails cleanly if too few elements for suffix"
        'short
        (match '(1)
          ((,init ... ,a ,b) (list init a b))
          (,_ 'short)))

  (test "ellipsis skips to next clause if an element fails pattern"
        'fallback
        (match '((a 1) bad (c 3))
          (((,k ,v) ...) (list k v))
          (,_ 'fallback)))

  (test "nested pair ellipsis"
        '((a b c) (1 2 3))
        (match '((a 1) (b 2) (c 3))
          (((,k ,v) ...) (list k v))))

  (test "nested list ellipsis"
        '((1 2) () (3 4 5))
        (match '((1 2) () (3 4 5))
          (((,x ...) ...) x)))

  (test "fixed vector pattern"
        '(10 20 30)
        (match #(10 20 30)
          (#(,a ,b ,c) (list a b c))))

  (test "vector pattern rejects wrong length"
        'wrong-len
        (match #(10 20)
          (#(,a ,b ,c) (list a b c))
          (,_ 'wrong-len)))

  (test "vector pattern with ellipsis and suffix"
        '((1 2) 3)
        (match #(1 2 3)
          (#(,init ... ,last) (list init last)))))

(test-group "SRFI 241 - guards"
  (test "guard filters clauses"
        '(pos-even 6)
        (match 6
          (,n (guard (integer? n) (odd? n)) (list 'odd n))
          (,n (guard (integer? n) (> n 0) (even? n)) (list 'pos-even n))
          (,n (list 'other n))))

  (test "multiple guard expressions short-circuit cleanly"
        'not-int
        (match "oops"
          (,x (guard (integer? x) (> x 0)) 'pos-int)
          (,_ 'not-int)))

  ;; Guards must execute BEFORE catamorphisms so failed guards don't trigger recursion
  (test "guard prevents catamorphism invocation when guard fails"
        '(fallback 0)
        (let ((cata-calls 0))
          (define (count-sub x)
            (set! cata-calls (+ cata-calls 1))
            x)
          (define res
            (match '(skip 10)
              ((take ,(count-sub -> v)) v)
              ((skip ,n ,(v)) (guard (> n 100)) v)
              ((skip ,(v)) (guard #f) v)
              ((,tag ,n) (guard (eq? tag 'skip)) 'fallback)))
          (list res cata-calls)))

  (let ((loop-cata-calls 0))
    (define (guarded-eval x)
      (match x
        ((op ,(a) ,(b)) (guard #f) (+ a b))
        ((op ,a ,b) (list 'unparsed a b))
        (,n n)))
    (test "explicit catamorphism skipped when guard is false"
          '(5 0)
          (let ()
            (define (trace x)
              (set! loop-cata-calls (+ loop-cata-calls 1))
              x)
            (define out
              (match '(tag 5)
                ((tag ,(trace -> y)) (guard #f) y)
                ((tag ,n) n)))
            (list out loop-cata-calls)))
    (test "implicit cata skipped by false guard yields fallback"
          '(unparsed (op 1 2) 3)
          (guarded-eval '(op (op 1 2) 3)))))

(test-group "SRFI 241 - implicit and explicit catamorphisms"
  ;; Classic recursive arithmetic evaluator
  (define (arith-eval expr)
    (match expr
      (,n (guard (number? n)) n)
      ((neg ,(v)) (- v))
      ((add ,(a) ,(b)) (+ a b))
      ((mul ,(a) ,(b)) (* a b))
      ((sum ,(xs) ...) (apply + xs))))

  ;; fold-right in 3 lines using implicit catamorphism
  (define (cata-fold-right kons knil lis)
    (match lis
      (() knil)
      ((,x . ,(rest)) (kons x rest))))

  ;; Multiple return values from implicit catamorphism
  (define (tree-sum+count tree)
    (match tree
      (() (values 0 0))
      (,n (guard (number? n)) (values n 1))
      ((,(head-sum head-count) . ,(tail-sum tail-count))
       (values (+ head-sum tail-sum) (+ head-count tail-count)))))

  ;; Explicit catamorphism `->` single and multi-value, fixed and under ellipsis
  (define (divmod-pair p)
    (values (quotient (car p) (cdr p)) (remainder (car p) (cdr p))))

  (test "arith evaluator with implicit catamorphisms"
        25
        (arith-eval '(add (mul 3 4) (sum 1 2 (neg -10)))))

  (test "fold-right via implicit catamorphism"
        '(1 2 3 . end)
        (cata-fold-right cons 'end '(1 2 3)))

  (test "multi-value implicit catamorphisms"
        '(21 6)
        (call-with-values
          (lambda () (tree-sum+count '((1 2) 3 (4 (5 6)))))
          list))

  (test "explicit catamorphism with ->"
        '(3 1)
        (match '(10 . 3)
          (,(divmod-pair -> q r) (list q r))))

  (test "explicit catamorphism inside ellipsis preserves transposed columns"
        '((3 4) (1 2))
        (match '((10 . 3) (14 . 3))
          ((,(divmod-pair -> q r) ...) (list q r))))

  (test "explicit catamorphism inside empty ellipsis yields empty lists"
        '(() ())
        (match '()
          ((,(divmod-pair -> q r) ...) (list q r))))

  ;; Nested matches preserve separate implicit recursion loops
  (test "nested match keeps independent implicit catamorphism targets"
        '(sum (outer 10) (outer 20))
        (match '(add 1 2)
          ((add ,(x) ,(y))
           (list 'sum x y))
          (,n
           (match (list 'wrap (* n 10))
             ((wrap ,(inner)) (list 'outer inner))
             (,v v))))))

(test-group "SRFI 241 - body forms and hygiene"
  (test "internal define inside clause body"
        6
        (match '(1 2)
          ((,a ,b)
           (define s (+ a b))
           (* s 2))))

  (test "match returns multiple values in tail position"
        '(2 1)
        (call-with-values
          (lambda ()
            (match '(1 2)
              ((,a ,b) (values b a))))
          list))

  ;; Hygiene: shadowing guard / -> / core bindings at use site
  (test "shadowed core primitives in caller do not break match"
        30
        (let ((pair? 'not-proc)
              (car 'not-car)
              (cdr 'not-cdr)
              (let 'not-let)
              (error 'not-error))
          (match '(10 20)
            ((,a ,b) (+ a b)))))

  ;; Shadowing guard locally treats `guard` as literal symbol in pattern
  (test "locally shadowed guard keyword matches as literal"
        99
        (let ((guard 'shadowed))
          (match '(guard 99)
            ((guard ,x) x))))

  ;; Macro-generated match containing syntax-object literal symbol in pattern
  (test "macro-generated match matches literal symbol and binds variable cleanly"
        '(ok 42)
        (let-syntax ((extract-foo
                      (syntax-rules ()
                        ((_ v)
                         (match v
                           ((foo ,x) (list 'ok x))
                           (,_ 'miss))))))
          (extract-foo '(foo 42)))))
