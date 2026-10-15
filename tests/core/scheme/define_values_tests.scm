;; Define-Values Tests
;;
;; Tests for define-values macro functionality

(test-group "Define-values tests"
  
  ;; ===== Internal define-values (inside let) =====
  
  (test-group "internal define-values"
    
    (test "define-values single in let"
      1
      (let ()
        (define-values (x) (values 1))
        x))
    
    (test "define-values two vars in let"
      3
      (let ()
        (define-values (a b) (values 1 2))
        (+ a b)))
    
    (test "define-values three vars in let"
      6
      (let ()
        (define-values (a b c) (values 1 2 3))
        (+ a b c)))
    
    (test "define-values rest in let"
      '(3 4)
      (let ()
        (define-values (a b . rest) (values 1 2 3 4))
        rest))
    
    (test "define-values all as list"
      '(1 2 3)
      (let ()
        (define-values x (values 1 2 3))
        x))
    
    ;; ===== Tests for 4+ variables (recursive pattern) =====
    
    (test "define-values four vars"
      10
      (let ()
        (define-values (a b c d) (values 1 2 3 4))
        (+ a b c d)))
    
    (test "define-values five vars"
      15
      (let ()
        (define-values (a b c d e) (values 1 2 3 4 5))
        (+ a b c d e)))
    
    (test "define-values six vars"
      21
      (let ()
        (define-values (a b c d e f) (values 1 2 3 4 5 6))
        (+ a b c d e f)))
    
    (test "define-values three with rest"
      '(4 5 6)
      (let ()
        (define-values (a b c . rest) (values 1 2 3 4 5 6))
        rest))
  )
  
  ;; ===== Pattern variable hygiene =====
  ;; These tests check if pattern variables are consistently renamed
  
  (test-group "pattern variable hygiene"
    
    ;; Test that pattern variable appears consistently in macro output
    (test "macro with multiple occurrences of pattern var"
      1
      (let ()
        ;; Simple macro where pattern var appears twice
        (define-syntax dup-define
          (syntax-rules ()
            ((dup-define var val)
             (begin
               (define var val)
               var))))
        (dup-define x 1)))
    
    ;; Test begin-define-define pattern like define-values uses
    (test "begin with two defines using same var"
      3
      (let ()
        (define-syntax two-defs
          (syntax-rules ()
            ((two-defs var1 var2 val1 val2)
             (begin
               (define var1 val1)
               (define var2 val2)))))
        (two-defs a b 1 2)
        (+ a b)))
    
    ;; Test that introduced variable can be shared across defines
    (test "define with set! in body"
      2
      (let ()
        (define-syntax def-then-set
          (syntax-rules ()
            ((def-then-set var)
             (begin
               (define var 1)
               (set! var 2)))))
        (def-then-set x)
        x))
    
    ;; Test variable reference across defines in same begin
    (test "second define references first"
      3
      (let ()
        (define-syntax def-pair
          (syntax-rules ()
            ((def-pair a b)
             (begin
               (define temp-list '(1 2 3))
               (define a (car temp-list))
               (define b (cadr temp-list))))))
        (def-pair x y)
        (+ x y)))
  )

) ;; end test-group

;; A macro used in a body that expands to definitions leaves them in a
;; `begin` of their own, nested in the body; they are still the body's, in a
;; procedure made inside another as in one at the top level.
(define-syntax define-two
  (syntax-rules ()
    ((_ v1 v2 x1 x2) (begin (define v1 x1) (define v2 x2)))))

(define (made-inside)
  (let ((add (lambda (k)
               (define-two a b 1 2)
               (+ a b k))))
    (add 3)))

(define (called-back)
  (call/cc (lambda (k)
             (define-two a b 4 5)
             (+ a b))))

(define (forward-reference)
  ((lambda ()
     (define (use) (twice 2))
     (define-two twice unused (lambda (x) (* 2 x)) #f)
     (use))))

(test-group "definitions a body's macro makes, in a procedure inside another"
  (test "a procedure made inside another" 6 (made-inside))
  (test "a procedure passed to call/cc" 9 (called-back))
  (test "a definition referred to before it" 4 (forward-reference)))
