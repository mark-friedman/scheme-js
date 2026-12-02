;; A long body and a long call, as the lowering walks them (src/compiler/ir.scm)
;;
;; Runs in the compiler's own environment. `lower-sequence` lowers a body's
;; expressions and `lower-each` a call's operands in loops, first to last --
;; the order in which the lowering numbers what it makes -- so a body or a call
;; as long as a program writes one is walked without a frame for each item.
;; These check that every item is lowered, in order, and that only a body's
;; last expression is in tail position.

;; /**
;;  * The integers from 1 to n.
;;  * @param {integer} n - How many.
;;  * @returns {list}
;;  */
(define (one-to n)
  (let loop ((i n) (acc '()))
    (if (= i 0) acc (loop (- i 1) (cons i acc)))))

;; /**
;;  * The IR the lowering produces for a definition.
;;  * @param {list} definition - A `define` form, as data.
;;  * @returns {list} Its lambda's IR.
;;  */
(define (lowered-walk definition)
  (let ((result (lower-lambda (analyze-lambda definition))))
    (if (lowered-lambda? result)
        (lowered-ir result)
        (error "the lowering declined the definition" (lowering-failure-reason result)))))

;; /**
;;  * The literal each call in a list of call nodes passes first.
;;  * @param {list} calls - Call nodes.
;;  * @returns {list}
;;  */
(define (first-arguments calls)
  (map (lambda (call) (cadr (car (caddr call)))) calls))

(test-group "a body of 3,000 expressions"
  (let* ((n 3000)
         (calls (ir-find (tagged? 'call)
                         (lowered-walk (cons 'define (cons '(f g) (map (lambda (i) (list 'g i)) (one-to n))))))))
    (test "every expression lowered" n (length calls))
    (test "first to last" #t (equal? (one-to n) (first-arguments calls)))
    (test "only the last in tail position"
          #t
          (equal? (append (map (lambda (i) #f) (one-to (- n 1))) '(#t))
                  (map (lambda (call) (list-ref call 3)) calls)))))

(test-group "a call of 3,000 operands"
  (let* ((n 3000)
         (calls (ir-find (tagged? 'call) (lowered-walk (list 'define '(f g) (cons 'g (one-to n)))))))
    (test "one call" 1 (length calls))
    (test "every operand lowered, first to last"
          #t
          (equal? (one-to n) (map cadr (caddr (car calls)))))))
