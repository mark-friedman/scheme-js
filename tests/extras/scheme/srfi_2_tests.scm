;; SRFI 2: and-let*

(import (scheme base)
        (srfi 2))

(test-group "SRFI 2 - and-let*"
  ;; Empty claws
  (test "empty claws without body" #t (and-let* ()))
  (test "empty claws with body" 2 (and-let* () 1 2))
  (test "empty claws with internal define"
        6
        (and-let* ()
          (define x 5)
          (+ x 1)))

  ;; Single claw without body returns the claw's value
  (test "single bound claw returns value" 42 (and-let* ((x 42))))
  (test "single bound claw returning #f" #f (and-let* ((x #f))))
  (test "single bound claw returning #t" #t (and-let* ((x #t))))
  (test "single expression claw returns value" 99 (and-let* ((99))))
  (test "single expression claw returning #f" #f (and-let* ((#f))))
  (test "single variable claw returns bound value"
        7
        (let ((a 7)) (and-let* (a))))
  (test "single variable claw returning #f"
        #f
        (let ((a #f)) (and-let* (a))))

  ;; Multi-claw chains with sequential binding and guards
  (test "sequential binding and guard pass"
        4
        (and-let* ((x 1)
                   (y (+ x 2))
                   ((= y 3))
                   y)
          (+ x y)))

  (test "guard failure returns #f"
        #f
        (and-let* ((x 1)
                   (y (+ x 2))
                   ((= y 4))
                   y)
          (+ x y)))

  (test "bound variable failure returns #f"
        #f
        (let ((a #f))
          (and-let* ((x 1) a (y 2)) (+ x y))))

  ;; Short-circuit evaluation: later claws and body do not run after #f
  (test "short-circuits after false claw"
        '(2 #f)
        (let ((log '()))
          (define res
            (and-let* ((a (begin (set! log (cons 1 log)) 10))
                       ((begin (set! log (cons 2 log)) #f))
                       (b (begin (set! log (cons 3 log)) 20)))
              (set! log (cons 4 log))
              (+ a b)))
          (list (length log) res)))

  (test "evaluates failing step and skips rest"
        '((2 1) #f)
        (let ((log '()))
          (define res
            (and-let* ((a (begin (set! log (cons 1 log)) 10))
                       (b (begin (set! log (cons 2 log)) #f))
                       (c (begin (set! log (cons 3 log)) 30)))
              (set! log (cons 4 log))
              c))
          (list log res)))

  ;; Re-binding the same identifier sequentially
  (test "shadowing same variable across claws"
        11
        (and-let* ((x 1)
                   (x (+ x 10)))
          x))

  ;; Multiple expressions in body
  (test "multiple body expressions"
        '(done 30)
        (let ((state #f))
          (define v
            (and-let* ((x 10) (y 20))
              (set! state 'done)
              (+ x y)))
          (list state v)))

  ;; Hygiene against shadowed core names
  (test "hygienic when let and if are locally bound"
        15
        (let ((let (lambda (x) x))
              (if 'not-if))
          (and-let* ((x 10) (y 5) ((> (+ x y) 12)))
            (+ x y)))))
