;; Scene construction and batch point-in-shape scoring.

(define (build-scene n)
  (vector-unfold
   (lambda (i)
     (let ((c (make-vec2 (modulo (* i 3) 17) (modulo (* i 5) 17))))
       (if (even? i)
           (make-circle c (+ 2 (modulo i 5)))
           (make-rect c (vec2+ c (make-vec2 4 3))))))
   n))

(define (scene-query-score scene queries)
  (let loop ((q 0) (acc 0))
    (if (= q queries)
        acc
        (let* ((pt (make-vec2 (modulo (* q 7) 21) (modulo (* q 11) 21)))
               (hits (vector-fold
                      (lambda (s sh)
                        (if (shape-contains? sh pt)
                            (+ s 1 (shape-area sh))
                            s))
                      0
                      scene)))
          (loop (+ q 1) (modulo (+ acc hits) 1000000007))))))
