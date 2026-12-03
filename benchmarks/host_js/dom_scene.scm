;;; DOM-SCENE -- Scheme-JS host interop workload exercising `define-class`,
;;; `.prop` (`js-ref`), `(set! obj.prop v)`, `obj.method(...)`, and `#{...}` objects
;;; against a plain-JS Canvas 2D host mock.

(import (scheme base)
        (scheme-js interop))

(define-class <SceneNode>
  SceneNode
  scene-node?
  (fields (x scene-node-x set-scene-node-x!)
          (y scene-node-y set-scene-node-y!))
  (constructor (x y)
    (set! this.x x)
    (set! this.y y))
  (methods
    (translate (dx dy)
      (set! this.x (modulo (+ this.x dx) 1024))
      (set! this.y (modulo (+ this.y dy) 768)))))

(define-class <SpriteNode> <SceneNode>
  SpriteNode
  sprite-node?
  (fields (vx sprite-vx)
          (vy sprite-vy)
          (w sprite-w)
          (h sprite-h))
  (constructor (x y vx vy w h)
    (set! this.x x)
    (set! this.y y)
    (set! this.vx vx)
    (set! this.vy vy)
    (set! this.w w)
    (set! this.h h))
  (methods
    (step ()
      (this.translate this.vx this.vy))))

(define (make-nodes count)
  (let ((vec (make-vector count)))
    (let loop ((i 0))
      (when (< i count)
        (vector-set! vec i (SpriteNode (* i 17) (* i 13)
                                       (+ 3 (modulo i 5))
                                       (+ 2 (modulo i 7))
                                       (+ 12 (modulo i 4))
                                       (+ 10 (modulo i 3))))
        (loop (+ i 1))))
    vec))

(define (run-host-benchmark ctx frames)
  (let* ((node-count 24)
         (nodes (make-nodes node-count)))
    (let frame-loop ((f 0))
      (when (< f frames)
        (ctx.save)
        (let node-loop ((i 0))
          (when (< i node-count)
            (let ((node (vector-ref nodes i)))
              (node.step)
              (ctx.applyStyle #{(fill (if (even? i) "#38bdf8" "#a78bfa"))
                                (alpha (+ 1 (modulo i 2)))})
              (ctx.fillRect node.x node.y node.w node.h))
            (node-loop (+ i 1))))
        (ctx.restore)
        (frame-loop (+ f 1))))
    (ctx.score)))
