;; (scheme lazy) library
;;
;; R7RS / SRFI 45 lazy evaluation (delay / delay-force / force / make-promise).
;;
;; Promises are disjoint `<promise>` records holding a mutable pair box
;; `(tag . payload)`:
;; - `'done`: cached forced result in `payload`
;; - `'value`: delayed expression thunk returning a value (`delay`)
;; - `'lazy`: delayed tail expression thunk returning a promise (`delay-force`)
;;
;; Iterative `force` re-links intermediate boxes onto a single shared cell so
;; chains of `delay-force` run in O(1) stack and O(1) live heap space while
;; preserving shared memoization across aliases and re-entrant forces.

;; =============================================================================
;; Promise Representation
;; =============================================================================

(define-record-type <promise>
  (%make-promise box)
  promise?
  (box promise-box promise-set-box!))

;; /**
;;  * Coerces an object to a promise (R7RS 4.2.5): returns `obj` unchanged if it
;;  * is already a promise, or an already-forced promise wrapping `obj`.
;;  * @param {*} obj - Value or existing promise.
;;  * @returns {<promise>}
;;  */
(define (make-promise obj)
  (if (promise? obj)
      obj
      (%make-promise (cons 'done obj))))

;; =============================================================================
;; Forcing Promises
;; =============================================================================

;; /**
;;  * Forces a promise to its value, caching the result (R7RS 4.2.5 / SRFI 45).
;;  * Re-links `delay-force` promises iteratively so chains execute in O(1)
;;  * stack and heap space.
;;  * @param {<promise>} promise - Promise to force.
;;  * @returns {*} The forced value.
;;  */
(define (force promise)
  (unless (promise? promise)
    (error "force: expected promise" promise))
  (let loop ((p promise))
    (let* ((content (promise-box p))
           (state (car content)))
      (cond
        ((eq? state 'done) (cdr content))
        ((eq? state 'value)
         (let* ((v ((cdr content)))
                (curr (promise-box p)))
           (if (eq? (car curr) 'done)
               (cdr curr)
               (begin
                 (set-car! curr 'done)
                 (set-cdr! curr v)
                 v))))
        (else
         (let* ((p* ((cdr content)))
                (curr (promise-box p)))
           (cond
             ((eq? (car curr) 'done) (cdr curr))
             ((not (promise? p*))
              (set-car! curr 'done)
              (set-cdr! curr p*)
              p*)
             (else
              (let ((box* (promise-box p*)))
                (unless (eq? curr box*)
                  (set-car! curr (car box*))
                  (set-cdr! curr (cdr box*))
                  (promise-set-box! p* curr))
                (loop p))))))))))
