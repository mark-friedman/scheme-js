;; js_opaque_tests.scm -- a Scheme value through JavaScript unchanged, in either
;; tier.
;;
;; The boundary converts a Scheme value for JavaScript: a string crosses as its
;; characters, an exact integer past 2^53 cannot cross, an inexact integer
;; comes back exact (docs/Interoperability.md). `(js-opaque x)` wraps a value
;; so that JavaScript holds an object it can only pass back, and wherever a
;; value enters Scheme -- a JavaScript function's result, a property read, an
;; argument to a Scheme procedure JavaScript calls, a deep conversion -- the
;; wrapper comes off, and Scheme has `x` itself again. The file runs twice,
;; interpreted and with the tier attached (tests/run_tiered_scheme_tests_lib.js),
;; each procedure called twice before it is tested, since the tier compiles a
;; procedure on its second call.

;; /**
;;  * What JavaScript's identity function gives back for a value.
;;  * @param {*} x - The value.
;;  * @returns {*}
;;  */
(define (through-javascript x) ((js-eval "(w) => w") x))

;; /**
;;  * A value stored in a JavaScript `Map` and read back.
;;  * @param {*} x - The value.
;;  * @returns {*}
;;  */
(define (through-a-map x)
  (let ((m (js-new (js-eval "Map"))))
    (js-invoke m "set" "k" x)
    (js-invoke m "get" "k")))

(through-javascript 1)
(through-javascript 1)
(through-a-map 1)
(through-a-map 1)

(define text (string-copy "abc"))
(define kept (through-a-map (js-opaque text)))
(string-set! text 0 #\z)

(test-group "js-opaque"
  (test "without it, a string comes back as another string" #f (eq? text (through-javascript text)))
  (test "through a Map, the same string" #t (eq? kept text))
  (test "with the change made to it since" "zbc" kept)
  (test "through a function, the same string" #t (eq? text (through-javascript (js-opaque text))))
  (test "an exact integer past 2^53" #t (eqv? (expt 2 60) (through-javascript (js-opaque (expt 2 60)))))
  (test "an inexact integer stays inexact" '(4. #f)
        (let ((x (through-javascript (js-opaque 4.)))) (list x (exact? x))))
  (test "a character" #\a (through-javascript (js-opaque #\a)))
  (test "a property read" #t
        (let ((o (js-obj))) (js-set! o "p" (js-opaque text)) (eq? text (js-ref o "p"))))
  (test "an argument to a Scheme procedure JavaScript calls" #t
        ((js-eval "(f, w) => f(w)") (lambda (x) (eq? x text)) (js-opaque text)))
  (test "a deep conversion of an array holding one" #t
        (eq? text (vector-ref (js->scheme-deep ((js-eval "(w) => [w]") (js-opaque text))) 0)))
  (test "JavaScript sees an object" "object" ((js-eval "(w) => typeof w") (js-opaque text)))
  (test "js-opaque? tells one" '(#t #f) (list (js-opaque? (js-opaque 1)) (js-opaque? 1))))
