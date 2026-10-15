;; Assigning what a closed library or program imported
;;
;; A library, a program that begins with import declarations, and an
;; environment `environment` makes are closed: what one imports is the binding
;; of the library it came from, which the compiler may take for a constant
;; there, so assigning it is an error when the assignment is expanded (R7RS
;; 5.6.1 calls it an error; Racket and Chez refuse it as this does). A
;; definition of the unit's own of a name makes the name its own, to assign as
;; it likes. A program that begins with no import declarations shares its
;; environment and stays open, as at the REPL: this file is one.

(define-library (closed-world assigns-own)
  (import (scheme base))
  (export bump!)
  (begin
    (define counter 0)
    (define (bump!) (set! counter (+ counter 1)) counter)))

(define-library (closed-world defines-over-import)
  (import (scheme base))
  (export bump-car!)
  (begin
    (define car 0)
    (define (bump-car!) (set! car (+ car 1)) car)))

(define-library (closed-world shares-value)
  (import (scheme base))
  (export shared-value read-shared-value)
  (begin
    (define shared-value 1)
    (define (read-shared-value) shared-value)))

(test-group "a closed unit may not assign what it imports"
  (test-error "a library assigning an imported procedure is refused when its body is expanded" "it is imported"
              (eval '(define-library (closed-world assigns-import)
                       (import (scheme base))
                       (export try)
                       (begin (define (try) (set! car cdr))))
                    (interaction-environment)))
  (test-error "an environment `environment` made" "it is imported"
              (eval '(set! car cdr) (environment '(scheme base))))
  (test-error "inside a procedure as well, when it is defined rather than called" "it is imported"
              (eval '(define (f) (set! car cdr)) (environment '(scheme base)))))

(test-group "what a closed unit defines is its own to assign"
  (test "a library's own variable" 1
        ((eval 'bump! (environment '(closed-world assigns-own)))))
  (test "a name it imported and then defined itself" 1
        ((eval 'bump-car! (environment '(closed-world defines-over-import)))))
  (test "an environment's own definition of a name it imported" 'mine
        (let ((env (environment '(scheme base))))
          (eval '(define cadr 'first) env)
          (eval '(set! cadr 'mine) env)
          (eval 'cadr env))))

(import (closed-world shares-value))
(set! shared-value 2)

(test-group "an open program assigns what it imports"
  (test "its own binding changes" 2 shared-value)
  (test "and the library's does not: an import is the importer's copy" 1 (read-shared-value)))
