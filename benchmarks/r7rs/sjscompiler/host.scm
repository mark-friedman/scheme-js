;;; host.scm -- what the Scheme-JS compiler takes from its host, for a program
;;; every R7RS Scheme can run.
;;;
;;; The compiler imports these from `(scheme-js compiler host)` and
;;; `(scheme-js interop)`, which are JavaScript (src/compiler/host.js and the
;;; interop primitives). The benchmark runs the passes that turn a lambda into
;;; JavaScript text, and those use two things of the host's: weak tables, and
;;; reading a property of a JavaScript object.

;; ---------------------------------------------------------------------------
;; Weak tables
;; ---------------------------------------------------------------------------
;;
;; In Scheme-JS a weak table is a JavaScript `WeakMap`, keyed by identity and
;; holding no key alive. R7RS-small has no table keyed by identity, and no
;; portable Scheme can hash an object by its identity, so here a table is an
;; association list searched with `assq`. Most of the tables are made for one
;; lambda's compiling and are small. The few the compiler keeps for the whole
;; run hold entries keyed by a lambda's IR, which in Scheme-JS fall away once
;; the lambda is compiled and nothing holds its IR; here they are started afresh
;; before each lambda (`start-tables!`), which no answer of the compiler can
;; tell apart, and which keeps a search from passing every lambda compiled
;; before.

;; /**
;;  * A new, empty table.
;;  * @returns {pair}
;;  */
(define (make-weak-table) (list 'weak-table))

;; /**
;;  * What a table holds for a key, or #f, as `weak-table-ref` answers in
;;  * src/compiler/host.js.
;;  * @param {pair} table - The table.
;;  * @param {*} key - The key, compared with `eq?`.
;;  * @returns {*}
;;  */
(define (weak-table-ref table key)
  (let ((entry (assq key (cdr table))))
    (if entry (cdr entry) #f)))

;; /**
;;  * Makes a table hold a value for a key.
;;  * @param {pair} table - The table.
;;  * @param {*} key - The key, compared with `eq?`.
;;  * @param {*} value - The value.
;;  */
(define (weak-table-set! table key value)
  (let ((entry (assq key (cdr table))))
    (if entry
        (set-cdr! entry value)
        (set-cdr! table (cons (cons key value) (cdr table))))))

;; ---------------------------------------------------------------------------
;; JavaScript objects
;; ---------------------------------------------------------------------------
;;
;; The passes read a property of two kinds of JavaScript object: the source
;; span the reader keeps on a core form, and the environment of a library whose
;; own binding a form names. Neither is here: the corpus is data, read with no
;; spans, and none of its lambdas names a library's own binding. So every
;; property read is undefined, as a property a JavaScript object lacks is.

;; The value a property read gives here: one no other value is `eq?` to.
(define undefined-property (list 'undefined))

;; /**
;;  * A JavaScript object's property: undefined, since there are none.
;;  * @param {*} object - The object.
;;  * @param {string} key - The property.
;;  * @returns {*}
;;  */
(define (js-ref object key) undefined-property)

;; /**
;;  * Whether a value is JavaScript's `undefined`.
;;  * @param {*} x - The value.
;;  * @returns {boolean}
;;  */
(define (js-undefined? x) (eq? x undefined-property))

;; /**
;;  * Whether a value is JavaScript's `null`, which nothing here is.
;;  * @param {*} x - The value.
;;  * @returns {boolean}
;;  */
(define (js-null? x) #f)

;; /**
;;  * Sets a JavaScript object's property. Never called here: the compiler sets
;;  * only a span it has read, and every property read here is undefined.
;;  * @param {*} object - The object.
;;  * @param {string} key - The property.
;;  * @param {*} value - The value.
;;  */
(define (js-set! object key value) #f)
