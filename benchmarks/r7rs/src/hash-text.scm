;;; HASH-TEXT -- SRFI 125 hash tables keyed by symbols (`eq?`), strings
;;; (`string=?`) and lists (`equal?`), SRFI 152 string operations, and N-ary
;;; `string-append`.
;;;
;;; One of the suite's modern programs, written for Scheme-JS
;;; (benchmarks/modern/hash_text.scm) in the idioms R7RS and its SRFIs added,
;;; and put in the suite's form here: it reads its size and expected result as
;;; the others do, and run-r7rs-benchmark times and checks it. What R7RS-small
;;; lacks -- SRFI 1's iota, SRFI 125's hash tables, SRFI 128's comparators,
;;; and SRFI 152's string-split, string-join, string-contains and
;;; string-prefix? -- each Scheme's glue gives (glue/hash-text/).

(import (scheme base) (scheme read) (scheme write) (scheme time))

(define sym-keys '(alpha beta gamma delta epsilon zeta eta theta))
(define str-keys '("user" "item" "price" "qty" "tag" "note" "code" "kind"))

(define (build-tables)
  (let ((t-sym (make-hash-table (make-eq-comparator)))
        (t-str (make-hash-table (make-comparator string? string=? string<? string-hash)))
        (t-ast (make-hash-table (make-default-comparator))))
    (for-each (lambda (s i) (hash-table-set! t-sym s (+ i 10)))
              sym-keys (iota (length sym-keys)))
    (for-each (lambda (k i) (hash-table-set! t-str k (* (+ i 1) 7)))
              str-keys (iota (length str-keys)))
    (for-each (lambda (i) (hash-table-set! t-ast (list 'node i (even? i)) (* i 11)))
              (iota 16))
    (values t-sym t-str t-ast)))

(define (format-record sym str val)
  (string-append "{\"k\":\"" (symbol->string sym) "\",\"f\":\"" str "\",\"v\":" (number->string val) "}"))

(define (hash-text n)
  (let-values (((t-sym t-str t-ast) (build-tables)))
    (let ((sym-vec (list->vector sym-keys))
          (str-vec (list->vector str-keys))
          (sample-line "alpha:beta:gamma:delta:item:code"))
      (let loop ((i 0) (acc 0))
        (if (= i n)
            acc
            (let* ((si (modulo i 8))
                   (sym (vector-ref sym-vec si))
                   (str (vector-ref str-vec (modulo (+ i 3) 8)))
                   (a (hash-table-ref/default t-sym sym 0))
                   (b (hash-table-ref/default t-str str 0))
                   (c (hash-table-ref/default t-ast (list 'node (modulo i 16) (even? i)) 0))
                   (json (format-record sym str (+ a b c)))
                   (parts (string-split sample-line ":"))
                   (joined (string-join parts "/"))
                   (hit? (and (string-contains json "\"f\":\"")
                              (string-prefix? "alpha" joined))))
              (loop (+ i 1)
                    (modulo (+ acc a b c (string-length json) (if hit? 1 0))
                            1000000007))))))))

(define (run-benchmark)
  (let* ((count (read))
         (input1 (read))
         (output (read))
         (s2 (number->string count))
         (s1 (number->string input1))
         (name "hash-text"))
    (run-r7rs-benchmark
     (string-append name ":" s1 ":" s2)
     count
     (lambda () (hash-text (hide count input1)))
     (lambda (result) (equal? result output)))))
