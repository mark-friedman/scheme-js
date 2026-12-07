/**
 * @fileoverview Programs compiled ahead of time, run with no interpreter.
 *
 * `node repl.js --build PROGRAM -o OUTPUT` compiles every form a program
 * runs, and every form of each library it uses that runs as the library
 * loads, keeps what the program reaches, and writes it with the runtime as
 * one ES module (scripts/lib/ahead.scm, src/packaging/ahead_bundle.js), which
 * `node OUTPUT` runs with no interpreter, expander, reader or library system.
 * These build programs with the CLI and run them as a user would, and check
 * what they print -- the interpreter's answers, which each was checked
 * against -- and that a program that could not run so is refused, by the
 * name of what it reaches. Only Node can run the build.
 */

import fs from 'fs';
import os from 'os';
import path from 'path';
import { fileURLToPath } from 'url';
import { execFileSync, spawnSync } from 'child_process';
import { assert } from '../harness/helpers.js';

const ROOT = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..', '..');

/**
 * Builds a program ahead of time with the CLI.
 * @param {string} dir - Where to write the program and the module.
 * @param {string} name - The program's name.
 * @param {string} source - Its text.
 * @returns {{file: (string|null), refusals: string[]}} The module's file, or
 *   null and why the build refused the program.
 */
function build(dir, name, source) {
  const program = path.join(dir, `${name}.scm`);
  const output = path.join(dir, `${name}.mjs`);
  fs.writeFileSync(program, source);
  try {
    execFileSync(process.execPath, [path.join(ROOT, 'repl.js'), '--build', program, '-o', output],
      { cwd: dir, stdio: ['ignore', 'pipe', 'pipe'] });
    return { file: output, refusals: [] };
  } catch (e) {
    return { file: null, refusals: e.stderr.toString().trim().split('\n') };
  }
}

/**
 * Runs a program built ahead of time, as `node OUTPUT`.
 * @param {string} file - The module.
 * @param {string} [input] - What is piped to its standard input.
 * @returns {Array<string|number>} What it wrote to standard output, less its
 *   last newline, and to standard error, and its exit status.
 */
function run(file, input = '') {
  const ran = spawnSync(process.execPath, [file], { encoding: 'utf8', input });
  return [ran.stdout.replace(/\n$/, ''), ran.stderr, ran.status];
}

// A program that reads an imported primitive, through a procedure of its own
// and one its code made, and then defines the name itself.
const REDEFINES = `(import (scheme base) (scheme write))
(define (first l) (car l))
(define (make) (lambda (l) (car l)))
(define g (make))
(define (use f) (let loop ((i 0) (acc '())) (if (< i 3) (loop (+ i 1) (cons (f '(1 2)) acc)) acc)))
(write (list (use first) (use g)))
(newline)
(define (car x) 'mine)
(write (list (first '(1 2)) (g '(1 2)) (use first) (use g) ((make) '(1 2))))
(newline)`;

// Small procedures a program defines, which a call is written as the body of
// where the program defines the procedure once and assigns it nowhere
// (src/compiler/cp0.scm): `first-of`, `twice` and `quad`, and `twice` again
// inside `quad`'s copy; not `second-of`, which `swap!` assigns, nor
// `third-of`, defined twice. Each call answers with the procedure its
// variable holds when it is made, and an error inside a copy is the error
// the procedure raises.
export const SMALL_PROCEDURES = `(import (scheme base) (scheme write))
(define (first-of l) (car l))
(define (second-of l) (car (cdr l)))
(define (third-of l) (car (cddr l)))
(define (twice x) (* 2 x))
(define (quad x) (twice (twice x)))
(define (use l) (list (first-of l) (second-of l) (third-of l) (quad (first-of l))))
(define (swap!) (set! second-of (lambda (l) 'assigned)))
(define (first-of-anything x) (guard (e (#t (error-object-message e))) (first-of x)))
(write (list (use '(1 2 3)) (first-of-anything 5)))
(define (third-of l) 'redefined)
(swap!)
(write (use '(1 2 3)))
(newline)`;

// The imported primitives a closed program's code expands inline: `+` and
// `/` in ordinary code, `+` and `<` in a loop on raw doubles (`sumfp`'s
// shape), `null?` and `car` of a rest list, and `cadr`, which the program
// defines itself.
const PRIMITIVES = `(import (scheme base) (scheme write))
(define (sum-to n) (let loop ((i 0.) (acc 0.)) (if (< i n) (loop (+ i 1.) (+ acc i)) acc)))
(define (firsts . xs) (if (null? xs) '() (list (car xs) (car (cdr xs)))))
(define (cadr x) 'own)
(write (list (+ 7 8) (/ 1 2) (sum-to 10001.) (firsts 'a 'b) (length '(1 2 3)) (cadr '(1 2))))
(newline)`;

// It reads `map` as it imported it, before defining its own, as the
// interpreter lets a program do.
const DATA = `(import (scheme base) (scheme write) (prefix (scheme cxr) c:)
        (rename (only (scheme base) car) (car first)))
(define-record-type point (make-point x y) point? (x point-x set-point-x!) (y point-y))
(define-syntax swap!
  (syntax-rules () ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp)))))
(begin (define a 1) (define b 2))
(swap! a b)
(define p (make-point 3 4))
(set-point-x! p 10)
(define-values (q r) (floor/ 17 5))
(define v (make-vector 3 0))
(let loop ((i 0)) (when (< i 3) (vector-set! v i (* i i)) (loop (+ i 1))))
(define level (make-parameter 10 (lambda (x) (* x 2))))
(define (never-called) (dynamic-wind (lambda () 1) (lambda () 2) (lambda () 3)))
(define first-map map)
(define (map f l) 'mine)
(write (list a b (point? p) (point-x p) (point-y p) (assq 'two '((one . 1) (two . 2))) q r v
             (first-map car '((1) (2))) (map 1 2)
             (first '(9 8)) (c:caddr '(1 2 3)) (string-upcase "abc") (level)
             (call-with-values (lambda () (values 1 2 3)) list) (apply + 1 2 '(3 4))
             (inexact 1/3) (expt 2 100)))
(newline)
(display (vector-map (lambda (x) (+ x 1)) #(1 2 3)))
`;

const CONTINUATIONS = `(import (scheme base) (scheme write))
(define (find-first pred items)
  (call/cc (lambda (return) (for-each (lambda (x) (if (pred x) (return x))) items) #f)))
(define saved #f)
(define (capture-and-return x) (+ x (call/cc (lambda (k) (set! saved k) 0))))
(define (re-enter)
  (let ((count 0) (results '()))
    (let ((r (capture-and-return 10)))
      (set! results (cons r results))
      (set! count (+ count 1))
      (if (< count 3) (saved count) (reverse results)))))
(define (deep n) (if (= n 0) 0 (+ 1 (deep (- n 1)))))
(define deep-k #f)
(define (deep-save n) (if (= n 0) (call/cc (lambda (k) (set! deep-k k) 0)) (+ 1 (deep-save (- n 1)))))
(define (deep-reenter)
  (let ((runs 0))
    (let ((r (deep-save 20000)))
      (set! runs (+ runs 1))
      (if (< runs 3) (deep-k runs) (list r runs)))))
(write (list (find-first even? '(1 3 4 5)) (re-enter) (deep 100000) (deep-reenter)))
`;

// JavaScript interop, a class, a promise and the command line: primitives that
// need nothing of the interpreter, and a Scheme procedure JavaScript calls
// back, which runs on the driver.
const INTEROP = `(import (scheme base) (scheme write) (scheme process-context) (scheme-js interop)
        (scheme-js promise))
(define-class <Point> Point point? (fields (x point-x point-x-set!) (y point-y)) (methods))
(define p (Point 3 4))
(point-x-set! p 30)
(define obj (js-obj "name" "scheme" "size" 3))
(js-set! obj "size" 4)
(define squares (js-invoke (js-eval "[1, 2, 3]") "map" (lambda (x . rest) (* x x))))
(write (list (point? p) (point-x p) (point-y p) (js-ref obj "name") (js-ref obj "size")
             (vector->list squares) (js-typeof obj) (js-promise? (js-promise-resolve 1))
             (string? (car (command-line)))))
`;

// `read`, whose reader is a library the library system's seed loads for
// itself: compiled with the program instead.
const READS = `(import (scheme base) (scheme read) (scheme write))
(define port (open-input-string "(1 (2 . 3) #(4 \\"five\\") six) 7"))
(define first (read port))
(define second (read port))
(write (list first second (eof-object? (read port)) (read)))
`;

// A class whose constructor and methods read `this`, the receiver JavaScript
// calls them with.
const CLASSES = `(import (scheme base) (scheme write) (scheme-js interop))
(define-class <Counter> Counter counter?
  (fields (count counter-count counter-count-set!))
  (constructor (start) (set! this.count start))
  (methods
    (bump! (by) (counter-count-set! this (+ this.count by)) this.count)))
(define c (Counter 10))
(c.bump! 5)
(write (list (counter? c) (counter-count c) (c.bump! 1)))
`;

// `dynamic-wind`, which the runtime keeps a wind list for ahead of time, and
// `parameterize` over it: on returning, on an escape and on re-entering.
const WINDS = `(import (scheme base) (scheme write))
(define log '())
(define (note x) (set! log (cons x log)))
(define r (dynamic-wind (lambda () (note 'in)) (lambda () (note 'body) 42) (lambda () (note 'out))))
(define escaped
  (call/cc (lambda (k)
             (dynamic-wind (lambda () (note 'in2))
                           (lambda () (k 'escaped) (note 'not-here))
                           (lambda () (note 'out2))))))
(define two (call-with-values (lambda () (dynamic-wind (lambda () #f) (lambda () (values 1 2)) (lambda () #f))) list))
(define reenter #f)
(define count 0)
(define (once-more)
  (dynamic-wind (lambda () (note 'in3))
                (lambda () (call/cc (lambda (k) (set! reenter k))) (set! count (+ count 1)))
                (lambda () (note 'out3)))
  (if (< count 2) (reenter #f)))
(once-more)
(define p (make-parameter 1))
(define seen (parameterize ((p 2)) (p)))
(define after-p (p))
(define escaped-p (call/cc (lambda (k) (parameterize ((p 3)) (k (p))))))
(define out (open-output-string))
(parameterize ((current-output-port out)) (display "captured"))
(write (list r escaped two count seen after-p escaped-p (p) (get-output-string out) (reverse log)))
`;

// Exception handlers, which the runtime keeps a list of ahead of time: what
// guard catches -- a raise, an error, a primitive's error -- re-raising,
// a continuable raise and a handler's return, the extents a raise leaves, and
// errors and escapes in and out of a procedure JavaScript calls back.
const HANDLERS = `(import (scheme base) (scheme write) (scheme-js interop))
(define log '())
(define (note x) (set! log (cons x log)))
(define (out-of-range v) (guard (e ((error-object? e) 'caught-primitive)) (vector-ref v 5)))
(write (list
  (guard (e ((symbol? e) (list 'symbol e))) (raise 'boom))
  (guard (e ((error-object? e) (list (error-object-message e) (error-object-irritants e))))
    (error "bad thing:" 1 2))
  (out-of-range (vector 1 2))
  (guard (e ((error-object? e) 'car-error)) (car 1))
  (guard (e ((string? e) 'outer)) (guard (e2 ((number? e2) 'inner)) (raise "s")))
  (with-exception-handler (lambda (c) (* c 10)) (lambda () (+ (raise-continuable 1) (raise-continuable 2))))
  (guard (e (#t (error-object-message e)))
    (with-exception-handler (lambda (c) 'returned) (lambda () (raise 'nc))))
  (guard (e (#t (list 'outer-got e)))
    (with-exception-handler (lambda (c) (raise (list 'wrapped c))) (lambda () (raise 'x))))
  (begin (guard (e (#t (note (list 'clause e))))
           (dynamic-wind (lambda () (note 'in)) (lambda () (raise 'boom)) (lambda () (note 'out))))
         'wound)
  (with-exception-handler (lambda (c) (note (list 'handler c)) 5)
    (lambda () (dynamic-wind (lambda () (note 'in2)) (lambda () (+ 1 (raise-continuable 'x))) (lambda () (note 'out2)))))
  (guard (e (#t 'handled-again)) (raise 'after-all-that))
  (guard (e ((error-object? e) 'caught-from-a-callback))
    (js-invoke (vector 1 2) "forEach" (lambda (x . rest) (car x))))
  (js-invoke (vector 1 2) "map" (lambda (x . rest) (guard (e (#t 'inside)) (car x))))
  (guard (e (#t (list 'escaped e))) (js-invoke (vector 1 2) "forEach" (lambda (x . rest) (raise 'oops))))
  (call/cc (lambda (k) (js-invoke (vector 1 2) "forEach" (lambda (x . rest) (k 'left))) 'not-left))))
(write (reverse log))
`;

// Continuations used only to escape, which the compiler makes regions rather
// than captures (src/compiler/escape.scm): from the region's body, handed on
// through procedures of the program's as fibc hands them, from depth and from
// beneath frames moved to the heap, out of winds and handlers entered inside
// the region, through guard, from a JavaScript callback, after the region was
// re-entered by a continuation captured inside it, and to an outer region.
const ESCAPES = `(import (scheme base) (scheme write) (scheme-js interop))
(define (first-even items)
  (call/cc (lambda (return) (for-each (lambda (x) (if (even? x) (return x))) items) #f)))
(define (addc x y k) (if (zero? y) (k x) (addc (+ x 1) (- y 1) k)))
(define (fibc x c)
  (if (zero? x) (c 0)
      (if (zero? (- x 1)) (c 1)
          (addc (call/cc (lambda (c) (fibc (- x 1) c))) (call/cc (lambda (c) (fibc (- x 2) c))) c))))
(define (walk tree found)
  (cond ((pair? tree) (walk (car tree) found) (walk (cdr tree) found))
        ((eq? tree 'stop) (found 'found))
        (else #f)))
(define (search tree) (call/cc (lambda (k) (walk tree k) 'none)))
(define (deep-tree n) (let loop ((i 0) (tree (list 'stop))) (if (= i n) tree (loop (+ i 1) (cons tree '())))))
(define log '())
(define (note! x) (set! log (cons x log)))
(define (escape-from-continuable)
  (call/cc (lambda (k)
             (with-exception-handler
              (lambda (e) (k (list 'escaped e)))
              (lambda () (dynamic-wind (lambda () (note! 'in)) (lambda () (raise-continuable 'x)) (lambda () (note! 'out))))))))
(define p (make-parameter 1))
(define (escape-from-parameterize) (let ((inside (call/cc (lambda (k) (parameterize ((p 3)) (k (p))))))) (list inside (p))))
(define (deep-guard n) (if (= n 0) (guard (e ((symbol? e) 0)) (raise 'bottom)) (+ 1 (deep-guard (- n 1)))))
(define (raise-from-depth n)
  (define (down i) (if (= i 0) (raise 'deep) (+ 1 (down (- i 1)))))
  (guard (e ((symbol? e) (list 'caught e))) (down n)))
(define saved #f)
(define (reentered-region)
  (let ((count 0) (results '()))
    (let ((r (call/cc (lambda (k)
                        (let ((v (call/cc (lambda (c) (set! saved c) 0))))
                          (if (= v 2) (k 'escaped-after-reentry) (+ v 10)))))))
      (set! results (cons r results))
      (set! count (+ count 1))
      (if (< count 3) (saved count) (reverse results)))))
(define (outer-from-inner x) (+ x (call/cc (lambda (outer) (+ 1 (call/cc (lambda (inner) (outer 5))))))))
(define (spin n) (call/cc (lambda (k) (if (= n 0) 'spun (spin (- n 1))))))
(write (list (first-even '(1 3 4 5)) (first-even '(1 3)) (fibc 15 (lambda (n) n))
             (search (deep-tree 100)) (search (deep-tree 50000)) (escape-from-continuable)
             (escape-from-parameterize) (deep-guard 30000) (raise-from-depth 30000)
             (guard (e (#t (list 'escaped e))) (js-invoke (vector 1 2) "forEach" (lambda (x . rest) (raise 'oops))))
             (reentered-region) (outer-from-inner 10) (spin 100000)
             (call-with-values (lambda () (call/cc (lambda (k) (k 1 2)))) list)))
(write (reverse log))
`;

const RAISES = `(import (scheme base) (scheme write))
(display "before")
(newline)
(error "something went wrong:" 42)
(display "after")
`;

// Files in a program's directory named like files the system's libraries
// include -- not Scheme, but for `list.scm`, the include of a library of the
// program's own beside it -- which the build looks in first for libraries.
const BESIDE = {
  'list.scm': '(define (tally xs) (length xs))\n',
  'core.scm': '(this is not the core library\n',
  'numbers.scm': '(this is not the numbers library\n',
  'tools.sld': '(define-library (my tools) (export tally) (import (scheme base)) (include "list.scm"))\n'
};

/**
 * Runs the tests.
 * @param {Object} logger - Test logger.
 * @returns {Promise<void>}
 */
// Calls of library procedures that the compiler rewrites as the procedures'
// own code where the program imports them (src/compiler/cp0.scm): `map`,
// `for-each`, SRFI 1's `filter`, `filter-map`, `any`, `every` and `fold`, and
// SRFI 133's `vector-fold`, given a lambda written in place, and the
// compositions of `car` and `cdr`. Each call is made as written, rewritten,
// and through a variable, which is not, and the two compared (`same`): for
// lists empty, proper, improper and not lists at all, the procedure's effects
// in order (`logged`), and a continuation captured in the lambda re-entered
// (`reentered`); `any` and `every` call the lambda last in tail position.
// The answers, or (differs rewritten library). Exported for the CLI's tests,
// which run it with the tier.
export const LIBRARY_REWRITES = `(import (scheme base) (scheme write) (scheme cxr) (srfi 1) (srfi 133))
(define (outcome thunk)
  (guard (e ((error-object? e) (list 'error (error-object-message e) (error-object-irritants e))))
    (thunk)))
(define log '())
(define (note! x) (set! log (cons x log)) x)
(define (logged thunk) (set! log '()) (let ((r (outcome thunk))) (list r (reverse log))))
(define k #f)
(define (mark x) (if (eqv? x 2) (call/cc (lambda (c) (set! k c) x)) x))
(define (reentered thunk)
  (let ((n 0) (results '()))
    (let ((r (thunk)))
      (set! results (cons r results))
      (set! n (+ n 1))
      (if (< n 3) (k (* n 10)) (reverse results)))))
(define (compared run a b)
  (let ((rewritten (run a)) (library (run b)))
    (if (equal? rewritten library) rewritten (list 'differs rewritten library))))
(define-syntax same
  (syntax-rules ()
    ((_ run (proc arg ...))
     (compared run (lambda () (proc arg ...)) (lambda () (let ((p proc)) (p arg ...)))))))
(define lists (list '() '(1 2 3) (list 1 #f 3) '(1 2 . 3) '(1 . 2) 5 "abc"))
(define vectors (list #() #(1 2 3) '(1 2) 5))
(define (each items f) (let loop ((items items) (acc '())) (if (null? items) (reverse acc) (loop (cdr items) (cons (f (car items)) acc)))))
(define (deep-every n) (every (lambda (x) (if (= n 0) 'bottom (deep-every (- n 1)))) '(1)))
(define (deep-any n) (any (lambda (x) (if (= n 0) 'bottom (deep-any (- n 1)))) '(0 1)))
(write (each lists (lambda (l) (same logged (map (lambda (x) (note! x) (if x (* x 10) 'no)) l)))))
(newline)
(write (each lists (lambda (l) (same logged (for-each (lambda (x) (note! x)) l)))))
(newline)
(write (each lists (lambda (l) (same logged (filter (lambda (x) (note! x) (and x (odd? x))) l)))))
(newline)
(write (each lists (lambda (l) (same logged (filter-map (lambda (x) (note! x) (and x (odd? x) (* x 2))) l)))))
(newline)
(write (each lists (lambda (l) (same logged (any (lambda (x) (note! x) (and x (> x 1) x)) l)))))
(newline)
(write (each lists (lambda (l) (same logged (every (lambda (x) (note! x) (and x (< x 3) x)) l)))))
(newline)
(write (each lists (lambda (l) (same logged (fold (lambda (x acc) (note! x) (cons x acc)) '() l)))))
(newline)
(write (each vectors (lambda (v) (same logged (vector-fold (lambda (acc x) (note! x) (+ acc x)) 0 v)))))
(newline)
(write (each lists (lambda (l) (list (same outcome (cadr l)) (same outcome (cddr l)) (same outcome (caddr l))))))
(newline)
(write (list (same reentered (map (lambda (x) (mark x)) '(1 2 3)))
             (same reentered (filter-map (lambda (x) (mark x)) '(1 2 3)))
             (same reentered (fold (lambda (x acc) (cons (mark x) acc)) '() '(1 2 3)))
             (same reentered (any (lambda (x) (and (> (mark x) 5) x)) '(1 2 3)))
             (same reentered (every (lambda (x) (< (mark x) 5)) '(1 2 3)))))
(newline)
(write (list (map (lambda (t) (t)) (map (lambda (x) (lambda () x)) '(1 2 3)))
             (deep-every 100000) (deep-any 100000)))
(newline)
(define (odds l) (filter (lambda (x) (odd? x)) l))
(define (second l) (cadr l))
(write (list (odds '(1 2 3)) (second '(1 2 3)) (map second '((4 5 6)))))`;

// What it prints.
export const LIBRARY_REWRITES_OUTPUT = [
  "((() ()) ((10 20 30) (1 2 3)) ((10 no 30) (1 #f 3)) ((error \"cdr: expected pair at argument 1, got number\" (3)) (1 2)) ((error \"cdr: expected pair at argument 1, got number\" (2)) (1)) ((error \"map: expected list\" (5)) ()) ((error \"map: expected list\" (\"abc\")) ()))",
  "((undefined ()) (undefined (1 2 3)) (undefined (1 #f 3)) ((error \"car: expected pair at argument 1, got number\" (3)) (1 2)) ((error \"car: expected pair at argument 1, got number\" (2)) (1)) ((error \"for-each: expected list\" (5)) ()) ((error \"for-each: expected list\" (\"abc\")) ()))",
  "((() ()) ((1 3) (1 2 3)) ((1 3) (1 #f 3)) ((1) (1 2)) ((1) (1)) (() ()) (() ()))",
  "((() ()) ((2 6) (1 2 3)) ((2 6) (1 #f 3)) ((2) (1 2)) ((2) (1)) (() ()) (() ()))",
  "((#f ()) (2 (1 2)) (3 (1 #f 3)) (2 (1 2)) (#f (1)) (#f ()) (#f ()))",
  "((#t ()) (#f (1 2 3)) (#f (1 #f)) (2 (1 2)) (1 (1)) (#t ()) (#t ()))",
  "((() ()) ((3 2 1) (1 2 3)) ((3 #f 1) (1 #f 3)) ((2 1) (1 2)) ((1) (1)) (() ()) (() ()))",
  "((0 ()) (6 (1 2 3)) ((error \"vector-fold: expected a vector\" ((1 2))) ()) ((error \"vector-fold: expected a vector\" (5)) ()))",
  "(((error \"cdr: expected pair at argument 1, got null\" (())) (error \"cdr: expected pair at argument 1, got null\" (())) (error \"cdr: expected pair at argument 1, got null\" (()))) (2 (3) 3) (#f (3) 3) (2 3 (error \"car: expected pair at argument 1, got number\" (3))) ((error \"car: expected pair at argument 1, got number\" (2)) (error \"cdr: expected pair at argument 1, got number\" (2)) (error \"cdr: expected pair at argument 1, got number\" (2))) ((error \"cdr: expected pair at argument 1, got number\" (5)) (error \"cdr: expected pair at argument 1, got number\" (5)) (error \"cdr: expected pair at argument 1, got number\" (5))) ((error \"cdr: expected pair at argument 1, got string\" (\"abc\")) (error \"cdr: expected pair at argument 1, got string\" (\"abc\")) (error \"cdr: expected pair at argument 1, got string\" (\"abc\"))))",
  "(((1 2 3) (1 10 3) (1 20 3)) ((1 2 3) (1 10 3) (1 20 3)) ((3 2 1) (3 10 1) (3 20 1)) (#f 2 2) (#t #f #f))",
  "((1 2 3) bottom bottom)",
  "((1 3) 2 (5))"
].join("\n");

export async function runAheadProgramTests(logger) {
  logger.title('Programs compiled ahead of time, run with no interpreter');
  if (typeof process === 'undefined') {
    logger.skip('programs compiled ahead of time (Node.js only)');
    return;
  }
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), 'scheme-ahead-'));
  try {
    const data = build(dir, 'data', DATA);
    assert(logger, 'a program of records, macros, several values, parameters and import filters builds',
      data.refusals, []);
    if (data.file !== null) {
      assert(logger, 'and prints what the interpreter does', run(data.file),
        ['(2 1 #t 10 4 (two . 2) 3 2 #(0 1 4) (1 2) mine 9 3 "ABC" 20 (1 2 3) 10 0.3333333333333333 '
          + '1267650600228229401496703205376)\n#(2 3 4)', '', 0]);
      const text = fs.readFileSync(data.file, 'utf8');
      // Strict however it is loaded: as a module it is, but loaded as a
      // classic script, as a JavaScript shell runs a file and a page's
      // `<script>` without `type="module"` does, only by its directive. Sloppy,
      // `arguments` in every procedure's arity test is an object aliased to
      // its parameters, which SpiderMonkey makes on each call: five programs
      // of the suite built so ran 1.01-1.36 times slower in Firefox, and
      // 1.03-1.10 times in Chrome.
      assert(logger, 'and is strict even loaded as a classic script: it opens with the directive',
        /^(?:\s*\/\/[^\n]*\n)*\s*(['"])use strict\1;/.test(text), true);
      assert(logger, 'with only the library procedures it reaches: vector-map, but not string-map',
        [text.includes('procedure: "vector-map"'), text.includes('procedure: "string-map"')], [true, false]);
      assert(logger, 'and none of its own it does not: a procedure naming dynamic-wind, never called, is left out',
        text.includes('procedure: "never-called"'), false);
    }

    // Built ahead of time, a closed program's imported primitives are taken
    // for the primitives, their guards left out: in an ordinary expansion,
    // a loop on raw doubles, and the test of a rest list; and a name the
    // program defines over an import is its own.
    const primitives = build(dir, 'primitives', PRIMITIVES);
    assert(logger, 'the primitives a program imports are compiled as the primitives, a loop on raw doubles included',
      primitives.file === null ? primitives.refusals : run(primitives.file),
      ['(15 1/2 50005000.0 (a b) 3 own)', '', 0]);

    // A quoted list of 20,000 elements: written as nested constructor calls,
    // as deep as the list is long, it overflowed the bundler's stack at 3,000
    // and crashed Node at 5,000, and SpiderMonkey's shell would not parse 700.
    const numbers = Array.from({ length: 20000 }, (_, i) => i).join(' ');
    const long = build(dir, 'long', `(import (scheme base) (scheme write))
(define data '(${numbers} . end))
(define (sum l acc) (if (pair? l) (sum (cdr l) (+ acc (car l))) (list acc l)))
(write (sum data 0))
(newline)`);
    assert(logger, 'a program holding a quoted list of 20,000 elements',
      long.file === null ? long.refusals.slice(0, 3) : run(long.file), ['(199990000 end)', '', 0]);

    // A program that defines a name it imported, after code reading it ran:
    // the code reads the import until the definition runs, and the program's
    // own definition after, as the interpreter has it.
    const redefines = build(dir, 'redefines', REDEFINES);
    assert(logger, 'a primitive the program defines itself, after code using the import ran',
      redefines.file === null ? redefines.refusals : run(redefines.file),
      ['((1 1 1) (1 1 1))\n(mine mine (mine mine mine) (mine mine mine) mine)', '', 0]);

    // The calls are rewritten: the procedure calling `filter` names neither
    // it nor its lambda's procedure, and the one calling `cadr` names `cdr`
    // and not `cadr`; and each answers what the library procedure does.
    // `second` is passed as a value too, since a call of it is written as its
    // body, and a procedure the program only calls is not built.
    const rewrites = build(dir, 'rewrites', LIBRARY_REWRITES);
    assert(logger, 'calls of library procedures rewritten as their code answer what the procedures do',
      rewrites.file === null ? rewrites.refusals : run(rewrites.file), [LIBRARY_REWRITES_OUTPUT, '', 0]);
    if (rewrites.file !== null) {
      const text = fs.readFileSync(rewrites.file, 'utf8');
      const procedure = (name) => {
        const start = text.indexOf(`{procedure: "${name}"`);
        const end = text.indexOf('{procedure:', start + 1);
        return text.slice(start, end < 0 ? undefined : end);
      };
      assert(logger, 'and are rewritten: filter as its loop, cadr as the car of the cdr',
        [procedure('odds').includes('"filter"'), procedure('odds').includes('"reverse"'),
          procedure('second').includes('"cadr"'), procedure('second').includes('"cdr"')],
        [false, true, false, true]);
    }

    // A call of a small procedure the program defines for good is its body:
    // `use` names neither `first-of` nor `quad`, nor `twice` inside `quad`'s
    // copy, but calls `second-of` and `third-of`, which the program assigns.
    const small = build(dir, 'small', SMALL_PROCEDURES);
    assert(logger, 'calls of small procedures written as their bodies answer as the procedures do',
      small.file === null ? small.refusals : run(small.file),
      ['((1 2 3 4) "car: expected pair at argument 1, got number")(1 assigned redefined 4)', '', 0]);
    if (small.file !== null) {
      const text = fs.readFileSync(small.file, 'utf8');
      const start = text.indexOf('{procedure: "use"');
      const use = text.slice(start, text.indexOf('{procedure:', start + 1));
      assert(logger, 'and only those the program defines once and assigns nowhere are copied',
        ['"first-of"', '"quad"', '"twice"', '"second-of"', '"third-of"'].map((name) => use.includes(name)),
        [false, false, false, true, true]);
    }

    const continuations = build(dir, 'continuations', CONTINUATIONS);
    assert(logger, 'escapes, re-entries, and recursions deep enough that the driver moves frames to the heap',
      continuations.file === null ? continuations.refusals : run(continuations.file),
      ['(4 (10 11 12) 100000 (20002 3))', '', 0]);

    const interop = build(dir, 'interop', INTEROP);
    assert(logger, 'JavaScript interop, classes, promises and the command line, a callback from JavaScript included',
      interop.file === null ? interop.refusals : run(interop.file),
      ['(#t 30 4 "scheme" 4 (1 4 9) "object" #t #t)', '', 0]);

    const reads = build(dir, 'reads', READS);
    assert(logger, 'read, from a string port and from standard input, as the CLI gives it',
      reads.file === null ? reads.refusals : run(reads.file, '(piped in)'),
      ['((1 (2 . 3) #(4 "five") six) 7 #t (piped in))', '', 0]);

    const classes = build(dir, 'classes', CLASSES);
    assert(logger, 'a class whose constructor and methods read this',
      classes.file === null ? classes.refusals : run(classes.file), ['(#t 15 16)', '', 0]);

    const winds = build(dir, 'unwinding', WINDS);
    assert(logger, 'dynamic-wind and parameterize, on returning, on an escape and on re-entering',
      winds.file === null ? winds.refusals : run(winds.file),
      ['(42 escaped (1 2) 2 2 1 3 1 "captured" (in body out in2 out2 in3 out3 in3 out3))', '', 0]);

    const handlers = build(dir, 'handling', HANDLERS);
    assert(logger, 'guard, with-exception-handler, raise, raise-continuable and the errors primitives throw',
      handlers.file === null ? handlers.refusals : run(handlers.file),
      ['((symbol boom) ("bad thing:" (1 2)) caught-primitive car-error outer 30 '
        + '"non-continuable exception: handler returned" (outer-got (wrapped x)) wound 6 handled-again '
        + 'caught-from-a-callback #(inside inside) (escaped oops) left)'
        + '(in out (clause boom) in2 (handler x) out2)', '', 0]);

    const escapes = build(dir, 'escaping', ESCAPES);
    assert(logger, 'continuations used only to escape, every way an escape can travel',
      escapes.file === null ? escapes.refusals : run(escapes.file),
      ['(4 #f 610 found found (escaped x) (3 1) 30000 (caught deep) (escaped oops) '
        + '(10 11 escaped-after-reentry) 15 spun (1 2))(in out)', '', 0]);

    // The file procedures that parameterize the current ports.
    const written = JSON.stringify(path.join(dir, 'written.txt'));
    const files = build(dir, 'redirected', `(import (scheme base) (scheme write) (scheme file))
(with-output-to-file ${written} (lambda () (display "written")))
(write (with-input-from-file ${written} read-line))
`);
    assert(logger, 'with-output-to-file and with-input-from-file, which parameterize the current ports',
      files.file === null ? files.refusals : run(files.file), ['"written"', '', 0]);

    const raises = build(dir, 'raises', RAISES);
    assert(logger, 'an error nobody handles is reported as the CLI reports it, after what the program printed',
      raises.file === null ? raises.refusals : run(raises.file),
      ['before', `Error executing ${path.join(dir, 'raises.scm')}: something went wrong:\n`, 1]);

    logger.title('Programs refused, by what they reach');

    const refusalOf = (name, source) => build(dir, name, source).refusals;
    assert(logger, 'one with no import declarations',
      refusalOf('bare', '(define (f x) x)\n(f 1)\n'),
      ['a program compiled ahead of time begins with the import declarations of the libraries it uses']);
    assert(logger, 'one that cannot be expanded, as running it would say',
      refusalOf('malformed', '(import (scheme base))\n(if)\n')[0].startsWith('Error building'), true);
    assert(logger, 'one evaluating, which needs the expander and an interpreter, by the form',
      refusalOf('eval', '(import (scheme base) (scheme eval))\n(eval 1 (environment (quote (scheme base))))\n'),
      ['a top-level form in the program is not compiled: references control global \'eval\'']);

    logger.title('Programs beside files named like what the system\'s libraries include');

    const beside = path.join(dir, 'beside');
    fs.mkdirSync(beside);
    for (const [file, text] of Object.entries(BESIDE)) fs.writeFileSync(path.join(beside, file), text);
    const system = build(beside, 'system', '(import (scheme base) (scheme write))\n(write (list 1 2))\n');
    assert(logger, 'a library of the system\'s includes its own files, not the program\'s',
      system.file === null ? system.refusals : run(system.file), ['(1 2)', '', 0]);
    const own = build(beside, 'own', '(import (scheme base) (scheme write) (my tools))\n(write (list (tally (list 1 2 3)) (inexact 1/2)))\n');
    assert(logger, 'and a library of the program\'s, in its directory, the file it includes there',
      own.file === null ? own.refusals : run(own.file), ['(3 0.5)', '', 0]);
    // The source map beside the module places the program's code in its
    // Scheme, and the system's in the system's, ignore-listed, each where the
    // build found it: the file the program's library includes, named like one
    // of the system's, is the program's.
    const ownMap = own.file === null ? null : JSON.parse(fs.readFileSync(`${own.file}.map`, 'utf8'));
    const named = (file) => (ownMap === null ? null : ownMap.sources
      .map((source, i) => [path.resolve(beside, source), ownMap.x_google_ignoreList.includes(i), ownMap.sourcesContent[i] !== null])
      .filter(([source]) => source === file)
      .map(([, ignored, text]) => [ignored, text]));
    assert(logger, "the built program's source map names its files, and the system's, ignore-listed, each with its text",
      [named(path.join(beside, 'own.scm')), named(path.join(beside, 'list.scm')),
        named(path.join(ROOT, 'src/core/scheme/printer.scm'))],
      [[[false, true]], [[false, true]], [[true, true]]]);
    assert(logger, 'and ends naming it', fs.readFileSync(own.file, 'utf8').trimEnd().endsWith('//# sourceMappingURL=own.mjs.map'),
      true);
  } finally {
    fs.rmSync(dir, { recursive: true, force: true });
  }
}
