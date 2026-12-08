/**
 * @fileoverview Targeted benchmarks for code-generation decisions.
 *
 * ## Why this exists
 *
 * The canonical suite (`run_r7rs.js`) says what a change is worth to whole
 * programs, by workload class, and that is the measure that decides whether a
 * change ships. It is a poor instrument for a change aimed at one construct.
 * A construct that is hot in some programs and absent from the suite's -- a
 * `case` dispatch, say -- can get much faster or much slower and move no class
 * at all. So each code-generation decision also gets a workload here that
 * exercises exactly that construct, in the shapes that decide its cost, and is
 * timed in both tiers.
 *
 * ## What is measured
 *
 * Each workload is a loop calling one small procedure -- a `case` dispatcher,
 * for instance -- with an argument read from a global, so nothing can be
 * folded at compile time, and adding up what it returns. The same loop around a
 * procedure that just returns 1 is the baseline, and figures are nanoseconds
 * per call with the baseline subtracted, best of several runs. The loop and the
 * procedure are compiled in the compiled tier and interpreted in the
 * interpreter tier; the standard library is compiled in both, as it ships.
 * Each workload's total is compared across the tiers, so a figure cannot come
 * from code that computes something else.
 *
 * Add a group when a code-generation decision is made, beside its entry in
 * `docs/compiler_plan.md`. A group whose calls are long can take fewer of them
 * with `scale`.
 *
 * A group that names `imports` is defined as a program of those imports is,
 * in the environment they make, where what a program imports is taken for
 * good (`fixed-primitives` in src/compiler/driver.scm): a primitive needs no
 * test that it still is one, and a library procedure an expansion reproduces
 * is expanded at all. Any other group is defined in the benchmark
 * interpreter's environment, as code typed at the REPL is.
 *
 * A group marked `async` is of calls that give promises. Its loop is
 * JavaScript's, which waits for each call's promise before making the next,
 * so that a figure counts the reactions the promise settles through as well
 * as the call; its baseline waits for `(one key-a)`, which is not a promise,
 * and so counts the wait the loop makes.
 *
 * Usage:
 *   node benchmarks/run_codegen.js [--ops N] [--runs N] [--only group] [--json]
 */

import { withBenchmarkInterpreter } from './lib/harness.js';
import { tryCompileClosure, tryCompileDefinition } from '../src/compiler/index.js';
import { parse } from '../src/core/interpreter/reader.js';
import { analyze } from '../src/core/interpreter/expand.js';
import { settle } from '../src/compiler/runtime.js';
import { LambdaNode } from '../src/core/interpreter/ast_nodes.js';
import { runCompiled, isSchemeClosure, callSchemeProcedure } from '../src/core/interpreter/values.js';
import { schemeToJs } from '../src/core/interpreter/js_interop.js';
import { programEnvironment } from '../src/core/interpreter/library_loader.js';
import { globalContext } from '../src/core/interpreter/context.js';

const args = process.argv.slice(2);
const valueOf = (flag, fallback) => {
  const i = args.indexOf(flag);
  return i >= 0 ? args[i + 1] : fallback;
};

const OPS = Number(valueOf('--ops', 200000));
const RUNS = Number(valueOf('--runs', 5));
const ONLY = valueOf('--only', null);

/**
 * The interpreter is tens of times slower, so it gets fewer calls for about
 * the same wall time. Per-call figures do not depend on the count.
 */
const INTERPRETER_OPS = Math.max(1000, Math.floor(OPS / 20));

/**
 * The workload groups. Each has definitions -- the procedures under test and
 * the globals they are called with -- and workloads, each a call expression.
 * The baseline, `(one key-a)`, is added to every group.
 */
const GROUPS = [
  {
    name: 'case',
    about: 'dispatch on eqv?: a symbol, boolean or () datum is ===, other data call eqv?',
    definitions: `
      (define (one x) 1)
      (define (two-clauses x) (case x ((a) 1) ((b) 2) (else 0)))
      (define (eight-clauses x)
        (case x ((a) 1) ((b) 2) ((c) 3) ((d) 4) ((e) 5) ((f) 6) ((g) 7) ((h) 8) (else 0)))
      (define (three-per-clause x)
        (case x ((a b c) 1) ((d e f) 2) ((g h i) 3) ((j k l) 4) (else 0)))
      (define (eight-integers x)
        (case x ((1) 1) ((2) 2) ((3) 3) ((4) 4) ((5) 5) ((6) 6) ((7) 7) ((8) 8) (else 0)))
      (define (eight-characters x)
        (case x ((#\\a) 1) ((#\\b) 2) ((#\\c) 3) ((#\\d) 4) ((#\\e) 5) ((#\\f) 6) ((#\\g) 7)
                ((#\\h) 8) (else 0)))
      (define key-a 'a)
      (define key-h 'h)
      (define key-l 'l)
      (define key-z 'z)
      (define key-8 8)
      (define key-char-h #\\h)`,
    workloads: [
      ['symbol, 2 clauses, first matches', '(two-clauses key-a)'],
      ['symbol, 8 clauses, last matches', '(eight-clauses key-h)'],
      ['symbol, 8 clauses, falls to else', '(eight-clauses key-z)'],
      ['symbol, 3 data a clause, last matches', '(three-per-clause key-l)'],
      ['exact integer, 8 clauses, last matches', '(eight-integers key-8)'],
      ['character, 8 clauses, last matches', '(eight-characters key-char-h)']
    ]
  },
  {
    name: 'arithmetic',
    about: 'two exact integers or two flonums are one JavaScript operator; other pairs take the tower; more than two operands, of numbers, are folded two at a time',
    definitions: `
      (define (one x) 1)
      (define (add a b) (if (= (+ a b) 0) 0 1))
      (define (multiply-subtract a b) (if (< (- (* a b) a) b) 1 1))
      (define (polynomial x) (if (> (+ (* x x) (* 2.0 x) 1.0) -1.0) 1 0))
      (define (sum-of-products x y z) (if (> (+ (* x y) (* y z) (* z x)) 1e300) 0 1))
      (define (product-of-three x y z) (if (> (* x y z) 1e300) 0 1))
      (define (sum-of-four a b c d) (if (= (+ a b c d) 0) 0 1))
      (define key-a 'a)
      (define exact-1 3)
      (define exact-2 4)
      (define flonum-1 1.5)
      (define flonum-2 2.25)
      (define rational 1/3)`,
    workloads: [
      ['exact integers: + and =', '(add exact-1 exact-2)'],
      ['flonums: + and =', '(add flonum-1 flonum-2)'],
      ['flonums: *, - and <', '(multiply-subtract flonum-1 flonum-2)'],
      ['flonum polynomial: 3 ops, 2 constants, >', '(polynomial flonum-1)'],
      ['flonums: + of three products', '(sum-of-products flonum-1 flonum-2 flonum-1)'],
      ['flonums: * of three', '(product-of-three flonum-1 flonum-2 flonum-1)'],
      ['exact integers: + of four', '(sum-of-four exact-1 exact-2 exact-1 exact-2)'],
      ['exact integer and flonum: + and =', '(add exact-1 flonum-2)'],
      ['rational and flonum: + and =', '(add rational flonum-2)']
    ]
  },
  {
    // Two inexact complex numbers are added, subtracted and multiplied on
    // their parts, ahead of the tower (`addComplex` in
    // src/compiler/runtime.js), and `real-part` and `imag-part` of one are
    // expanded inline (task 148).
    name: 'complex',
    about: 'inexact complex arithmetic, and the parts of an inexact complex number',
    definitions: `
      (define (one x) 1)
      (define (square z) (if (number? (* z z)) 1 0))
      (define (sum-and-difference z) (if (number? (- (+ z z) z)) 1 0))
      (define (parts z) (if (> (+ (real-part z) (imag-part z)) 0) 1 0))
      (define key-a 'a)
      (define z (make-rectangular 1.5 2.5))`,
    workloads: [
      ['two inexact complex numbers: *', '(square z)'],
      ['two inexact complex numbers: + and -', '(sum-and-difference z)'],
      ['real-part and imag-part of one, and + of the two', '(parts z)']
    ]
  },
  {
    name: 'division',
    about: 'quotient, remainder and modulo of two exact integers, small and beyond V8\'s small integers (task 105)',
    definitions: `
      (define (one x) 1)
      (define (divide a b) (if (= (quotient a b) 0) 0 1))
      (define (remaining a b) (if (= (remainder a b) -1) 0 1))
      (define (modular a b) (if (= (modulo a b) -1) 0 1))
      (define (digits n) (+ (remainder n 10) (quotient n 10)))
      (define key-a 'a)
      (define small 123456)
      (define large 4294967311)
      (define divisor 16384)`,
    workloads: [
      ['quotient of small integers', '(divide small divisor)'],
      ['remainder of small integers', '(remaining small divisor)'],
      ['modulo of small integers', '(modular small divisor)'],
      ['quotient beyond 2^31', '(divide large divisor)'],
      ['remainder beyond 2^31', '(remaining large divisor)'],
      ['a digit and the rest: remainder and quotient', '(digits small)']
    ]
  },
  {
    name: 'characters',
    about: 'characters compared by code point and what a value is, inline (task 54)',
    definitions: `
      (define (one x) 1)
      (define (letter? c) (if (or (char<=? #\\a c #\\z) (char<=? #\\A c #\\Z)) 1 0))
      (define (same? c) (if (char=? c #\\h) 1 0))
      (define (code c) (if (= (char->integer c) 0) 0 1))
      (define (blank? c) (case c ((#\\space #\\tab #\\newline #\\return) 1) (else 0)))
      (define (kind x)
        (cond ((symbol? x) 1) ((string? x) 2) ((vector? x) 3) ((char? x) 4) ((boolean? x) 5)
              ((procedure? x) 6) (else 7)))
      (define key-a 'a)
      (define key-char-h #\\h)
      (define key-char-z #\\Z)
      (define key-number 42)`,
    workloads: [
      ['a letter: two ranges of three characters', '(letter? key-char-z)'],
      ['two characters equal', '(same? key-char-h)'],
      ['a code point', '(code key-char-h)'],
      ['case on characters, none matching', '(blank? key-char-h)'],
      ['what a value is: a symbol, asked first', '(kind key-a)'],
      ['what a value is: a character, asked fourth', '(kind key-char-h)'],
      ['what a value is: none of six', '(kind key-number)']
    ]
  },
  {
    name: 'records',
    about: 'a record\'s constructor, accessor, modifier and predicate, beside a pair\'s (tasks 54 and 109), fields read after calls (111), and the procedures passed as values, which compiled code calls rather than doing what they do (118)',
    definitions: `
      (define-record-type point (make-point x y) point? (x point-x set-point-x!) (y point-y set-point-y!))
      (define-record-type quad (make-quad a b c d) quad? (a quad-a) (b quad-b) (c quad-c) (d quad-d))
      (define-record-type partial (make-partial y) partial? (x partial-x) (y partial-y))
      (define-record-type label (make-label x) label? (x label-x))
      (define (one x) 1)
      (define (symbol-field p) (if (eq? (point-x p) 'a) 0 1))
      (define (integer-field p) (if (= (point-y p) 0) 0 1))
      (define (store-integer p) (set-point-y! p 2) 1)
      (define (of-type p) (if (point? p) 1 0))
      (define (dispatch r) (cond ((point? r) 1) ((quad? r) 2) ((partial? r) 3) ((label? r) 4) (else 0)))
      (define (pair-field p) (if (eq? (car p) 'a) 0 1))
      (define made #f)
      (define (make-two a) (set! made (make-point a a)) 1)
      (define (make-four a) (set! made (make-quad a a a a)) 1)
      (define (make-one-of-two a) (set! made (make-partial a)) 1)
      (define (make-pair a) (set! made (cons a a)) 1)
      ;; A record's procedures passed as values, as a record type made inside a
      ;; procedure has them: compiled code calls them, each the record type's own.
      (define (make-via make a) (set! made (make a a)) 1)
      (define (read-via read p) (if (eq? (read p) 'a) 0 1))
      (define (write-via write p) (write p 2) 1)
      ;; A loop of several arms, each calling and then reading fields, as an
      ;; interpreter's dispatch loop does: what a frame saved at each call is
      ;; what liveness finds live there, read on the fast path only if the
      ;; call unwinds.
      (define (arms r n)
        (let loop ((n n) (acc 0))
          (cond ((= n 0) acc)
                ((point? r) (one r) (loop (- n 1) (+ acc (point-y r))))
                ((quad? r) (one r) (loop (- n 1) (if (eq? (quad-b r) (quad-c r)) acc 0)))
                ((label? r) (one r) (loop (- n 1) (if (eq? (label-x r) 'b) acc 0)))
                (else acc))))
      (define key-a 'a)
      (define a-point (make-point 'b 2))
      (define a-label (make-label 'b))
      (define a-pair (cons 'b 2))`,
    workloads: [
      ['a constructor: two fields', '(make-two key-a)'],
      ['a constructor: four fields', '(make-four key-a)'],
      ['a constructor: one argument of two fields', '(make-one-of-two key-a)'],
      ['cons, for comparison', '(make-pair key-a)'],
      ['an accessor: a field holding a symbol', '(symbol-field a-point)'],
      ['an accessor: a field holding an integer', '(integer-field a-point)'],
      ['a modifier: storing an integer', '(store-integer a-point)'],
      ['a predicate', '(of-type a-point)'],
      ['a predicate, of what is not its record', '(of-type a-pair)'],
      ['four predicates in a cond, the last true', '(dispatch a-label)'],
      ['car, a field read inline, for comparison', '(pair-field a-pair)'],
      ['a constructor passed as a value: two fields', '(make-via make-point key-a)'],
      ['an accessor passed as a value', '(read-via point-x a-point)'],
      ['a modifier passed as a value', '(write-via set-point-y! a-point)'],
      ['fields read after calls, in a loop of three arms, eight times round', '(arms a-label 8)']
    ]
  },
  {
    name: 'local records',
    about: 'a record type made inside a procedure, as gcbench makes its own: its constructor, accessor, modifier and predicate are the procedure\'s locals, called by the procedures it makes (P3.3), beside a record type made at the top level',
    definitions: `
      (define (one x) 1)
      (define made #f)
      (define (local-record-procedures)
        (define-record-type cell (make-cell a b) cell? (a cell-a set-cell-a!) (b cell-b))
        (vector (lambda (x) (set! made (make-cell x x)) 1)
                (lambda (c) (if (eq? (cell-a c) 'a) 0 1))
                (lambda (c) (set-cell-a! c 'b) 1)
                (lambda (c) (if (cell? c) 1 0))
                (make-cell 'b 2)))
      (define local (local-record-procedures))
      (define local-make (vector-ref local 0))
      (define local-read (vector-ref local 1))
      (define local-write (vector-ref local 2))
      (define local-test (vector-ref local 3))
      (define a-cell (vector-ref local 4))
      (define-record-type top-cell (make-top-cell a b) top-cell? (a top-cell-a set-top-cell-a!) (b top-cell-b))
      (define (top-make x) (set! made (make-top-cell x x)) 1)
      (define (top-read c) (if (eq? (top-cell-a c) 'a) 0 1))
      (define a-top-cell (make-top-cell 'b 2))
      (define key-a 'a)`,
    workloads: [
      ['a local constructor: two fields', '(local-make key-a)'],
      ['a local accessor', '(local-read a-cell)'],
      ['a local modifier', '(local-write a-cell)'],
      ['a local predicate', '(local-test a-cell)'],
      ['a local predicate, of what is not its record', '(local-test key-a)'],
      ['a top-level constructor, for comparison', '(top-make key-a)'],
      ['a top-level accessor, for comparison', '(top-read a-top-cell)']
    ]
  },
  {
    name: 'nested loops',
    about: 'a loop inside a loop, the inner one going round the outer one again, beside one loop (task 110)',
    definitions: `
      (define (one x) 1)
      (define (pairs n)
        (let outer ((i 0) (count 0))
          (if (< i n)
              (let inner ((j 0) (count count))
                (if (< j i) (inner (+ j 1) (+ count 1)) (outer (+ i 1) count)))
              count)))
      (define (flat n) (let loop ((i 0) (count 0)) (if (< i n) (loop (+ i 1) (+ count 1)) count)))
      (define key-a 'a)
      (define ten 10)
      (define fifty-five 55)`,
    workloads: [
      ['ten turns of the outer loop, 45 of the inner', '(pairs ten)'],
      ['55 turns of one loop, for comparison', '(flat fifty-five)']
    ]
  },
  {
    name: 'loops for their value',
    about: 'a loop whose value the code after it wants, inside another loop and alone (task 149)',
    definitions: `
      (define (one x) 1)
      (define (row-sums m)
        (let rows ((i 0) (total 0))
          (if (= i 5)
              total
              (rows (+ i 1)
                    (+ total (let cols ((j 0) (s 0))
                               (if (= j 6) s (cols (+ j 1) (+ s (vector-ref (vector-ref m i) j))))))))))
      (define (length-plus-one xs)
        (+ 1 (let loop ((xs xs) (n 0)) (if (null? xs) n (loop (cdr xs) (+ n 1))))))
      (define matrix
        (vector (vector 1 2 3 4 5 6) (vector 1 2 3 4 5 6) (vector 1 2 3 4 5 6)
                (vector 1 2 3 4 5 6) (vector 1 2 3 4 5 6)))
      (define three '(a b c))
      (define key-a 'a)`,
    workloads: [
      ['five turns of a loop, each entering one of six whose value it wants', '(row-sums matrix)'],
      ['a loop of three turns whose value is wanted', '(length-plus-one three)']
    ]
  },
  {
    // A loop whose body calls nothing but inlined primitives runs first as a
    // copy on its small integers, tested at the head of each iteration and
    // added, subtracted and compared with JavaScript's operators alone, so
    // that no slow path's call is left in it ("Loops on raw doubles and small
    // integers" in src/compiler/emit.scm). One leaves the copy when its sum
    // passes 32 bits and finishes in the ordinary loop; another compares its
    // doubles with a flonum bound it is given, which the copy does not test.
    name: 'loops on small integers',
    about: 'a loop counting, filling a vector, and counting in a loop on raw doubles, one with a bound given, and one leaving 32 bits (task 141)',
    definitions: `
      (define (one x) 1)
      (define (sum-down n) (let loop ((i n) (acc 0)) (if (< i 0) acc (loop (- i 1) (+ i acc)))))
      (define (fill! v) (let ((n (vector-length v))) (do ((i 0 (+ i 1))) ((>= i n) i) (vector-set! v i i))))
      (define (escape c) (let loop ((z 0.) (k 0)) (if (= k 64) k (if (> z 4.) k (loop (+ (* z z) c) (+ k 1))))))
      (define (escape-past c limit) (let loop ((z 0.) (k 0)) (if (= k 64) k (if (> z limit) k (loop (+ (* z z) c) (+ k 1))))))
      (define (count-up n step) (let loop ((i 0) (acc 0)) (if (>= i n) acc (loop (+ i 1) (+ acc step)))))
      (define thousand 1000)
      (define hundred 100)
      (define vec (make-vector 100 0))
      (define tenth .1)
      (define four 4.)
      (define big-step 50000000)
      (define key-a 'a)`,
    workloads: [
      ['a loop of 1,001 turns summing small integers', '(sum-down thousand)'],
      ['a loop filling a vector of 100', '(fill! vec)'],
      ['a counter in a loop on raw doubles, 64 turns', '(escape tenth)'],
      ['the same, the bound a flonum given to it', '(escape-past tenth four)'],
      ['100 turns, the sum leaving 32 bits after 43', '(count-up hundred big-step)']
    ]
  },
  {
    // A loop whose variable is an inexact complex number, used only for its
    // parts and in `+`, `-` and `*` with another such number, runs in its copy
    // on raw doubles with the number held as its two parts
    // (src/compiler/complex.scm): `count` of benchmarks/r7rs/src/mbrotZ.scm.
    // Given an exact complex number it runs the ordinary loop.
    name: 'loops on complex numbers',
    about: "mbrotZ's loop, over a complex number held as its parts, inside the set, outside it, and given an exact number",
    definitions: `
      (define (one x) 1)
      (define (count z0)
        (let loop ((z z0) (c 0))
          (if (= c 64)
              c
              (let* ((zr (real-part z)) (zi (imag-part z)))
                (if (> (+ (* zr zr) (* zi zi)) 16.) c (loop (+ (* z z) z0) (+ c 1)))))))
      (define inside (make-rectangular -.5 .25))
      (define outside (make-rectangular 1.5 1.5))
      (define exact-outside 3/2+3/2i)
      (define key-a 'a)`,
    workloads: [
      ['a point inside the set, 64 turns', '(count inside)'],
      ['a point outside it, one turn', '(count outside)'],
      ['an exact point outside it, the ordinary loop', '(count exact-outside)']
    ]
  },
  {
    // A loop that computes with elements of a vector it writes runs in its
    // copy on raw doubles, each element it multiplies, adds or subtracts read
    // as a double before the iteration's first write, and a read after a
    // write moved above it where their indices differ, tested as the copy is
    // entered (src/compiler/writes.scm): the innermost loop of `four1` in
    // benchmarks/r7rs/src/fft.scm. Given an exact factor, which the copy tests
    // inexact as it is entered, it runs the ordinary loop. The factor is zero,
    // so that the elements stay as they are however many times it runs.
    name: 'loops that write vectors',
    about: "fft's innermost loop over 128 reals, and the ordinary loop, given an exact factor, over the same reals and over exact elements",
    definitions: `
      (define (one x) 1)
      (define (butterflies! data mmax wr wi)
        (let ((n (vector-length data)))
          (let loop ((i 0))
            (if (< i n)
                (let* ((j (+ i mmax))
                       (tempr (- (* wr (vector-ref data j)) (* wi (vector-ref data (+ j 1)))))
                       (tempi (+ (* wr (vector-ref data (+ j 1))) (* wi (vector-ref data j)))))
                  (vector-set! data j (- (vector-ref data i) tempr))
                  (vector-set! data (+ j 1) (- (vector-ref data (+ i 1)) tempi))
                  (vector-set! data i (+ (vector-ref data i) tempr))
                  (vector-set! data (+ i 1) (+ (vector-ref data (+ i 1)) tempi))
                  (loop (+ j mmax)))
                n))))
      (define reals (let ((v (make-vector 128 0.))) (do ((k 0 (+ k 1))) ((= k 128) v) (vector-set! v k (/ (inexact (- k 64)) 128.)))))
      (define exacts (let ((v (make-vector 128 0))) (do ((k 0 (+ k 1))) ((= k 128) v) (vector-set! v k (- k 64)))))
      (define zero 0.)
      (define exact-zero 0)
      (define key-a 'a)`,
    workloads: [
      ['128 reals, 32 turns', '(butterflies! reals 2 zero zero)'],
      ['the same, an exact factor: the ordinary loop', '(butterflies! reals 2 exact-zero exact-zero)'],
      ['exact elements and factor: the ordinary loop', '(butterflies! exacts 2 exact-zero exact-zero)']
    ]
  },
  {
    // A procedure whose every value is an inexact real and which calls nothing
    // but itself has an entry on raw doubles, entered when its arguments
    // arrive inexact, its calls to itself passing no boxes ("Procedures on raw
    // doubles" in src/compiler/raw.scm). The same procedures given an exact
    // argument run the ordinary way.
    name: 'procedures on raw doubles',
    about: 'recursion on inexact reals, entered with inexact and exact arguments, and a tail call to itself (task 88)',
    definitions: `
      (define (one x) 1)
      (define (fib-fp n) (if (< n 2.) n (+ (fib-fp (- n 1.)) (fib-fp (- n 2.)))))
      (define (count-to x limit) (if (> x limit) x (count-to (+ x 1.) limit)))
      (define fifteen-inexact 15.)
      (define fifteen 15)
      (define hundred-inexact 100.)
      (define key-a 'a)`,
    workloads: [
      ['fib-fp of 15., 1,973 calls', '(fib-fp fifteen-inexact)'],
      ['the same, given an exact 15', '(fib-fp fifteen)'],
      ['a tail call to itself, 101 turns', '(count-to 0. hundred-inexact)']
    ]
  },
  {
    // A procedure that only computes, on inexact reals, has an entry on raw
    // doubles, entered when its arguments arrive as it can take them: its
    // inexact values are numbers there, never boxes, it reads vectors and
    // builds them, and it calls itself and, in a program, other such
    // procedures' entries ("Procedures on raw doubles" in
    // src/compiler/raw.scm). Given exact arguments, it fails the entry and
    // runs the ordinary way.
    name: 'entries on raw doubles in a program',
    about: 'vectors of inexact reals read and made, calls of other entries, a recursion, and exact arguments (P6.4)',
    imports: '(import (scheme base) (scheme inexact))',
    definitions: `
      (define (one x) 1)
      (define (px p) (vector-ref p 0))
      (define (py p) (vector-ref p 1))
      (define (pz p) (vector-ref p 2))
      (define (norm v) (sqrt (+ (* (px v) (px v)) (* (py v) (py v)) (* (pz v) (pz v)))))
      ;; The same, for exact integers: given them, its entry fails, and a
      ;; thousand failures would have norm's calls skip its entry.
      (define (exact-norm v) (sqrt (+ (* (px v) (px v)) (* (py v) (py v)) (* (pz v) (pz v)))))
      (define (root a b c)
        (if (zero? a)
            (/ (- c) b)
            (let ((disc (- (* b b) (* 4. a c))))
              (if (negative? disc)
                  #f
                  (let ((d (sqrt disc)) (two-a (* 2. a)))
                    (min (/ (- d b) two-a) (/ (- (- b) d) two-a)))))))
      (define (hit c r pt dir)
        (let* ((dx (px dir)) (dy (py dir)) (dz (pz dir))
               (ox (- (px pt) (px c))) (oy (- (py pt) (py c))) (oz (- (pz pt) (pz c)))
               (n (root (+ (* dx dx) (* dy dy) (* dz dz))
                        (* 2. (+ (* ox dx) (* oy dy) (* oz dz)))
                        (- (+ (* ox ox) (* oy oy) (* oz oz)) (* r r)))))
          (if n (vector (+ (px pt) (* n dx)) (+ (py pt) (* n dy)) (+ (pz pt) (* n dz))) #f)))
      (define (choose v x) (if (> x .5) (vector-ref v 0) (vector-ref v 1)))
      (define (more v x) (+ 1.5 (choose v x)))
      (define (dot-from a b i)
        (if (= i (vector-length a)) 0. (+ (* (vector-ref a i) (vector-ref b i)) (dot-from a b (+ i 1)))))
      (define inexact-point (vector 3. 4. 0.))
      (define exact-point (vector 3 4 0))
      (define centre (vector 0. 0. -10.))
      (define two-inexact 2.)
      (define origin (vector 0. 0. 0.))
      (define down (vector 0. 0. -1.))
      (define one-two (vector 1. 2.))
      (define seven-tenths .7)
      (define halves (make-vector 20 1.5))
      (define key-a 'a)`,
    workloads: [
      ['the norm of a vector of inexact reals', '(norm inexact-point)'],
      ['the same, of exact integers', '(exact-norm exact-point)'],
      ['where a ray meets a sphere, as a vector made, and its depth read', '(pz (hit centre two-inexact origin down))'],
      ["a call of another procedure's entry", '(more one-two seven-tenths)'],
      ['a product of two vectors of 20, by a recursion 20 deep', '(dot-from halves halves 0)']
    ]
  },
  {
    name: 'optional',
    about: 'an optional argument taken as a rest list, given and not, beside fixed arity and case-lambda (task 54)',
    definitions: `
      (define (one x) 1)
      (define (fixed a b) (if (eq? a b) 0 1))
      (define (optional a . b) (if (eq? a (if (null? b) #f (car b))) 0 1))
      (define (checked a . b)
        (if (eq? a (cond ((null? b) #f) ((null? (cdr b)) (car b)) (else (error "too many" b)))) 0 1))
      (define cased (case-lambda ((a) 1) ((a b) (if (eq? a b) 0 1))))
      (define key-a 'a)
      (define key-b 'b)`,
    workloads: [
      ['fixed arity, two arguments', '(fixed key-a key-b)'],
      ['an optional argument, given', '(optional key-a key-b)'],
      ['an optional argument, left out', '(optional key-a)'],
      ['given, and checked for one too many', '(checked key-a key-b)'],
      ['case-lambda, the second clause', '(cased key-a key-b)']
    ]
  },
  {
    name: 'vectors',
    about: 'vector-ref, vector-set! and vector-length on an array and an exact index in range',
    definitions: `
      (define (one x) 1)
      (define (ref v) (if (eq? (vector-ref v 3) 'never) 0 1))
      (define (set v) (vector-set! v 3 'x) 1)
      (define (len v) (if (= (vector-length v) 0) 0 1))
      (define (swap v) (let ((a (vector-ref v 1))) (vector-set! v 1 (vector-ref v 2)) (vector-set! v 2 a) 1))
      (define (sum-of v)
        (let loop ((i 0) (acc 0))
          (if (= i (vector-length v)) (if (= acc -1) 0 1) (loop (+ i 1) (+ acc (vector-ref v i))))))
      (define key-a 'a)
      (define small (vector 1 2 3 4 5 6 7 8))
      (define scratch (vector 'a 'b 'c 'd))`,
    workloads: [
      ['vector-ref', '(ref small)'],
      ['vector-set!', '(set scratch)'],
      ['vector-length', '(len small)'],
      ['swap two elements: 2 refs, 2 sets', '(swap scratch)'],
      ['sum of 8 elements: a loop of refs', '(sum-of small)']
    ]
  },
  {
    name: 'tail-calls',
    about: 'a tail call to another procedure: made directly within a stack budget, else trampolined',
    definitions: `
      (define (one x) 1)
      (define (target x) 1)
      (define (hop x) (target x))
      (define (hop-2 x) (hop-3 x))
      (define (hop-3 x) (hop-4 x))
      (define (hop-4 x) (target x))
      (define (count-down n) (if (= n 0) 1 (count-down-again (- n 1))))
      (define (count-down-again n) (count-down n))
      (define (to-primitive s) (string-length s))
      (define key-a 'a)
      (define ten 10)
      (define word "abc")`,
    workloads: [
      ['one tail call to a compiled procedure', '(hop key-a)'],
      ['a chain of three tail calls', '(hop-2 key-a)'],
      ['mutual recursion: 10 tail calls', '(count-down ten)'],
      ['a tail call to a primitive', '(to-primitive word)']
    ]
  },
  {
    // Every call site with no raw entry on its callee tells a primitive or a
    // compiled procedure, called directly, from a JavaScript function, called
    // as the interpreter calls one -- its arguments converted and moves of
    // frames suspended (`callForeign` in src/compiler/runtime.js).
    name: 'calls',
    about: 'a callee with no raw entry: a primitive not inlined, a compiled procedure, a JavaScript function',
    definitions: `
      (define (one x) 1)
      (define (length-of s) (if (= (string-length s) 0) 0 1))
      (define (through f x) (if (eq? (f x) 0) 0 1))
      (define (ident x) x)
      (define key-a 'a)
      (define word "hello")
      (define js-ident (js-eval "(x) => x"))`,
    workloads: [
      ['a primitive the compiler does not inline', '(length-of word)'],
      ['a compiled procedure, passed in', '(through ident key-a)'],
      ['a JavaScript function, passed in', '(through js-ident key-a)']
    ]
  },
  {
    // A compiled procedure is two functions: the one Scheme holds, which faces
    // JavaScript, and its code, the raw entry compiled code calls. So making a
    // closure in compiled code makes both.
    name: 'closures',
    about: 'making a closure in compiled code, and calling it',
    definitions: `
      (define (one x) 1)
      (define (make-adder n) (lambda (x) (+ x n)))
      (define key-a 'a)
      (define ten 10)`,
    workloads: [
      ['making a closure', '(if (procedure? (make-adder ten)) 1 0)'],
      ['making a closure and calling it', '((make-adder ten) 1)']
    ]
  },
  {
    // JavaScript calling a Scheme procedure as a plain function: its arguments
    // converted into Scheme, the call run on an interpreter, and its result
    // converted out, whichever tier made the procedure.
    name: 'javascript-calls',
    about: 'JavaScript calling a Scheme procedure as a plain function',
    definitions: `
      (define (one x) 1)
      (define (ident x) x)
      (define call-from-javascript (js-eval "(f) => f(1)"))
      (define key-a 'a)`,
    workloads: [
      ['JavaScript calling a procedure of one argument', '(call-from-javascript ident)']
    ]
  },
  {
    // JavaScript calling Scheme procedures of no, one, two and three
    // parameters, as an event loop calls its handlers, ten times a workload:
    // each call fits what JavaScript passes to the procedure's parameters and
    // converts it, and each had made an array of the arguments to do so.
    name: 'callbacks',
    about: 'JavaScript calling Scheme procedures of 0-3 parameters, ten calls a workload',
    definitions: `
      (define (one x) 1)
      (define (none) 1)
      (define (unary x) x)
      (define (binary x y) y)
      (define (ternary x y z) z)
      (define (rest-of x . more) 1)
      (define calls-none (js-eval "(f) => { let s = 0; for (let i = 0; i < 10; i++) s += f(); return s; }"))
      (define calls-one (js-eval "(f) => { let s = 0; for (let i = 0; i < 10; i++) s += f(i); return s; }"))
      (define calls-two (js-eval "(f) => { let s = 0; for (let i = 0; i < 10; i++) s += f(i, 1); return s; }"))
      (define calls-three (js-eval "(f) => { let s = 0; for (let i = 0; i < 10; i++) s += f(i, i, 1); return s; }"))
      (define maps (js-eval "(f) => { const a = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]; return a.map(f)[9]; }"))
      (define key-a 'a)`,
    workloads: [
      ['no arguments', '(calls-none none)'],
      ['one argument', '(calls-one unary)'],
      ['two arguments', '(calls-two binary)'],
      ['three arguments', '(calls-three ternary)'],
      ['Array.prototype.map, three passed to one parameter', '(maps unary)'],
      ['a rest parameter', '(calls-two rest-of)']
    ]
  },
  {
    // Scheme reading, writing and calling JavaScript objects, as dot notation
    // and `#{...}` read: `(js-ref o "p")`, `(js-set! o "p" v)`, `(js-invoke o
    // "m" ...)`, `(js-obj 'k v ...)` and `(js-new C ...)`. Each was a call of
    // its primitive, one site for every property and method in the process.
    name: 'interop',
    about: 'reading, writing and calling JavaScript objects, object literals and js-new',
    definitions: `
      (define (one x) 1)
      (define js-thing
        (js-eval "({n: 7, s: 'seven', f: 0.5, add(a, b) { return a + b; }, one() { return 1; }})"))
      (define Point (js-eval "(class Point { constructor(x, y) { this.x = x; this.y = y; } })"))
      (define (read-integer o) (js-ref o "n"))
      (define (read-string o) (if (string? (js-ref o "s")) 1 0))
      (define (read-flonum o) (if (< (js-ref o "f") 1) 1 0))
      (define (write-integer o) (js-set! o "n" 7) 1)
      (define (call-none o) (js-invoke o "one"))
      (define (call-two o) (js-invoke o "add" 1 0))
      (define (make-object x) (if (js-null? (js-obj 'fill "red" 'alpha x)) 0 1))
      (define (construct o) (js-ref (js-new Point 1 2) "x"))
      (define (js-type o) (if (string? (js-typeof o)) 1 0))
      (define key-a js-thing)`,
    workloads: [
      ['read an integer property', '(read-integer key-a)'],
      ['read a string property', '(read-string key-a)'],
      ['read a flonum property', '(read-flonum key-a)'],
      ['write an integer property', '(write-integer key-a)'],
      ['call a method of no arguments', '(call-none key-a)'],
      ['call a method of two arguments', '(call-two key-a)'],
      ['make an object of two properties', '(make-object key-a)'],
      ['construct with js-new, read a property', '(construct key-a)'],
      ['js-typeof', '(js-type key-a)']
    ]
  },
  {
    // `define-class` methods called from Scheme, as `(c.m ...)` reads them:
    // each a lambda on the class's prototype, called through its property
    // (`callSchemeMethod` in src/core/interpreter/values.js). The tier
    // compiles a method once it is hot, over itself; compiled, `methodsOf`
    // names the classes whose methods are compiled so.
    name: 'methods',
    about: 'define-class methods called from Scheme: reading a field, writing one, a method calling another on this, a super call, a method calling itself on this, and a method JavaScript calls',
    methodsOf: ['Counter', 'Doubling'],
    definitions: `
      (define (one x) 1)
      (define-class <Counter> Counter counter?
        (fields (n counter-n set-counter-n!))
        (methods
          (get () this.n)
          (put! (k) (set! this.n k) 1)
          (echo (x) x)
          (twice (k) (this.put! k) (this.put! k))
          (sum3 (a b c) c)
          (down (k) (if (= k 0) 0 (+ 1 (this.down (- k 1)))))))
      (define-class <Doubling> <Counter> Doubling doubling? (fields)
        (constructor (n) (super n))
        (methods (get () (super.get))))
      (define (read-field c) (c.get))
      (define (write-field c) (c.put! 1))
      (define (pass-through c) (if (eq? (c.echo c) c) 1 0))
      (define (on-this c) (c.twice 1))
      (define (three c) (c.sum3 1 2 1))
      (define (super-call c) (c.get))
      (define (descend c) (if (= (c.down 20) 20) 1 0))
      (define (accessor c) (counter-n c))
      (define (construct c) (if (counter? (Counter 1)) 1 0))
      (define calls-get (js-eval "(c) => c.get()"))
      (define (from-javascript c) (calls-get c))
      (define a-doubling (Doubling 1))
      (define key-a (Counter 1))`,
    workloads: [
      ['a method reading a field', '(read-field key-a)'],
      ['a method writing a field', '(write-field key-a)'],
      ['a method given an argument back', '(pass-through key-a)'],
      ['a method calling another on this twice', '(on-this key-a)'],
      ['a method of three arguments', '(three key-a)'],
      ['a super call', '(super-call a-doubling)'],
      ['a method calling itself on this, 20 deep', '(descend key-a)'],
      ['the accessor, for comparison', '(accessor key-a)'],
      ['constructing an instance', '(construct key-a)'],
      ['a method JavaScript calls', '(from-javascript key-a)']
    ]
  },
  {
    // Writing with no port looks up the current output port, a parameter
    // object, at each call. A string port is made current, so that nothing
    // reaches the console.
    name: 'output',
    about: 'writing to the current output port, and to a port passed',
    definitions: `
      (define (one x) 1)
      (define sink (open-output-string))
      (current-output-port sink)
      (define key-a 'a)`,
    workloads: [
      ['write-char to the current port', '(begin (write-char #\\a) 1)'],
      ['display a symbol to the current port', '(begin (display key-a) 1)'],
      ['write-char to a port passed', '(begin (write-char #\\a sink) 1)']
    ]
  },
  {
    name: 'recursion',
    about: 'non-tail recursion: each procedure that calls takes its frame from the room left on the stack',
    definitions: `
      (define (one x) 1)
      (define (count n) (if (= n 0) 1 (+ 0 (count (- n 1)))))
      (define (fib n) (if (< n 2) 1 (if (= (+ (fib (- n 1)) (fib (- n 2))) 0) 0 1)))
      (define key-a 'a)
      (define ten 10)
      (define hundred 100)`,
    workloads: [
      ['10 levels deep', '(count ten)'],
      ['100 levels deep', '(count hundred)'],
      ['fib 10: 177 calls, 2 a frame', '(fib ten)']
    ]
  },
  {
    // A tail call to the procedure's own global loops back to its head while
    // the global holds the procedure. A build binds the global to the compiled
    // procedure; the tier, and the libraries' prebuilt tables, to the closure,
    // run compiled (`runCompiled`), whose raw entry is the compiled code. Both
    // are timed: a test of the procedure's identity held only for the first,
    // so that under the tier every such call was a call.
    name: 'self-loops',
    about: 'a tail call through a procedure\'s own global, bound to the compiled procedure and to a closure run compiled',
    overClosures: ['count-down-over'],
    definitions: `
      (define (one x) 1)
      (define (count-down n) (if (= n 0) 1 (count-down (- n 1))))
      (define (count-down-over n) (if (= n 0) 1 (count-down-over (- n 1))))
      (define key-a 'a)
      (define ten 10)
      (define hundred 100)`,
    workloads: [
      ['10 iterations, bound as a build binds it', '(count-down ten)'],
      ['10 iterations, bound as the tier binds it', '(count-down-over ten)'],
      ['100 iterations, bound as the tier binds it', '(count-down-over hundred)']
    ]
  },
  {
    // Deeper than the JavaScript stack holds compiled frames, so the frames
    // move to the heap on the way down; the interpreter keeps them there
    // anyway. Far fewer calls per timing, each being tens of thousands.
    name: 'deep-recursion',
    about: 'recursion deeper than the JavaScript stack: compiled frames move to the heap',
    scale: 1 / 4000,
    definitions: `
      (define (one x) 1)
      (define (count n) (if (= n 0) 1 (+ 0 (count (- n 1)))))
      (define key-a 'a)
      (define twenty-thousand 20000)
      (define hundred-thousand 100000)`,
    workloads: [
      ['20,000 levels deep', '(count twenty-thousand)'],
      ['100,000 levels deep', '(count hundred-thousand)']
    ]
  },
  {
    // A capture saves each compiled frame beneath it, each frame's locals in
    // an object its unit's constructor makes, and a resumed frame reads them
    // back, copying nothing. Made as object literals, V8 came to allocate
    // them where only a full collection frees them, once the system had
    // loaded, as it has here.
    name: 'captures',
    about: 'continuations: an escape from ten calls deep, and one continuation re-entered twice',
    definitions: `
      (define (one x) 1)
      (define (dive k n) (if (= n 0) (k 1) (+ 0 (dive k (- n 1)))))
      (define (escape-from n) (call/cc (lambda (k) (dive k n))))
      (define (reenter n)
        (let ((count 0) (again #f))
          (let ((v (call/cc (lambda (k) (set! again k) 0))))
            (set! count (+ count 1))
            (if (< count n) (again v) 1))))
      (define key-a 'a)
      (define three 3)
      (define ten 10)`,
    workloads: [
      ['an escape from 10 calls deep', '(escape-from ten)'],
      ['a continuation re-entered twice', '(reenter three)']
    ]
  },
  {
    // `guard` is `call/cc` around `with-exception-handler` (`control.scm`).
    // Compiled code captures a continuation by saving every compiled frame
    // beneath it, so what a guard costs can grow with the depth it is entered
    // at, whether or not anything is raised.
    name: 'guard',
    about: 'guard: a body that returns, one that raises, and a body that returns 20 calls deep',
    definitions: `
      (define (one x) 1)
      (define (guarded x) (guard (e (#t 0)) (one x)))
      (define (raising x) (guard (e ((symbol? e) 1)) (raise x)))
      (define (deep n x) (if (= n 0) (guarded x) (+ 0 (deep (- n 1) x))))
      (define (deep-plain n x) (if (= n 0) (one x) (+ 0 (deep-plain (- n 1) x))))
      (define key-a 'a)
      (define twenty 20)`,
    workloads: [
      ['a guard whose body returns', '(guarded key-a)'],
      ['one whose body raises what it catches', '(raising key-a)'],
      ['20 calls deep, no guard', '(deep-plain twenty key-a)'],
      ['20 calls deep, a guard whose body returns', '(deep twenty key-a)']
    ]
  },
  {
    // SRFI 151's operations are primitives, which work on an exact integer
    // held as a number with JavaScript's operators on numbers, 32 bits at a
    // time, and on one held as a `BigInt` with `BigInt`'s. The compiler's
    // sets of locals are such integers, and `bit-set?` is a shift and `odd?`
    // (src/extras/scheme/bitwise.scm).
    name: 'bitwise',
    about: 'SRFI 151\'s operations on exact integers within 32 bits, up to 2^53, and beyond (task 152)',
    definitions: `
      (define (one x) 1)
      (define (union a b) (if (= (%bitwise-ior a b) 0) 0 1))
      (define (meet a b) (if (= (%bitwise-and a b) -1) 0 1))
      (define (bit? index i) (if (%bit-set? index i) 1 0))
      (define (rat-add a b) (if (< (+ a b) 2) 1 0))
      (define key-a 'a)
      (define small 12345)
      (define other 678)
      (define wide 4398046511104)
      (define huge 18446744073709551616)
      (define three 3)
      (define seven 7)
      (define r1 1/3)
      (define r2 1/5)`,
    workloads: [
      ['bitwise-ior within 32 bits', '(union small other)'],
      ['bitwise-and within 32 bits', '(meet small other)'],
      ['bitwise-ior up to 2^53', '(union wide three)'],
      ['bit-set? within 32 bits', '(bit? seven small)'],
      ['bit-set? up to 2^53', '(bit? seven wide)'],
      ['bit-set? beyond 2^53', '(bit? seven huge)'],
      ['bitwise-ior beyond 2^53', '(union huge three)'],
      ['rational + and <', '(rat-add r1 r2)']
    ]
  },
  {
    // Compiled code assigns a global through an assigner made on the first
    // assignment, which finds the frame holding it and its cell once rather
    // than on every assignment (`globalAssigner` in src/compiler/runtime.js).
    name: 'globals',
    about: 'a global assigned, beside one read, including () (null) vs #f (tasks 163, P1.1)',
    definitions: `
      (define (one x) 1)
      (define counter 0)
      (define empty-list '())
      (define flag-false #f)
      (define (bump x) (set! counter x) 1)
      (define (read-counter x) (if (eq? counter 'never) 0 1))
      (define (read-empty x) (if (null? empty-list) 1 0))
      (define (read-false x) (if flag-false 0 1))
      (define key-a 'a)`,
    workloads: [
      ['a global assigned', '(bump key-a)'],
      ['a global read, for comparison', '(read-counter key-a)'],
      ['a global holding () (null-cell trap)', '(read-empty key-a)'],
      ['a global holding #f, for comparison', '(read-false key-a)']
    ]
  },
  {
    // The signs and parities are primitives, inline for a real held as a
    // number or an inexact integer's box and, for parity, an integer's lowest
    // bit ("Signs and parities" in src/compiler/inline.scm).
    name: 'signs and parities',
    about: 'zero?, positive?, odd? and even? of exact integers, an inexact real and inexact integers (tasks 164, 166)',
    definitions: `
      (define (one x) 1)
      (define (odd x) (if (odd? x) 1 0))
      (define (even x) (if (even? x) 0 1))
      (define (zero x) (if (zero? x) 0 1))
      (define (positive x) (if (positive? x) 1 0))
      (define seven 7)
      (define past-32-bits 12345678901)
      (define half .5)
      (define two 2.)
      (define key-a 'a)`,
    workloads: [
      ['odd? of a small exact integer', '(odd seven)'],
      ['even? of one past 32 bits', '(even past-32-bits)'],
      ['zero? of an exact integer', '(zero seven)'],
      ['positive? of an exact integer', '(positive seven)'],
      ['zero? of an inexact real', '(zero half)'],
      ['positive? of an inexact integer, boxed', '(positive two)'],
      ['odd? of an inexact integer, boxed', '(odd two)']
    ]
  },
  {
    // An internal definition that only a loop placed inline in its procedure
    // refers to is a local, not a box (`defined-and-captured` in
    // src/compiler/lift.scm), as `benchmarks/r7rs/src/array1.scm`'s
    // `create-x` defines the vector it fills.
    name: 'internal definitions',
    about: 'a vector defined inside a procedure and filled by its loop, beside one bound by let (task 165)',
    definitions: `
      (define (one x) 1)
      (define (filled n)
        (define v (make-vector n 0))
        (do ((i 0 (+ i 1))) ((= i n) (if (eq? (vector-ref v 0) 'never) 0 1)) (vector-set! v i i)))
      (define (filled-by-let n)
        (let ((v (make-vector n 0)))
          (do ((i 0 (+ i 1))) ((= i n) (if (eq? (vector-ref v 0) 'never) 0 1)) (vector-set! v i i))))
      (define hundred 100)
      (define key-a 'a)`,
    workloads: [
      ['a vector defined inside, filled by a do loop of 100', '(filled hundred)'],
      ['the same, bound by let, for comparison', '(filled-by-let hundred)']
    ]
  },
  {
    name: 'internal define loops',
    about: 'procedures defined inside a procedure -- a loop, a pair of mutually recursive ones, a helper called twice -- beside the same bound by named let, letrec and let',
    definitions: `
      (define (one x) 1)
      (define (sum-defined n)
        (define (loop i acc) (if (= i n) acc (loop (+ i 1) (+ acc i))))
        (loop 0 0))
      (define (sum-named-let n)
        (let loop ((i 0) (acc 0)) (if (= i n) acc (loop (+ i 1) (+ acc i)))))
      (define (parity-defined n)
        (define (ev? k) (if (= k 0) #t (od? (- k 1))))
        (define (od? k) (if (= k 0) #f (ev? (- k 1))))
        (if (ev? n) 1 0))
      (define (parity-letrec n)
        (letrec ((ev? (lambda (k) (if (= k 0) #t (od? (- k 1)))))
                 (od? (lambda (k) (if (= k 0) #f (ev? (- k 1))))))
          (if (ev? n) 1 0)))
      (define (helper-defined x)
        (define (square y) (* y y))
        (define (twice y) (+ (square y) (square (+ y 1))))
        (twice x))
      (define (helper-let x)
        (let* ((square (lambda (y) (* y y)))
               (twice (lambda (y) (+ (square y) (square (+ y 1))))))
          (twice x)))
      (define (escaping-defined x)
        (define (add y) (+ x y))
        (define (apply-twice f y) (f (f y)))
        (apply-twice add 1))
      (define (escaping-let x)
        (let* ((add (lambda (y) (+ x y)))
               (apply-twice (lambda (f y) (f (f y)))))
          (apply-twice add 1)))
      (define hundred 100)
      (define key-a 20)`,
    workloads: [
      ['a loop of 100, defined inside', '(sum-defined hundred)'],
      ['the same, a named let', '(sum-named-let hundred)'],
      ['even?/odd? of 20, defined inside', '(parity-defined key-a)'],
      ['the same, letrec', '(parity-letrec key-a)'],
      ['a helper called twice, defined inside', '(helper-defined key-a)'],
      ['the same, let*', '(helper-let key-a)'],
      ['a closure passed on, defined inside', '(escaping-defined key-a)'],
      ['the same, let*', '(escaping-let key-a)']
    ]
  },
  {
    // A unit's variables take slots of its context in the order they are
    // declared, and on ARM64 a slot more than about 29 in takes an
    // instruction more to read; since task 169 the cells come before the
    // resolvers (`global-accessors` in src/compiler/emit.scm), and in the
    // process a unit begins with the runtime's aliases. Each procedure names
    // fourteen globals and reads eight of them each call: the first eight it
    // names, or the last eight, whose cells had their resolvers between them
    // before 169. A loop that reads a global and calls nothing reads its cell
    // once, before the loop, so the reads here are a call's.
    name: 'later cells',
    about: 'eight of the fourteen globals a procedure names read each call, the last eight beside the first (task 169)',
    definitions: `
      (define (one x) 1)
      (define g1 1)
      (define g2 1)
      (define g3 1)
      (define g4 1)
      (define g5 1)
      (define g6 1)
      (define g7 1)
      (define g8 1)
      (define g9 1)
      (define g10 1)
      (define g11 1)
      (define g12 1)
      (define g13 1)
      (define g14 1)
      (define (first-eight x) (if (eq? x 'a) (+ g1 g2 g3 g4 g5 g6 g7 g8) (+ g9 g10 g11 g12 g13 g14)))
      (define (last-eight x) (if (eq? x 'never) (+ g1 g2 g3 g4 g5 g6) (+ g7 g8 g9 g10 g11 g12 g13 g14)))
      (define key-a 'a)`,
    workloads: [
      ['the last eight of fourteen globals named', '(last-eight key-a)'],
      ['the first eight, for comparison', '(first-eight key-a)']
    ]
  },
  {
    name: 'lazy',
    about: 'forcing already-forced, single delay, and iterative delay-force chains ((scheme lazy))',
    scale: 0.15,
    definitions: `
      (import (scheme lazy))
      (define (one x) 1)
      (define forced-val (delay 1))
      (define _warm (force forced-val))
      (define (force-cached x) (force forced-val))
      (define (force-fresh x) (force (delay (+ x 1))))
      (define (down-stream n)
        (if (= n 0)
            (delay 1)
            (delay-force (down-stream (- n 1)))))
      (define (force-chain x) (force (down-stream 20)))
      (define key-a 0)`,
    workloads: [
      ['force an already-forced promise', '(force-cached key-a)'],
      ['force a fresh delay', '(force-fresh key-a)'],
      ['force a 20-step delay-force chain', '(force-chain key-a)']
    ]
  },
  {
    name: 'cxr-and-list',
    about: 'compound cxr, 3-arg list construction, min/max, unary -, and division (Phase 2 inline targets)',
    definitions: `
      (define (one x) 1)
      (define (cxr-calls p) (+ (cadr p) (caddr p)))
      (define (manual-car-cdr p) (+ (car (cdr p)) (car (cdr (cdr p)))))
      (define (build-list x) (if (pair? (list x x x)) 1 0))
      (define (build-cons x) (if (pair? (cons x (cons x (cons x '())))) 1 0))
      (define (min-max-2 a b) (+ (min a b) (max a b)))
      (define (unary-neg a) (- a))
      (define (exact-div a b) (if (= (/ a b) 2) 1 0))
      (define (flonum-div a b) (if (> (/ a b) 0.0) 1 0))
      (define key-a '(1 2 3))
      (define ex-1 10)
      (define ex-2 5)
      (define fl-1 9.0)
      (define fl-2 2.0)`,
    workloads: [
      ['cadr + caddr library calls', '(cxr-calls key-a)'],
      ['manual car/cdr, for comparison', '(manual-car-cdr key-a)'],
      ['(list x x x)', '(build-list ex-1)'],
      ['nested cons, for comparison', '(build-cons ex-1)'],
      ['(min a b) + (max a b)', '(min-max-2 ex-1 ex-2)'],
      ['unary (- a) on exact int', '(unary-neg ex-1)'],
      ['exact (/ a b)', '(exact-div ex-1 ex-2)'],
      ['flonum (/ a b)', '(flonum-div fl-1 fl-2)']
    ]
  },
  {
    name: 'values-and-case-lambda',
    about: 'let-values / floor/ multiple values and multi-arity case-lambda calls (Phase 4 targets)',
    definitions: `
      (define (one x) 1)
      (define (via-let-values n)
        (let-values (((q r) (floor/ n 7)))
          (+ q r)))
      (define (via-quotient-rem n)
        (+ (quotient n 7) (remainder n 7)))
      (define cl-add
        (case-lambda
          ((a) (+ a 1))
          ((a b) (+ a b))
          ((a b c) (+ a b c))))
      (define (call-cl-1 n) (cl-add n))
      (define (call-cl-3 n) (cl-add n 2 3))
      (define key-a 25)`,
    workloads: [
      ['let-values over floor/', '(via-let-values key-a)'],
      ['separate quotient + remainder, for comparison', '(via-quotient-rem key-a)'],
      ['case-lambda 1-arg call', '(call-cl-1 key-a)'],
      ['case-lambda 3-arg call', '(call-cl-3 key-a)']
    ]
  },
  {
    name: 'hash tables',
    about: 'SRFI 125 lookups and updates through the shipped library, by kind of table and key',
    definitions: `
      (import (srfi 125) (srfi 128))
      (define (one x) 1)
      (define symbols '(alpha beta gamma delta epsilon zeta eta theta))
      (define eq-table (make-hash-table eq?))
      (define string-table (make-hash-table string=?))
      (define equal-table (make-hash-table equal?))
      (define default-table (make-hash-table (make-default-comparator)))
      (define symbol-equal-table (make-hash-table equal?))
      (define counts (make-hash-table eq?))
      (for-each (lambda (s)
                  (hash-table-set! eq-table s 1)
                  (hash-table-set! string-table (symbol->string s) 1)
                  (hash-table-set! equal-table s 1)
                  (hash-table-set! symbol-equal-table s 1)
                  (hash-table-set! equal-table (list 'node s #t) 1)
                  (hash-table-set! default-table (list 'node s #t) 1))
                symbols)
      (define key-a 'delta)
      (define key-string "delta")
      (define (eq-ref k) (hash-table-ref/default eq-table k 0))
      (define (eq-ref-thunk k) (hash-table-ref eq-table k (lambda () 0)))
      (define (eq-contains k) (if (hash-table-contains? eq-table k) 1 0))
      (define (eq-set k) (hash-table-set! eq-table k 1) 1)
      (define (count k) (hash-table-update!/default counts k (lambda (c) (+ c 1)) 0) 1)
      (define (string-ref k) (hash-table-ref/default string-table k 0))
      (define (equal-symbol-ref k) (hash-table-ref/default equal-table k 0))
      (define (symbol-equal-ref k) (hash-table-ref/default symbol-equal-table k 0))
      (define (equal-list-ref k) (hash-table-ref/default equal-table (list 'node k #t) 0))
      (define (default-list-ref k) (hash-table-ref/default default-table (list 'node k #t) 0))
      (define (list-only k) (if (pair? (list 'node k #t)) 1 0))`,
    workloads: [
      ['eq?: ref/default', '(eq-ref key-a)'],
      ['eq?: ref with a failure thunk', '(eq-ref-thunk key-a)'],
      ['eq?: contains?', '(eq-contains key-a)'],
      ['eq?: set! of a key present', '(eq-set key-a)'],
      ['eq?: update!/default, counting', '(count key-a)'],
      ['string=?: ref/default', '(string-ref key-string)'],
      ['equal?: ref/default of a symbol', '(equal-symbol-ref key-a)'],
      ['equal?, symbols only: ref/default of a symbol', '(symbol-equal-ref key-a)'],
      ['equal?: ref/default of a fresh 3-element list', '(equal-list-ref key-a)'],
      ['default comparator: ref/default of a fresh 3-element list', '(default-list-ref key-a)'],
      ['the fresh list alone, for comparison', '(list-only key-a)']
    ]
  },
  {
    name: 'async',
    about: 'async-lambda: each call\'s promise waited for, its reactions counted; "then by hand" is the same two waits written with js-promise-then',
    async: true,
    scale: 0.05,
    definitions: `
      (import (scheme-js promise))
      (define (one x) 1)
      (define key-a 3)
      (define (soon x) (js-promise-resolve x))
      (define no-wait (async-lambda (x) (+ x 1)))
      (define one-wait (async-lambda (x) (let ((v (await (soon x)))) (+ v 1))))
      (define two-waits
        (async-lambda (x)
          (let ((a (await (soon x))))
            (let ((b (await (soon (* a 2)))))
              (+ a b)))))
      (define (then-two x)
        (js-promise-then (soon x)
          (lambda (a) (js-promise-then (soon (* a 2)) (lambda (b) (+ a b))))))
      (define five-waits
        (async-lambda (x)
          (let ((a (await (soon x))))
            (let ((b (await (soon a))))
              (let ((c (await (soon b))))
                (let ((d (await (soon c))))
                  (let ((e (await (soon d))))
                    (+ a e))))))))
      (define in-argument (async-lambda (x) (+ 1 (* 2 (await (soon x))))))
      (define in-test (async-lambda (x) (if (await (soon (> x 0))) x (- x))))
      (define ten-in-a-loop
        (async-lambda (x)
          (let loop ((i 0) (acc 0))
            (if (= i 10) acc (loop (+ i 1) (+ acc (await (soon x))))))))
      (define guarded (async-lambda (x) (guard (e (#t 0)) (+ 1 (await (soon x))))))`,
    workloads: [
      ['no wait', '(no-wait key-a)'],
      ['one wait', '(one-wait key-a)'],
      ['two waits', '(two-waits key-a)'],
      ['two waits, then by hand', '(then-two key-a)'],
      ['five waits', '(five-waits key-a)'],
      ['a wait in an argument', '(in-argument key-a)'],
      ['a wait in an if\'s test', '(in-test key-a)'],
      ['ten waits in a named let', '(ten-in-a-loop key-a)'],
      ['a wait in a guard', '(guarded key-a)']
    ]
  },
  {
    name: 'call-with-values',
    about: 'call-with-values written out: compiled code checks an operand that is not a lambda written in place before calling the producer, as the primitive does',
    definitions: `
      (define (one x) 1)
      (define (produce-two) (values key-a 1))
      (define (both-written n)
        (call-with-values (lambda () (values n 1)) (lambda (a b) (+ a b))))
      (define (both-given p c) (call-with-values p c))
      (define (consumer-given n c)
        (call-with-values (lambda () (values n 1)) c))
      (define key-a 25)`,
    workloads: [
      ['both written in place, nothing checked', '(both-written key-a)'],
      ['both given, both checked', '(both-given produce-two +)'],
      ['the consumer given, it checked', '(consumer-given key-a +)']
    ]
  },
  {
    name: 'apply',
    about: 'apply of the primitive: the procedure called with the list\'s elements, a short list taken apart into the call, beside a direct call',
    definitions: `
      (define (one x) 1)
      (define (two a b) (if (eq? a b) 0 1))
      (define (gathered . all) (if (null? all) 0 1))
      (define (direct f) (if (eq? (f key-a key-b) 0) 0 1))
      (define (applied f l) (if (eq? (apply f l) 0) 0 1))
      (define (applied-1 f a l) (if (eq? (apply f a l) 0) 0 1))
      (define (applied-in-tail f l) (apply f l))
      (define (sum-of l) (if (= (apply + l) 0) 0 1))
      (define (gather-all l) (apply gathered l))
      (define key-a 'a)
      (define key-b 'b)
      (define both (list 'a 'b))
      (define second (list 'b))
      (define ten-numbers (list 1 2 3 4 5 6 7 8 9 10))`,
    workloads: [
      ['a direct call of two arguments, for comparison', '(direct two)'],
      ['apply to a list of two', '(applied two both)'],
      ['one argument before a list of one', '(applied-1 two key-a second)'],
      ['from tail position', '(applied-in-tail two both)'],
      ['a primitive: + of a list of ten', '(sum-of ten-numbers)'],
      ['a rest parameter: a list of ten', '(gather-all ten-numbers)']
    ]
  },
  {
    name: 'let-values',
    about: 'let-values, let*-values and define-values, whose producer and consumer are lambdas written in place: values from a call spread into the consumer, a loop receiving values, two clauses, and a body\'s definitions of values',
    definitions: `
      (define (one x) 1)
      (define (pair-of n) (values n (+ n 1)))
      (define (from-call n)
        (let-values (((a b) (pair-of n))) (+ a b)))
      (define (one-from-call n)
        (let-values (((a) (one n))) a))
      (define (two-clauses n)
        (let-values (((a b) (pair-of n)) ((c) (one n))) (+ a b c)))
      (define (sequential n)
        (let*-values (((a b) (pair-of n)) ((c d) (pair-of a))) (+ b d)))
      (define (values-loop n)
        (let loop ((i 0) (acc 0))
          (if (= i n)
              acc
              (let-values (((a b) (pair-of i)))
                (loop (+ i 1) (+ acc a b))))))
      (define (defined-values n)
        (define-values (q r) (floor/ n 7))
        (+ q r))
      (define key-a 25)`,
    workloads: [
      ['two values from a call', '(from-call key-a)'],
      ['one value from a call', '(one-from-call key-a)'],
      ['two clauses', '(two-clauses key-a)'],
      ['let*-values, two clauses', '(sequential key-a)'],
      ['a loop of 100 receiving two values', '(values-loop 100)'],
      ['define-values of floor/ in a body', '(defined-values key-a)']
    ]
  },
  {
    name: 'match-and-quasiquote',
    about: 'SRFI 241 match dispatch, quasiquote constant tails, and equal? on literals (Phase 4 targets)',
    scale: 0.25,
    definitions: `
      (import (srfi 241))
      (define (one x) 1)
      (define (match-ast expr)
        (match expr
          ((add ,a ,b) (guard (number? a) (number? b)) (+ a b))
          ((mul ,a ,b) (guard (number? a) (number? b)) (* a b))
          (,_ 0)))
      (define (qq-const-tail x)
        (if (pair? \`(tag ,x a b c)) 1 0))
      (define (lit-equal? x)
        (if (equal? x '(a b 3)) 1 0))
      (define key-a '(add 2 3))
      (define key-other '(sub 2 3))
      (define key-eq '(a b 3))`,
    workloads: [
      ['SRFI 241 guarded AST match', '(match-ast key-a)'],
      ['the same match, reaching its third clause', '(match-ast key-other)'],
      ['quasiquote with constant list tail', '(qq-const-tail key-a)'],
      ['equal? against 3-element list literal', '(lit-equal? key-eq)']
    ]
  },
  {
    name: 'literal-comparisons',
    about: 'equal?, memv and member against a literal, in a program, where (scheme base)\'s are taken for good',
    imports: '(import (scheme base))',
    definitions: `
      (define (one x) 1)
      (define (lit-equal? x)
        (if (equal? x '(a b 3)) 1 0))
      (define (lit-memv x)
        (if (memv x '(zero nil)) 1 0))
      (define (lit-member x)
        (if (member x '((a 1) (b 2))) 1 0))
      (define key-a '(a b 3))
      (define key-near '(a b 4))
      (define key-nil 'nil)
      (define key-b2 (list 'b 2))`,
    workloads: [
      ['equal? against a list of three, equal', '(lit-equal? key-a)'],
      ['equal? against a list of three, not at its end', '(lit-equal? key-near)'],
      ['memv of the second of two symbols', '(lit-memv key-nil)'],
      ['member of the second of two lists', '(lit-member key-b2)']
    ]
  },
  {
    // Calls of library procedures given a lambda written in place, rewritten
    // as the procedures' loops (src/compiler/cp0.scm), each beside the same
    // call through a variable, which is not; the compositions of car and cdr;
    // and a procedure over no variables, made once, beside one over a
    // variable, made each time.
    name: 'library rewrites',
    about: 'map, filter, any, fold, vector-fold of a lambda, cadr, and a procedure over nothing, in a program',
    imports: '(import (scheme base) (scheme cxr) (srfi 1) (srfi 133))',
    definitions: `
      (define (one x) 1)
      (define (map-in-place l) (car (map (lambda (x) (+ x 1)) l)))
      (define (map-through l) (let ((m map)) (car (m (lambda (x) (+ x 1)) l))))
      (define (filter-in-place l) (car (filter (lambda (x) (odd? x)) l)))
      (define (filter-through l) (let ((f filter)) (car (f (lambda (x) (odd? x)) l))))
      (define (any-in-place l) (any (lambda (x) (and (> x 9) x)) l))
      (define (any-through l) (let ((f any)) (f (lambda (x) (and (> x 9) x)) l)))
      (define (fold-in-place l) (fold (lambda (x acc) (+ x acc)) 0 l))
      (define (fold-through l) (let ((f fold)) (f (lambda (x acc) (+ x acc)) 0 l)))
      (define (vector-fold-in-place v) (vector-fold (lambda (acc x) (+ x acc)) 0 v))
      (define (vector-fold-through v) (let ((f vector-fold)) (f (lambda (acc x) (+ x acc)) 0 v)))
      (define (cxr-calls p) (+ (cadr p) (caddr p) (cadddr p)))
      (define (compare-with f a b) (if (f a b) 1 0))
      (define (over-nothing a b) (compare-with (lambda (x y) (< x y)) a b))
      (define (over-a-variable a b) (compare-with (lambda (x y) (< x b)) a b))
      (define key-a '(1 2 3 4 5 6 7 8 9 10))
      (define key-v #(1 2 3 4 5 6 7 8 9 10))
      (define ex-1 1)
      (define ex-2 2)`,
    workloads: [
      ['map of a lambda, ten elements', '(map-in-place key-a)'],
      ['map of it through a variable, for comparison', '(map-through key-a)'],
      ['filter of a lambda, ten elements', '(filter-in-place key-a)'],
      ['filter of it through a variable, for comparison', '(filter-through key-a)'],
      ['any of a lambda, to the tenth', '(any-in-place key-a)'],
      ['any of it through a variable, for comparison', '(any-through key-a)'],
      ['fold of a lambda, ten elements', '(fold-in-place key-a)'],
      ['fold of it through a variable, for comparison', '(fold-through key-a)'],
      ['vector-fold of a lambda, ten elements', '(vector-fold-in-place key-v)'],
      ['vector-fold of it through a variable, for comparison', '(vector-fold-through key-v)'],
      ['cadr, caddr and cadddr', '(cxr-calls key-a)'],
      ['passing a procedure over no variables', '(over-nothing ex-1 ex-2)'],
      ['passing one over a variable, for comparison', '(over-a-variable ex-1 ex-2)']
    ]
  },
  {
    // `map` gathers its results in reverse and reverses them at the end
    // (src/core/scheme/list.scm), and so does its rewriting as a loop where
    // its procedure is a lambda written in place (src/compiler/cp0.scm): the
    // library's through a local holding it, the rewrite's where the lambda is
    // the operand, each over ten elements and a thousand, and the library's
    // over two lists. A change to how `map` builds its list is measured here.
    name: 'map',
    about: 'map of a lambda, rewritten as a loop, and through a variable, the library\'s, over ten and a thousand elements, and of two lists',
    imports: '(import (scheme base) (srfi 1))',
    scale: 0.05,
    definitions: `
      (define (one x) 1)
      (define (map-in-place l) (car (map (lambda (x) (+ x 1)) l)))
      (define (map-through l) (let ((m map)) (car (m (lambda (x) (+ x 1)) l))))
      (define (map-two-through l) (let ((m map)) (car (m + l l))))
      (define key-a '(1 2 3 4 5 6 7 8 9 10))
      (define key-k (iota 1000))`,
    workloads: [
      ['a lambda, ten elements', '(map-in-place key-a)'],
      ['through a variable, ten elements', '(map-through key-a)'],
      ['a lambda, a thousand elements', '(map-in-place key-k)'],
      ['through a variable, a thousand elements', '(map-through key-k)'],
      ['two lists through a variable, ten elements', '(map-two-through key-a)']
    ]
  },
  {
    // A call of a small procedure the program defines, assigned nowhere, is
    // written as the procedure's body (src/compiler/cp0.scm): simplex's
    // `matrix-ref` (benchmarks/r7rs/src/simplex.scm) and an accessor in a
    // loop, as maze's `cell:walls`. Each beside the same calls through a
    // local holding the procedure, which are not. The two are bound as the
    // tier binds them, closures run compiled, which keep the lambda a call
    // is written as; the baseline's `one`, bound to compiled code, is called.
    name: 'small procedures',
    about: 'calls of small procedures the program defines, written as their bodies, and through a variable',
    imports: '(import (scheme base))',
    overClosures: ['matrix-ref', 'cell-walls'],
    definitions: `
      (define (one x) 1)
      (define key-a '(1 2 3 4 5 6 7 8 9 10))
      (define (matrix-ref m i j) (vector-ref (vector-ref m i) j))
      (define (corners m) (+ (matrix-ref m 0 0) (matrix-ref m 0 1) (matrix-ref m 1 0) (matrix-ref m 1 1)))
      (define (corners-through m)
        (let ((ref matrix-ref)) (+ (ref m 0 0) (ref m 0 1) (ref m 1 0) (ref m 1 1))))
      (define (cell-walls c) (vector-ref c 1))
      (define (walls cells)
        (let loop ((i 0) (n 0))
          (if (= i (vector-length cells)) n (loop (+ i 1) (+ n (cell-walls (vector-ref cells i)))))))
      (define (walls-through cells)
        (let ((get cell-walls))
          (let loop ((i 0) (n 0))
            (if (= i (vector-length cells)) n (loop (+ i 1) (+ n (get (vector-ref cells i))))))))
      (define key-m (vector (vector 1 2) (vector 3 4)))
      (define key-cells (vector (vector 0 1) (vector 0 2) (vector 0 3) (vector 0 4) (vector 0 5)
                                (vector 0 6) (vector 0 7) (vector 0 8) (vector 0 9) (vector 0 10)))`,
    workloads: [
      ['matrix-ref of a vector of vectors, four calls', '(corners key-m)'],
      ['the same calls through a variable, for comparison', '(corners-through key-m)'],
      ['an accessor in a loop, ten elements', '(walls key-cells)'],
      ['the same through a variable, for comparison', '(walls-through key-cells)']
    ]
  }
];

/**
 * The loop around one call: adds up what the call returns, `n` times.
 * @param {string} name - The loop procedure's name.
 * @param {string} call - The call expression.
 * @returns {string} Its definition.
 */
function loopDefinition(name, call) {
  return `(define (${name} n)
            (let loop ((i 0) (acc 0))
              (if (= i n) acc (loop (+ i 1) (+ acc ${call})))))`;
}

/**
 * The environment a group is defined in: for a group that names `imports`, a
 * program's of those imports; otherwise the benchmark interpreter's.
 * @param {Object} group - The group.
 * @param {Object} interpreter - The interpreter.
 * @param {Object} env - Its environment, from `withBenchmarkInterpreter`.
 * @returns {Object} The environment.
 */
function groupEnvironment(group, interpreter, env) {
  return group.imports ? programEnvironment(parse(group.imports), analyze, interpreter, env).env : env;
}

/**
 * Analyzes a form in an environment, under the environment's scope where it
 * has one, as a program's forms are (`runProgramForm` in
 * src/core/interpreter/library_loader.js), so that the names it defines are
 * the program's own.
 * @param {*} form - The form, as read.
 * @param {Object} env - The environment.
 * @returns {Object} The analyzed form.
 */
function analyzeIn(form, env) {
  const scope = env.libraryScope;
  if (scope === undefined) return analyze(form, env);
  globalContext.pushDefiningScope(scope);
  try {
    return analyze(form, env);
  } finally {
    globalContext.popDefiningScope();
  }
}

/**
 * Defines a group in an environment, compiled or interpreted. Compiled, a
 * procedure is bound as a build binds it, to the compiled procedure, but one
 * the group names in `overClosures`, which is bound as the tier binds it: the
 * closure, defined interpreted, then run compiled; and the methods of the
 * classes it names in `methodsOf` are compiled as the tier compiles them, each
 * over itself.
 * @param {Object} group - The group.
 * @param {boolean} compiled - Whether to compile its procedures.
 * @param {Object} interpreter - The interpreter.
 * @param {Object} env - Its environment, from `withBenchmarkInterpreter`.
 */
function build(group, compiled, interpreter, env) {
  const loops = [['baseline', '(one key-a)'], ...group.workloads]
    .map(([, call], i) => (group.async ? `(define (workload-${i}) ${call})` : loopDefinition(`workload-${i}`, call)));
  for (const form of parse(group.definitions + loops.join('\n'))) {
    const ast = analyzeIn(form, env);
    const overClosure = compiled && (group.overClosures ?? []).includes(ast.name);
    const result = compiled && !overClosure ? tryCompileDefinition(ast, env) : { compiled: false };
    if (result.compiled) {
      env.define(result.name, result.procedure);
    } else {
      // A procedure the tier declined would measure the interpreter under
      // the compiled tier's name.
      if (compiled && !overClosure && (ast.valueExpr ?? ast.value) instanceof LambdaNode) {
        throw new Error(`the tier declined ${ast.name}: ${result.reason}`);
      }
      interpreter.run(ast, env, [], undefined, { jsAutoConvert: 'raw' });
      if (overClosure) {
        const closure = env.lookup(ast.name);
        const outcome = tryCompileClosure(closure, ast.name);
        if (!outcome.compiled) throw new Error(`the tier declined ${ast.name}: ${outcome.reason}`);
        runCompiled(closure, outcome.procedure);
      }
    }
  }
  if (!compiled) return;
  for (const name of group.methodsOf ?? []) {
    const prototype = env.lookup(name).prototype;
    for (const method of Object.getOwnPropertyNames(prototype)) {
      const closure = prototype[method];
      if (!isSchemeClosure(closure)) continue;
      const outcome = tryCompileClosure(closure, method);
      if (!outcome.compiled) throw new Error(`the tier declined ${name}.${method}: ${outcome.reason}`);
      runCompiled(closure, outcome.procedure);
    }
  }
}

/**
 * Times a loop: the best of several runs, in nanoseconds per call.
 * @param {Object} interpreter - The interpreter to run it with.
 * @param {Object} env - The environment it is defined in.
 * @param {string} loop - The loop procedure's name.
 * @param {number} ops - Calls per run.
 * @returns {{ns: number, total: *}} Per-call time, and the loop's result.
 */
function time(interpreter, env, loop, ops) {
  // Called by the interpreter, as a program calls compiled code: compiled code
  // may move its frames to the heap only beneath the interpreter, which the
  // deep recursion group needs. One entry per run, not per call. `settle` runs
  // out a tail call the loop may end in.
  const call = (n) => settle(interpreter.run(
    analyze(parse(`(${loop} ${n})`)[0], env), env, [], undefined, { jsAutoConvert: 'raw' }));
  call(Math.max(1, Math.floor(ops / 10)));
  let best = Infinity;
  let total;
  for (let r = 0; r < RUNS; r++) {
    const start = process.hrtime.bigint();
    total = call(ops);
    best = Math.min(best, Number(process.hrtime.bigint() - start) / ops);
  }
  return { ns: best, total };
}

/**
 * Times an async group's workload: the best of several runs, in nanoseconds
 * per call, each call's promise waited for before the next call is made.
 * @param {Object} env - The environment it is defined in.
 * @param {string} workload - The name of the procedure of no arguments that
 *   makes the call.
 * @param {number} ops - Calls per run.
 * @returns {Promise<{ns: number, total: number}>} Per-call time, and the sum of
 *   what the promises fulfilled with.
 */
async function timeAsync(env, workload, ops) {
  const thunk = env.lookup(workload);
  const run = async (n) => {
    let total = 0;
    for (let i = 0; i < n; i++) total += Number(schemeToJs(await callSchemeProcedure(thunk, [])));
    return total;
  };
  await run(Math.max(1, Math.floor(ops / 10)));
  let best = Infinity;
  let total;
  for (let r = 0; r < RUNS; r++) {
    const start = process.hrtime.bigint();
    total = await run(ops);
    best = Math.min(best, Number(process.hrtime.bigint() - start) / ops);
  }
  return { ns: best, total };
}

/**
 * Net per-call figures from a group's raw ones, the baseline subtracted.
 * Totals scale with the count, so they are compared per call: as JavaScript
 * numbers, which an inexact integer, boxed, is not until converted.
 * @param {Array<{label: string, ns: number, total: *}>} raw - The raw figures.
 * @param {number} ops - Calls per run.
 * @returns {Array<{label: string, ns: number, perCall: number}>}
 */
function net(raw, ops) {
  return raw.map((r) => ({
    label: r.label,
    ns: r.label === 'baseline' ? r.ns : r.ns - raw[0].ns,
    perCall: Number(schemeToJs(r.total)) / ops
  }));
}

/**
 * Measures one group in one tier.
 *
 * An async group is built in the benchmark's library registry, which is left
 * when `withBenchmarkInterpreter` returns, and timed after: its promises
 * settle only once the code running now has returned. What their reactions
 * run was expanded and compiled while the registry was current, and needs
 * nothing of it.
 *
 * @param {Object} group - The group.
 * @param {boolean} compiled - Which tier.
 * @returns {Array<{label: string, ns: number, perCall: number}>|Promise} Net
 *   per-call figures, or, for an async group, a promise of them.
 */
function measure(group, compiled) {
  const ops = Math.max(5, Math.floor((compiled ? OPS : INTERPRETER_OPS) * (group.scale ?? 1)));
  const labels = ['baseline', ...group.workloads.map(([label]) => label)];
  if (group.async) {
    const env = withBenchmarkInterpreter({ compileStdlib: true }, ({ interpreter, env }) => {
      const where = groupEnvironment(group, interpreter, env);
      build(group, compiled, interpreter, where);
      return where;
    });
    return (async () => {
      const raw = [];
      for (let i = 0; i < labels.length; i++) {
        raw.push({ label: labels[i], ...(await timeAsync(env, `workload-${i}`, ops)) });
      }
      return net(raw, ops);
    })();
  }
  return withBenchmarkInterpreter({ compileStdlib: true }, ({ interpreter, env }) => {
    const where = groupEnvironment(group, interpreter, env);
    build(group, compiled, interpreter, where);
    return net(labels.map((label, i) => ({ label, ...time(interpreter, where, `workload-${i}`, ops) })), ops);
  });
}

const fmt = (ns) => ns.toFixed(1).padStart(10);
const results = {};
console.log(`best of ${RUNS}; ns per call, the baseline loop subtracted `
  + `(${OPS} calls compiled, ${INTERPRETER_OPS} interpreted)\n`);

for (const group of GROUPS) {
  if (ONLY && group.name !== ONLY) continue;
  const compiled = await measure(group, true);
  const interpreted = await measure(group, false);
  results[group.name] = compiled.map((c, i) => ({
    label: c.label, compiled: c.ns, interpreted: interpreted[i].ns
  }));

  console.log(`## ${group.name} -- ${group.about}\n`);
  console.log(`${''.padEnd(42)}${'compiled'.padStart(10)}${'interpreted'.padStart(12)}`);
  for (let i = 0; i < compiled.length; i++) {
    const c = compiled[i];
    const agree = c.perCall === interpreted[i].perCall;
    console.log(`${c.label.padEnd(42)}${fmt(c.ns)}  ${fmt(interpreted[i].ns)}`
      + (agree ? '' : `   TIERS DISAGREE: ${c.perCall} vs ${interpreted[i].perCall}`));
  }
  console.log('');
}

if (args.includes('--json')) console.log(JSON.stringify(results, null, 2));
