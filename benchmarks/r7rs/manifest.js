/**
 * Manifest for the canonical R7RS benchmark suite vendored in this directory.
 *
 * ## What the fields mean
 *
 * `workload` is the field that matters most and the reason this manifest exists
 * rather than a bare list of filenames. The eight microbenchmarks in
 * `benchmarks/programs/` turned out to be overfitted to the optimizations
 * chosen against them -- 98% of their calls landed on a primitive the compiler
 * inlines, against 34% in the repository's test files. The
 * defence against repeating that is not a larger suite but a *classified* one:
 * report each workload class separately and never blend them into one number,
 * so that an optimization which helps hot fixnum loops and does nothing for
 * string processing reads as exactly that.
 *
 * `params` supplies replacement text for everything after the repetition count
 * when the canonical size is out of reach. Canonical `fib` is five repetitions
 * of `fib(40)`, which takes Gambit's interpreter 143 seconds and this
 * implementation rather longer. Where `params` is null the canonical input file
 * is used unchanged and results are directly comparable to the numbers
 * published in `ecraven/r7rs-benchmarks`.
 *
 * Every replacement parameter set was sized here, and **its expected result was
 * derived from Gambit, not from our own output** -- a benchmark whose expected
 * value came from the implementation under test cannot detect that the
 * implementation is wrong.
 *
 * `check` exists because these programs are a correctness corpus as well as a
 * timing one -- `tests/programs/program_correctness_tests.js` runs every one of
 * them once and asserts the answer, which is how three compiler defects were
 * found that 2,344 unit tests missed. A test target has to be fast enough to
 * run on every commit, and `nboyer` and `sboyer` alone are 82 of the suite's
 * 141 seconds. Where `check` is present the correctness pass uses it and the
 * timed suite ignores it, so shrinking a check size cannot quietly shrink a
 * benchmark.
 *
 * `status` is `'ok'` for programs that run and agree, `'slow'` for programs
 * that run but have no parameter that can be reduced without changing what they
 * measure, and `'blocked'` for programs this implementation cannot run yet. The
 * blocked entries are kept rather than dropped: each is the evidence for a gap,
 * and becomes available the moment its gap closes, as `gcbench`, `matrix` and
 * `slatex` did when the harness read them with dot notation off.
 */

/**
 * @typedef {Object} R7rsBenchmark
 * @property {string} name - Program name, matching `src/<name>.scm`.
 * @property {string} workload - Workload class; see `WORKLOADS`.
 * @property {string|null} params - Replacement text for everything after the
 *   repetition count, or null to use the canonical input verbatim.
 * @property {string} status - `'ok'`, `'slow'` or `'blocked'`.
 * @property {string} [check] - Replacement text for the *correctness* pass,
 *   when the benchmark size is too slow to run on every commit. Same form as
 *   `params`, and its expected result comes from Gambit for the same reason.
 * @property {string} [note] - Why the size was changed, or what blocks it.
 * @property {boolean} [inMeans] - False for a program that runs but measures
 *   nothing worth averaging, which a comparison reports and leaves out of its
 *   means.
 * @property {boolean} [ignoresCount] - True for a program that does its work
 *   once whatever the repetition count, which it passes nowhere: `equal`, whose
 *   first input is the size of its circular case, commented out upstream. It is
 *   run at a count of one, so that its time is not divided by a count it never
 *   repeated.
 * @property {string} [suite] - `'modern'` for a program of the modern suite,
 *   written here in the idioms R7RS and its SRFIs added; otherwise, a program
 *   of the canonical suite. A comparison reports the two apart and together.
 * @property {boolean} [writesFiles] - True for a program that writes many
 *   files where it runs, which then runs in a directory of its own
 *   (`workingDirectory` in `benchmarks/lib/r7rs_protocol.js`).
 */

/**
 * Workload classes, with what each one is meant to stress.
 *
 * These are reported separately and never averaged together. There is no
 * "average Scheme program" to weight them against, so a blended figure would
 * bake a guess about an unknown target workload into every future decision.
 * @type {Object<string, string>}
 */
export const WORKLOADS = {
  call: 'Procedure call and recursion throughput',
  fixnum: 'Small exact-integer arithmetic',
  bignum: 'Arbitrary-precision exact arithmetic',
  flonum: 'Inexact real and complex arithmetic',
  list: 'Pairs, symbols and symbolic processing',
  vector: 'Vectors, bytevectors and records',
  string: 'Strings, characters and text',
  continuation: 'call/cc and dynamic-wind'
};

/** @type {R7rsBenchmark[]} */
export const R7RS_BENCHMARKS = [
  // --- Procedure call throughput -------------------------------------------
  {
    name: 'fib', workload: 'call', status: 'ok', params: '25\n75025',
    note: 'canonical is fib(40); Gambit\'s interpreter needs 143 s for the canonical run'
  },
  {
    name: 'tak', workload: 'call', status: 'ok', params: '18\n12\n6\n7',
    note: 'the "older inputs" documented in the canonical input file'
  },
  {
    name: 'takl', workload: 'call', status: 'ok',
    params: '(18 17 16 15 14 13 12 11 10 9 8 7 6 5 4 3 2 1)\n'
      + '(12 11 10 9 8 7 6 5 4 3 2 1)\n'
      + '(6 5 4 3 2 1)\n7',
    note: 'list-based tak, sized to match our `tak` entry at 18/12/6. The expected '
      + 'value is the LENGTH of the result list, not the list -- the program compares '
      + '(length result). The "old inputs" documented in the canonical file are '
      + 'tak(32,16,8), which is far larger than it looks and did not finish here in two '
      + 'minutes -- a sizing mistake on our side, not an implementation pathology'
  },
  {
    name: 'ack', workload: 'call', status: 'ok', params: '3\n6\n509',
    note: 'canonical is ack(3,12); expected value derived from Gambit'
  },
  {
    name: 'cpstak', workload: 'call', status: 'ok', params: '18\n12\n6\n7',
    note: 'the "older inputs" documented in the canonical input file; CPS-converted tak, '
      + 'no call/cc but deep closure chains'
  },
  { name: 'deriv', workload: 'call', status: 'ok', params: null },
  { name: 'divrec', workload: 'call', status: 'ok', params: null },
  { name: 'diviter', workload: 'call', status: 'ok', params: null },

  // --- Exact integer arithmetic --------------------------------------------
  { name: 'sum', workload: 'fixnum', status: 'ok', params: null },
  { name: 'primes', workload: 'fixnum', status: 'ok', params: null },
  {
    name: 'nqueens', workload: 'fixnum', status: 'ok', params: '9\n352',
    note: 'canonical is 13; expected value derived from Gambit'
  },
  { name: 'puzzle', workload: 'fixnum', status: 'ok', params: null },
  { name: 'pi', workload: 'bignum', status: 'ok', params: null },
  { name: 'chudnovsky', workload: 'bignum', status: 'ok', params: null },

  // --- Inexact arithmetic ---------------------------------------------------
  {
    name: 'fibfp', workload: 'flonum', status: 'ok', params: '25.\n75025.',
    note: 'canonical is fibfp(35.0); expected value derived from Gambit'
  },
  { name: 'sumfp', workload: 'flonum', status: 'ok', params: null },
  { name: 'mbrot', workload: 'flonum', status: 'ok', params: null },
  { name: 'mbrotZ', workload: 'flonum', status: 'ok', params: null, note: 'complex numbers' },
  {
    name: 'fft', workload: 'flonum', status: 'ok', params: '16384\n0.0\n0.0',
    note: 'canonical is 65536; flonum vector work'
  },
  { name: 'simplex', workload: 'flonum', status: 'ok', params: null },
  { name: 'pnpoly', workload: 'flonum', status: 'ok', params: null },
  {
    name: 'ray', workload: 'flonum', status: 'slow', params: null,
    note: 'no parameter reduces without changing the scene; ~9 s per iteration here'
  },
  {
    name: 'nucleic', workload: 'flonum', status: 'slow', params: null,
    note: 'takes no size parameter; ~6.5 s per iteration here'
  },

  // --- Symbolic processing --------------------------------------------------
  { name: 'browse', workload: 'list', status: 'ok', params: null },
  { name: 'destruc', workload: 'list', status: 'ok', params: null },
  { name: 'peval', workload: 'list', status: 'ok', params: null },
  { name: 'scheme', workload: 'list', status: 'ok', params: null },
  {
    name: 'maze', workload: 'list', status: 'ok', params: null,
    note: 'dig-maze escapes with (quit #f) and the escape unwinds past make-maze, which '
      + 'never mentions call/cc itself. The whole-program continuation analysis declines '
      + 'the procedures on that path -- 60 of 69 definitions compile -- so the answer is '
      + 'correct under both tiers and the escape route stays interpreted'
  },
  { name: 'mazefun', workload: 'list', status: 'ok', params: null },
  { name: 'quicksort', workload: 'list', status: 'ok', params: null },
  {
    name: 'conform', workload: 'list', status: 'slow', params: null,
    note: 'takes no size parameter; ~4 s per iteration here'
  },
  {
    name: 'earley', workload: 'list', status: 'ok', params: '10\n4862',
    note: 'canonical is 15; expected value derived from Gambit'
  },
  {
    name: 'graphs', workload: 'list', status: 'ok', params: '5\n596',
    note: 'canonical is 7; expected value derived from Gambit'
  },
  {
    name: 'lattice', workload: 'list', status: 'ok', params: '33\n10',
    note: 'canonical is 44; the program accepts only 33/44/45/54/55'
  },
  {
    name: 'nboyer', workload: 'list', status: 'ok', params: '2\n1813975',
    check: '0\n95024',
    note: 'canonical is 5; expected value derived from Gambit. The check size is 0 '
      + 'rather than 2 because size 2 takes 39 s across both tiers and size 0 takes '
      + '2.7 s for the same coverage of the program'
  },
  {
    name: 'sboyer', workload: 'list', status: 'ok', params: '2\n1813975',
    check: '0\n95024',
    note: 'canonical is 5; the shared-structure variant of nboyer'
  },
  {
    name: 'paraffins', workload: 'list', status: 'ok', params: '17\n24894',
    note: 'canonical is 23; expected value derived from Gambit'
  },
  {
    name: 'compiler', workload: 'list', status: 'ok', params: null,
    note: 'an old version of Gambit\'s compiler, compiling a small program to m68000 '
      + 'assembly text: the largest program upstream, 459 KB. Mostly pairs -- 59% of its '
      + 'calls -- with strings under 4%. Blocked on string-set! until strings became mutable'
  },
  {
    name: 'sjscompiler', workload: 'list', status: 'ok', params: null,
    note: 'this implementation\'s own compiler, compiling to JavaScript the procedures of its '
      + 'lowering pass: made from src/compiler/ by benchmarks/r7rs/sjscompiler/make.scm, with '
      + 'what R7RS-small lacks given by each Scheme\'s glue (glue/sjscompiler/); reads '
      + 'inputs/sjscompiler.data. Mostly pairs and symbols, and strings for the JavaScript. Its '
      + 'expected result is this implementation\'s compiler\'s, since the program is that compiler; '
      + 'Gambit, Racket, Chez, Chibi, Guile and Kawa give the same'
  },
  {
    name: 'triangl', workload: 'list', status: 'slow', params: null,
    note: 'the parameters are board positions, not a size; ~18 s per iteration here'
  },

  {
    name: 'equal', workload: 'list', status: 'slow', params: null, ignoresCount: true,
    note: 'large and deep structures, shared and not; its circular case is commented out '
      + 'upstream, and the count, which only that case read, repeats nothing; ~1.9 s a run '
      + 'built ahead of time'
  },

  // --- Vectors and bytevectors ---------------------------------------------
  {
    name: 'array1', workload: 'vector', status: 'ok', params: '100000\n100000',
    note: 'canonical is 1000000'
  },
  {
    name: 'bv2string', workload: 'vector', status: 'ok', params: '300\n300\n0',
    note: 'canonical is 1000/1000; bytevector/string conversion'
  },

  {
    name: 'matrix', workload: 'vector', status: 'ok', params: null,
    note: 'names like `node.left` are R7RS identifiers; the harness reads every program '
      + 'with dot notation off (`#!no-dot-notation`)'
  },
  {
    name: 'gcbench', workload: 'vector', status: 'slow', params: null,
    note: 'record accessors named `node.left`, read with dot notation off; no parameter '
      + 'reduces it, and an iteration takes ~107 s interpreted, ~6.4 s compiled'
  },

  // --- Strings and text -----------------------------------------------------
  { name: 'string', workload: 'string', status: 'ok', params: null },
  { name: 'read1', workload: 'string', status: 'ok', params: null, note: 'reads inputs/parsing.data' },
  {
    name: 'parsing', workload: 'string', status: 'ok', params: null,
    note: 'blocked until read-char and peek-char returned characters rather than strings'
  },

  {
    name: 'slatex', workload: 'string', status: 'ok', params: null, writesFiles: true,
    note: '`slatex.ormap` and friends, read with dot notation off. Typesets inputs/slatex-data/test.tex, '
      + "SLaTeX's manual, writing auxiliary files into outputs/; its check accepts any result, as "
      + "upstream's does"
  },

  // --- Continuations --------------------------------------------------------
  {
    name: 'ctak', workload: 'continuation', status: 'ok', params: '18\n12\n6\n7',
    note: 'the "old inputs" documented in the canonical input file'
  },
  {
    name: 'fibc', workload: 'continuation', status: 'ok', params: '20\n6765',
    note: 'canonical is 30; expected value derived from Gambit'
  },
  {
    name: 'dynamic', workload: 'continuation', status: 'ok', params: null,
    note: 'dynamic-wind through a type-inference pass; reads inputs/dynamic.data'
  },

  // --- The modern suite ------------------------------------------------------
  // Programs written for this implementation (benchmarks/modern/) in the idioms
  // R7RS and its SRFIs added, which the canonical programs, written before
  // them, do not use: records, case-lambda, multiple values, (scheme lazy),
  // hash tables and comparators, SRFI 152's strings, and SRFI 241's match. Each
  // is here in the suite's form, its size and answer read as the others are;
  // what R7RS-small lacks each Scheme's glue gives (glue/<program>/), from its
  // own libraries where it has them. Their expected results are Gambit's.
  {
    name: 'modular-adt', workload: 'call', status: 'ok', params: null, suite: 'modern',
    check: '200\n20849',
    note: 'three small abstract data types -- 2D vectors, shapes, a scene -- as records '
      + 'with case-lambda constructors, the scene a vector built by SRFI 133\'s vector-unfold '
      + 'and queried by its vector-fold. Calls through small procedures, mostly'
  },
  {
    name: 'values-pipeline', workload: 'fixnum', status: 'ok', params: null, suite: 'modern',
    check: '1000\n21852893',
    note: 'a loop of stages that each return several values -- let-values, let*-values, '
      + 'define-values, floor/ and truncate/ -- inside letrec* and internal defines'
  },
  {
    name: 'lazy-streams', workload: 'call', status: 'ok', params: null, suite: 'modern',
    check: '2000\n9002000',
    note: 'a stream pipeline of (scheme lazy)\'s delay, delay-force and force over long '
      + 'streams, whose iterative forcing must run in constant space'
  },
  {
    name: 'hash-text', workload: 'string', status: 'ok', params: null, suite: 'modern',
    check: '100\n15727',
    note: 'SRFI 125 hash tables keyed by symbols, strings and lists, under SRFI 128 '
      + 'comparators, and SRFI 152\'s string-split, string-join, string-contains and '
      + 'string-prefix?, around string-append of many arguments'
  },
  {
    name: 'symbolic-rewriter', workload: 'list', status: 'ok', params: null, suite: 'modern',
    check: '60\n5403',
    note: 'an AST simplifier written with SRFI 241\'s match -- literals, guards, ellipses '
      + 'and catamorphisms -- quasiquote, SRFI 2\'s and-let*, SRFI 26\'s cut, guard, '
      + 'parameterize, and a 64-clause case a macro writes'
  },

  // --- Blocked: this implementation cannot run these yet ---------------------
  // Each is kept because it is the evidence for a conformance gap, and each
  // becomes available the moment its gap closes.
  {
    name: 'read0', workload: 'string', status: 'blocked', params: null,
    note: 'does not finish within the correctness runner\'s 120 s in either tier. It reads '
      + 'every two-character string from "a" and U+0000 to "a" and U+10FFFF, twice each, and '
      + 'also exercises reader syntax we do not accept. It was blocked on read-char too, '
      + 'until read-char and peek-char returned characters'
  },
];

/**
 * Returns the benchmarks that should run under a given profile.
 * @param {string} profile - `'default'` omits `slow` entries; `'full'` includes them.
 * @returns {R7rsBenchmark[]} The selected benchmarks.
 */
export function selectBenchmarks(profile = 'default') {
  return R7RS_BENCHMARKS.filter((b) => {
    if (b.status === 'blocked') return false;
    if (b.status === 'slow') return profile === 'full';
    return true;
  });
}
