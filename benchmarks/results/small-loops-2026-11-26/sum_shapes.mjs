// The loop of `run` in benchmarks/r7rs/src/sum.scm as the compiler builds it ahead of time, in
// three shapes, timed alone: what V8 makes of the copy on small integers when nothing tells it
// what the loop's variables hold.
//
//   node sum_shapes.mjs guarded|unguarded|typed
//   node --no-turbo-inlining --no-maglev-inlining sum_shapes.mjs guarded|unguarded|typed
//
// - guarded: the copy as first committed (984d7ab): entered when `i` and `sum` are small integers,
//   tested again at the head of every iteration;
// - unguarded: the same with the test at the head removed, which is unsound, for comparison;
// - typed: the copy as corrected (184ba5f): `i = i | 0` and `sum = sum | 0` as it is entered,
//   the same values.
//
// Under the harness's tier, V8 inlines `run` into the procedure calling it, which shows it what
// `i` and `sum` are given; built ahead it does not, and the inlining flags make that so here.
// Each prints microseconds per run of 10,001 turns, the last of three rounds of 100,000 runs.
const $lt = () => { throw 0; }, $sub = $lt, $add = $lt;
const small = (v) => typeof v === 'number' && (v | 0) === v;

// The general loop, which a copy leaves for: every operation's test, the operators' slow paths. It
// is in the same function as the copy and shares its variables, as the compiler builds it; in a
// function of its own it would hide the effect, `i` and `sum` then assigned only small integers.
const GENERAL = `
    for (;;) {
      $t0 = ((typeof i === 'number') ? i < 0 : $lt(i, 0));
      if ($t0 !== false) return sum;
      $t1 = ((small(i) || (typeof i === 'number' && (!Number.isInteger((i - 1)) || (Number.isSafeInteger((i - 1)) && Number.isInteger(i))))) ? (i - 1) : $sub(i, 1));
      $t2 = (((small(i) && small(sum)) || (typeof i === 'number' && typeof sum === 'number' && (!Number.isInteger((i + sum)) || (Number.isSafeInteger((i + sum)) && Number.isInteger(i) && Number.isInteger(sum))))) ? (i + sum) : $add(i, sum));
      i = $t1; sum = $t2;
    }`;

/**
 * A shape's function, its copy followed by the general loop.
 * @param {string} copy - The copy's text.
 * @returns {function(number): number} From n, the sum of n down to 0.
 */
const shape = (copy) => new Function('$lt', '$sub', '$add', 'small', `return function (n) {
    let i = n, sum = 0, $u0, $u1, $u2, $t0, $t1, $t2;
    ${copy}
    ${GENERAL}
  };`)($lt, $sub, $add, small);

const shapes = {
  guarded: shape(`
    if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
      $leave1: { for (;;) {
        if (!((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum))) { break $leave1; }
        $u0 = (i < (0));
        if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
      } }
    }`),
  unguarded: shape(`
    if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
      for (;;) {
        $u0 = (i < (0));
        if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
      }
    }`),
  typed: shape(`
    if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
      i = i | 0; sum = sum | 0;
      $leave1: { for (;;) {
        if (!((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum))) { break $leave1; }
        $u0 = (i < (0));
        if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
      } }
    }`),
};

const name = process.argv[2];
const which = shapes[name];
if (!which) throw new Error('which shape: guarded, unguarded or typed');
for (let round = 0; round < 3; round++) {
  const t = performance.now();
  let r = 0;
  for (let k = 0; k < 100000; k++) r = which(10000);
  if (round === 2) console.log(name, r, ((performance.now() - t) / 100000 * 1000).toFixed(2), 'us per run');
}
