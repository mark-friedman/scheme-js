// The generated loop's slow paths reached in different ways, made as a unit
// makes its procedures: a factory over the runtime, called once. n comes from
// a call V8 cannot see into, and the loop is kept out of its caller.
// Run with --allow-natives-syntax.
const which = process.argv[2];
const R = { add: (a, b) => { throw new Error('slow'); }, sub: (a, b) => { throw new Error('slow'); }, lt: () => { throw new Error('slow'); } };
const T = (x) => `typeof ${x} === 'number'`;
const gen = (x, y, op, slow) => `(((${T(x)} && (${x} | 0) === ${x}${y === '1' ? '' : ` && ${T(y)} && (${y} | 0) === ${y}`}) || (${T(x)}${y === '1' ? '' : ` && ${T(y)}`} && (!Number.isInteger((${x} ${op} ${y})) || (Number.isSafeInteger((${x} ${op} ${y})) && Number.isInteger(${x})${y === '1' ? '' : ` && Number.isInteger(${y})`})))) ? (${x} ${op} ${y}) : ${slow}(${x}, ${y}))`;
const unit = (prelude, add, sub, lt) => `(function (R) { ${prelude}
  return function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = (${T('i')}) ? i < 0 : ${lt}(i, 0); if ($t0 !== false) { return sum; } else {
      $t1 = ${gen('i', '1', '-', sub)}; $t2 = ${gen('i', 'sum', '+', add)}; i = $t1; sum = $t2; continue; } } }; })`;
const src = {
  constant: unit('const $add = R.add, $sub = R.sub, $lt = R.lt;', '$add', '$sub', '$lt'),
  property: unit('', 'R.add', 'R.sub', 'R.lt'),
  letbound: unit('let $add = R.add, $sub = R.sub, $lt = R.lt; R.reset = () => { $add = $sub = $lt = null; };', '$add', '$sub', '$lt'),
  // a failed test leaves the loop instead of merging a general result into it
  exit: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (!(${T('i')} && (i | 0) === i && ${T('sum')} && (sum | 0) === sum)) return $general(i, sum);
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  // the same, the test of i alone: sum's 32 bits not tested
  exiti: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (!(${T('i')} && (i | 0) === i)) return $general(i, sum);
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  // merging, but the general branch's result made a number for V8
  mergenum: unit('const $add = R.add, $sub = R.sub, $lt = R.lt;', '+$add', '+$sub', '$lt'),
  exit_or: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if ((i | 0) !== i) return $general(i, sum);
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  exit_ty: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (typeof i !== 'number') return $general(i, sum);
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  exit_gt: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (i > 1e9) return $general(i, sum);
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  exit_none: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (false) return $general(i, sum);
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  gt_ret: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (i > 1e9) return -1;
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  gt_reti: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (i > 1e9) return i;
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  gt_break: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (i > 1e9) break;
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  ty_ret: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (typeof i !== 'number') return -1;
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  or_ret: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if ((i | 0) !== i) return -1;
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  full_ret: `(function (R) { const $general = R.add;
  return function (n) { let i, sum; i = n; sum = 0;
    for (;;) {
      if (!(typeof i === 'number' && (i | 0) === i && typeof sum === 'number' && (sum | 0) === sum)) return -1;
      if (i < 0) return sum;
      const a = i - 1, b = i + sum; i = a; sum = b; } }; })`,
  keyed: unit('const $slow = [R.add, R.sub, R.lt];', '$slow[0]', '$slow[1]', '$slow[2]'),
  dict: unit('const $slow = Object.create(null); $slow.add = R.add; $slow.sub = R.sub; $slow.lt = R.lt; delete $slow.zz; for (let q = 0; q < 40; q++) $slow["k" + q] = q;', '$slow.add', '$slow.sub', '$slow.lt'),
  mutable: unit('const $slow = { add: R.add, sub: R.sub, lt: R.lt }; R.mutate = () => { $slow.add = null; $slow.sub = null; $slow.lt = null; }; R.mutate2 = R.mutate;', '$slow.add', '$slow.sub', '$slow.lt'),
};
const f = eval(src[which])(R);
function hide(x) { return [x][0]; }
%NeverOptimizeFunction(hide);
function caller() { let r; for (let k = 0; k < 50000; k++) r = f(hide(10000)); return r; }
%NeverOptimizeFunction(caller);
const t = performance.now(); const r = caller(); console.log(which.padEnd(10), ((performance.now() - t) / 1000).toFixed(3), r);
