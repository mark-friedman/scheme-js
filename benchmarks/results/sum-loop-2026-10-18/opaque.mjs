// The loop as plain JavaScript and as the compiler generates it, called with
// n from a call V8 cannot see into, and kept out of its caller: as `run` is
// called in the runtime. Run with --allow-natives-syntax.
const which = process.argv[2];
const body = `let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    $loop1: for (;;) { $t0 = (typeof i === 'number' && "number" === 'number') ? i < 0 : $lt(i, 0);
      if ($t0 !== false) { return sum; } else {
      $t1 = (((typeof i === 'number' && (i | 0) === i) || (typeof i === 'number' && (!Number.isInteger((i - 1)) || (Number.isSafeInteger((i - 1)) && Number.isInteger(i))))) ? (i - 1) : $sub(i, 1));
      $t2 = (((typeof i === 'number' && (i | 0) === i && typeof sum === 'number' && (sum | 0) === sum) || (typeof i === 'number' && typeof sum === 'number' && (!Number.isInteger((i + sum)) || (Number.isSafeInteger((i + sum)) && Number.isInteger(i) && Number.isInteger(sum))))) ? (i + sum) : $add(i, sum));
      i = $t1; sum = $t2; continue $loop1; } }`;
const $add = () => { throw new Error('slow'); }, $sub = $add, $lt = $add;
const src = {
  generated: `(function (n) { ${body} })`,
  plain: `(function (n) { let s = 0; for (let i = n; i >= 0; i--) s += i; return s; })`
};
const f = eval(src[which]);
function hide(x) { return [x][0]; }
%NeverOptimizeFunction(hide);
function caller() { let r; for (let k = 0; k < 50000; k++) r = f(hide(10000)); return r; }
%NeverOptimizeFunction(caller);
const t = performance.now(); const r = caller(); console.log(which.padEnd(10), ((performance.now() - t) / 1000).toFixed(3), r);
