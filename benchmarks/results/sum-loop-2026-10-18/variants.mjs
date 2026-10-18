// Forms of the generated loop, each called with n from a call V8 cannot see
// into and kept out of its caller. Run with --allow-natives-syntax.
const which = process.argv[2];
const T = (x) => `typeof ${x} === 'number'`;
const gen = (x, y, op) => `(((${T(x)} && (${x} | 0) === ${x}${y === '1' ? '' : ` && ${T(y)} && (${y} | 0) === ${y}`}) || (${T(x)}${y === '1' ? '' : ` && ${T(y)}`} && (!Number.isInteger((${x} ${op} ${y})) || (Number.isSafeInteger((${x} ${op} ${y})) && Number.isInteger(${x})${y === '1' ? '' : ` && Number.isInteger(${y})`})))) ? (${x} ${op} ${y}) : $add(${x}, ${y}))`;
const loop = (lt, sub, add) => `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = ${lt}; if ($t0 !== false) { return sum; } else { $t1 = ${sub}; $t2 = ${add}; i = $t1; sum = $t2; continue; } } })`;
const src = {
  plain: `(function (n) { let s = 0; for (let i = n; i >= 0; i--) s += i; return s; })`,
  generated: loop(`(${T('i')} && "number" === 'number') ? i < 0 : $lt(i, 0)`, gen('i', '1', '-'), gen('i', 'sum', '+')),
  // no typeof anywhere: unsafe for BigInts, to see what the tests cost
  notypeof: loop(`i < 0`, `((i | 0) === i) ? (i - 1) : $sub(i, 1)`, `((i | 0) === i && (sum | 0) === sum) ? (i + sum) : $add(i, sum)`),
  // the comparison speculative, the rest as generated
  ltonly: loop(`i < 0`, gen('i', '1', '-'), gen('i', 'sum', '+')),
  // only the 32-bit tests, each with its typeof
  int32only: loop(`(${T('i')}) ? i < 0 : $lt(i, 0)`, `(${T('i')} && (i | 0) === i) ? (i - 1) : $sub(i, 1)`, `(${T('i')} && (i | 0) === i && ${T('sum')} && (sum | 0) === sum) ? (i + sum) : $add(i, sum)`),
  // structure only: no tests at all
  bare: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = i - 1; $t2 = i + sum; i = $t1; sum = $t2; continue; } } })`,
  bare2: `(function (n) { let i = n, sum = 0; for (;;) { if (i < 0) return sum; const a = i - 1; const b = i + sum; i = a; sum = b; } })`,
  plainlt: `(function (n) { let s = 0; for (let i = n; !(i < 0); i--) s += i; return s; })`,
  plainorder: `(function (n) { let s = 0, i = n; for (;;) { if (i < 0) return s; s = i + s; i = i - 1; } })`,
  plainorder2: `(function (n) { let s = 0, i = n; for (;;) { if (i < 0) return s; const a = i - 1; s = i + s; i = a; } })`,
  subor: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = ((i | 0) === i) ? (i - 1) : $sub(i, 1); $t2 = i + sum; i = $t1; sum = $t2; continue; } } })`,
  addor: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = i - 1; $t2 = ((i | 0) === i && (sum | 0) === sum) ? (i + sum) : $add(i, sum); i = $t1; sum = $t2; continue; } } })`,
  addorI: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = i - 1; $t2 = ((i | 0) === i) ? (i + sum) : $add(i, sum); i = $t1; sum = $t2; continue; } } })`,
  addorS: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = i - 1; $t2 = ((sum | 0) === sum) ? (i + sum) : $add(i, sum); i = $t1; sum = $t2; continue; } } })`,
  subty: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = (typeof i === 'number') ? (i - 1) : $sub(i, 1); $t2 = i + sum; i = $t1; sum = $t2; continue; } } })`,
  subcall: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = (i < 1e9) ? (i - 1) : $sub(i, 1); $t2 = i + sum; i = $t1; sum = $t2; continue; } } })`,
  addty: `(function (n) { let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    for (;;) { $t0 = i < 0; if ($t0 !== false) { return sum; } else { $t1 = i - 1; $t2 = (typeof i === 'number' && typeof sum === 'number') ? (i + sum) : $add(i, sum); i = $t1; sum = $t2; continue; } } })`,
};
const $add = () => { throw new Error('slow'); }, $sub = $add, $lt = $add;
const f = eval(src[which]);
function hide(x) { return [x][0]; }
%NeverOptimizeFunction(hide);
function caller() { let r; for (let k = 0; k < 50000; k++) r = f(hide(10000)); return r; }
%NeverOptimizeFunction(caller);
const t = performance.now(); const r = caller(); console.log(which.padEnd(10), ((performance.now() - t) / 1000).toFixed(3), r);
