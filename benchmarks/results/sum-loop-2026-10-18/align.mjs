// The generated loop alone, after m filler functions have been optimized,
// to move where its optimized code lands.
const m = Number(process.argv[2]);
for (let j = 0; j < m; j++) {
  const g = new Function('a', `let s = ${j}; for (let i = 0; i < a; i++) s += i * ${j + 1}; return s;`);
  for (let k = 0; k < 2000; k++) g(50);
}
const body = `let i, sum, $t0, $t1, $t2; i = n; sum = 0;
    $loop1: for (;;) { $t0 = (typeof i === 'number' && "number" === 'number') ? i < 0 : $lt(i, 0);
      if ($t0 !== false) { return sum; } else {
      $t1 = (((typeof i === 'number' && (i | 0) === i) || (typeof i === 'number' && (!Number.isInteger((i - 1)) || (Number.isSafeInteger((i - 1)) && Number.isInteger(i))))) ? (i - 1) : $sub(i, 1));
      $t2 = (((typeof i === 'number' && (i | 0) === i && typeof sum === 'number' && (sum | 0) === sum) || (typeof i === 'number' && typeof sum === 'number' && (!Number.isInteger((i + sum)) || (Number.isSafeInteger((i + sum)) && Number.isInteger(i) && Number.isInteger(sum))))) ? (i + sum) : $add(i, sum));
      i = $t1; sum = $t2; continue $loop1; } }`;
const $add = () => { throw new Error('slow'); }, $sub = $add, $lt = $add, R = { wrongArity: $add };
const f = eval(`({ "run": function (n) { if (arguments.length !== 1) R.wrongArity("run", 1, false, arguments.length); ${body} } })["run"]`);
const hide = (x) => [x][0];
const t = performance.now(); let r; for (let k = 0; k < 50000; k++) r = f(hide(10000)); console.log(`m=${m}`, ((performance.now() - t) / 1000).toFixed(3));
