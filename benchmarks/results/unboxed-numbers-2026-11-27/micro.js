// Variants of sumfp's loop on raw doubles, timed on whichever engine runs this.
class Flonum { constructor(v) { this.value = v; } }
const inexactReal = (x) => (Number.isInteger(x) ? new Flonum(x) : x);
function asGenerated(n) {
  let i, sum, $u0, $u1, $u2;
  i = n; sum = new Flonum(0);
  if (((typeof i === 'number' && !Number.isInteger(i)) || i instanceof Flonum) && ((typeof sum === 'number' && !Number.isInteger(sum)) || sum instanceof Flonum) !== false) {
    i = typeof i === 'number' ? i : i.value;
    sum = typeof sum === 'number' ? sum : sum.value;
    $doubles1: for (;;) {
      $u0 = (i < (0));
      if ($u0 !== false) { break $doubles1; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; continue $doubles1; }
    }
    return inexactReal(sum);
  }
  return null;
}
function noBooleanTemp(n) {
  let i, sum, $u1, $u2;
  i = n; sum = new Flonum(0);
  if (((typeof i === 'number' && !Number.isInteger(i)) || i instanceof Flonum)) {
    i = typeof i === 'number' ? i : i.value;
    sum = typeof sum === 'number' ? sum : sum.value;
    for (;;) {
      if (i < 0) break;
      $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2;
    }
    return inexactReal(sum);
  }
  return null;
}
function ownVariables(n) {
  let i, sum;
  i = n; sum = new Flonum(0);
  if (((typeof i === 'number' && !Number.isInteger(i)) || i instanceof Flonum)) {
    let di = typeof i === 'number' ? i : i.value;
    let ds = typeof sum === 'number' ? sum : sum.value;
    for (;;) {
      if (di < 0) break;
      const a = di - 1; const b = di + ds; di = a; ds = b;
    }
    return inexactReal(ds);
  }
  return null;
}
function fromNumbers(n) {
  let i = n.value, sum = 0;
  for (;;) { if (i < 0) break; const a = i - 1; const b = i + sum; i = a; sum = b; }
  return sum;
}
function plainFromDouble(n) {
  let i = n, sum = 0.5 - 0.5;
  for (;;) { if (i < 0) break; const a = i - 1; const b = i + sum; i = a; sum = b; }
  return sum;
}
function unaryPlus(n) {
  let i, sum, $u1, $u2;
  i = n; sum = new Flonum(0);
  if (((typeof i === 'number' && !Number.isInteger(i)) || i instanceof Flonum)) {
    i = +(typeof i === 'number' ? i : i.value);
    sum = +(typeof sum === 'number' ? sum : sum.value);
    for (;;) {
      if (i < 0) break;
      $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2;
    }
    return inexactReal(sum);
  }
  return null;
}
function plain(n) {
  let i = n, sum = 0.0;
  for (;;) { if (i < 0) break; const a = i - 1; const b = i + sum; i = a; sum = b; }
  return sum;
}
const out = typeof print === "function" ? print : console.log;
const N = new Flonum(1e6);
for (const [name, f, arg] of [['as generated', asGenerated, N], ['no boolean temporary', noBooleanTemp, N], ['own variables', ownVariables, N], ['unary plus on the same variables', unaryPlus, N], ['from the box, plain loop', fromNumbers, N], ['plain', plain, 1e6], ['plain, sum from arithmetic', plainFromDouble, 1e6]]) {
  for (let w = 0; w < 30; w++) f(arg);
  const t = Date.now();
  for (let r = 0; r < 200; r++) f(arg);
  out(`${name}: ${(Date.now() - t) / 200} ms`);
}
