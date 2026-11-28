// Variants of sum's loop on small integers, timed on whichever engine runs this.
const W0 = { intact: true };
function asGenerated(n) {
  let i, sum, $u0, $u1, $u2;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    i = i | 0; sum = sum | 0;
    $leave1: {
      $smalls1: for (;;) {
        if (!((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum))) { break $leave1; }
        $u0 = (i < (0));
        if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; continue $smalls1; }
      }
    }
  }
  return null;
}
function headTestWithoutTypeof(n) {
  let i, sum, $u0, $u1, $u2;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    i = i | 0; sum = sum | 0;
    $leave1: {
      $smalls1: for (;;) {
        if (!(((i | 0) === i) && ((sum | 0) === sum))) { break $leave1; }
        $u0 = (i < (0));
        if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; continue $smalls1; }
      }
    }
  }
  return null;
}
function noHeadTest(n) {
  let i, sum, $u0, $u1, $u2;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    i = i | 0; sum = sum | 0;
    for (;;) {
      $u0 = (i < (0));
      if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
    }
  }
  return null;
}
function directTest(n) {
  let i, sum, $u1, $u2;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    i = i | 0; sum = sum | 0;
    for (;;) { if (i < 0) return sum; $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
  }
  return null;
}
function noIntConversion(n) {
  let i, sum, $u0, $u1, $u2;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    for (;;) {
      $u0 = (i < (0));
      if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
    }
  }
  return null;
}
function blockTemps(n) {
  let i, sum;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    i = i | 0; sum = sum | 0;
    for (;;) {
      const $u0 = (i < (0));
      if ($u0 !== false) { return sum; } else { const $u1 = (i - (1)); const $u2 = (i + sum); i = $u1; sum = $u2; }
    }
  }
  return null;
}
function noEntryTest(n) {
  let i, sum, $u0, $u1, $u2;
  i = n; sum = 0;
  for (;;) {
    $u0 = (i < (0));
    if ($u0 !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
  }
}
function tempTruthy(n) {
  let i, sum, $u0, $u1, $u2;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    i = i | 0; sum = sum | 0;
    for (;;) {
      $u0 = (i < (0));
      if ($u0) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
    }
  }
  return null;
}
function directNotFalse(n) {
  let i, sum, $u1, $u2;
  i = n; sum = 0;
  if ((typeof i === 'number' && (i | 0) === i) && (typeof sum === 'number' && (sum | 0) === sum) !== false) {
    i = i | 0; sum = sum | 0;
    for (;;) {
      if ((i < (0)) !== false) { return sum; } else { $u1 = (i - (1)); $u2 = (i + sum); i = $u1; sum = $u2; }
    }
  }
  return null;
}
function plain(n) {
  let i = n, sum = 0;
  for (;;) { if (i < 0) return sum; const a = i - 1; const b = i + sum; i = a; sum = b; }
}
const out = typeof print === 'function' ? print : console.log;
for (const [name, f] of [['as generated', asGenerated], ['head test without typeof', headTestWithoutTypeof], ['no head test', noHeadTest], ['direct test', directTest], ['temporary, truthy', tempTruthy], ['direct, !== false', directNotFalse], ['no int conversion', noIntConversion], ['block temporaries', blockTemps], ['no entry test', noEntryTest], ['plain', plain]]) {
  for (let w = 0; w < 2000; w++) f(10000);
  const t = Date.now();
  for (let r = 0; r < 20000; r++) f(10000);
  out(`${name}: ${((Date.now() - t) / 20000 * 1000).toFixed(2)} us`);
}
