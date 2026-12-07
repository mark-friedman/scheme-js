/** `quicksort` (`src/quicksort.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).quicksort = (read) => {
  const { hide, fromArray } = PlainScheme;

  function quick1(v, less) {
    // Its tail calls of itself are jumps; its other calls of itself stay calls.
    function helper(left, right) {
      for (;;) {
        if (left < right) {
          const median = partition(v, left, right, less);
          if (median - left < right - median) {
            helper(left, median - 1);
            left = median + 1;
            continue;
          }
          helper(median + 1, right);
          right = median - 1;
          continue;
        }
        return v;
      }
    }

    return helper(0, v.length - 1);
  }

  function partition(v, left, right, less) {
    const mid = v[right];

    // Its one call of itself is a tail call: a loop.
    function uploop(i) {
      for (;;) {
        i = i + 1;
        if (!(i < right && less(v[i], mid))) return i;
      }
    }

    // Its one call of itself is a tail call: a loop.
    function downloop(j) {
      for (;;) {
        j = j - 1;
        if (!(j > left && less(mid, v[j]))) return j;
      }
    }

    // Its one call of itself is a tail call: a loop.
    function ploop(i, j) {
      for (;;) {
        i = uploop(i);
        j = downloop(j);
        const tmp = v[i];
        v[i] = v[j];
        v[j] = tmp;
        if (!(i < j)) {
          v[j] = v[i];
          v[i] = v[right];
          v[right] = tmp;
          return i;
        }
      }
    }

    return ploop(left - 1, right);
  }

  // Pierre L'Ecuyer's generator, all in flonums as the Scheme writes it: the
  // three top-level variables, then the `let` that sets them, as a block.
  let seedSet = false;
  let seedRef = false;
  let randomFlonum = false;

  {
    const norm = 2.328306549295728e-10;
    const m1 = 4294967087.0;
    const m2 = 4294944443.0;
    const a12 = 1403580.0;
    const a13n = 810728.0;
    const a21 = 527612.0;
    const a23n = 1370589.0;
    let seed = [1.0, 0.0, 0.0, 1.0, 0.0, 0.0]; // will be mutated

    randomFlonum = () => {
      // `(let ((seed seed)) ...)`: the vector in a local variable. The nested
      // `let`s that rebind `p1` and `p2` are reassignments.
      const s = seed;
      let p1 = a12 * s[1] - a13n * s[0];
      let p2 = a21 * s[5] - a23n * s[3];
      const k1 = Math.trunc(p1 / m1);
      const k2 = Math.trunc(p2 / m2);
      s[0] = s[1];
      s[3] = s[4];
      p1 = p1 - k1 * m1;
      p2 = p2 - k2 * m2;
      s[1] = s[2];
      s[4] = s[5];
      p1 = p1 < 0.0 ? p1 + m1 : p1;
      p2 = p2 < 0.0 ? p2 + m2 : p2;
      s[2] = p1;
      s[5] = p2;
      return p1 <= p2 ? norm * ((p1 - p2) + m1) : norm * (p1 - p2);
    };

    seedRef = () => fromArray(seed);

    // The rest list `l` made a vector: JavaScript's rest array is already one, and new.
    seedSet = (...l) => {
      seed = l;
    };
  }

  // `exact` and `inexact` are dropped: the product's truncation is the integer.
  function random(n) {
    return Math.trunc(n * randomFlonum());
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read(); // `ignored`: the check does not use it
  const n = hide(count, input1);
  const r = hide(count, input2);
  const less = hide(count, (x, y) => x < y);
  // `(make-vector n)` with no fill: every element is set below.
  const v = new Array(n).fill(undefined);
  for (let i = 0; i !== n; i++) v[i] = random(r);
  return {
    name: `quicksort:${input1}:${count}`,
    count,
    // `(vector-map values v)`: a copy, `values` of one value being the identity.
    thunk: () => quick1(v.map((x) => x), less),
    ok: (v) => {
      // `call/cc` whose continuation `return` only escapes: calling it throws
      // an object of this call's own, caught here.
      const escape = { value: undefined };
      const ret = (x) => {
        escape.value = x;
        throw escape;
      };
      try {
        for (let i = 1; i !== v.length; i++) {
          if (!(v[i - 1] <= v[i])) ret(false);
        }
        return true;
      } catch (e) {
        if (e === escape) return escape.value;
        throw e;
      }
    }
  };
};
