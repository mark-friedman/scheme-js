/** `bv2string` (`src/bv2string.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).bv2string = (read) => {
  const { hide, equal, cons, length } = PlainScheme;

  // `utf8->string` and `string->utf8` are JavaScript's own decoder and encoder, made once, and
  // take only the one argument the program passes them: a whole bytevector or string.
  // `ignoreBOM: true` keeps a leading U+FEFF in the string, as R7RS's `utf8->string` does, where the
  // decoder's default would drop it.
  const UTF8_DECODER = new TextDecoder('utf-8', { ignoreBOM: true });
  const UTF8_ENCODER = new TextEncoder();

  /**
   * `utf8->string`: the bytes of a bytevector, decoded.
   * @param {Uint8Array} bv - The bytevector.
   * @returns {string} The string.
   */
  const utf8ToString = (bv) => UTF8_DECODER.decode(bv);

  /**
   * `string->utf8`: the characters of a string, encoded.
   * @param {string} s - The string.
   * @returns {Uint8Array} The bytevector.
   */
  const stringToUtf8 = (s) => UTF8_ENCODER.encode(s);

  /**
   * `round`: to the nearest integer, a tie to the even one, where `Math.round` takes it up.
   * @param {number} x - The number.
   * @returns {number} The integer.
   */
  const round = (x) => {
    const r = Math.round(x);
    return r - x === 0.5 && r % 2 !== 0 ? r - 1 : r;
  };

  // Crude test rig, just for benchmarking.

  let failedTests = null;

  function test(name, actual, expected) {
    if (!equal(actual, expected)) {
      console.log(`******** FAILED TEST ******** ${name}`);
      failedTests = cons(name, failedTests);
    }
  }

  // Basic sanity tests, followed by stress tests on random inputs.

  function stringBytevectorTests(randomStressTests, randomStressTestMaxSize) {
    function testRoundtrip(bvec, tostring, tobvec) {
      const s1 = tostring(bvec);
      const b2 = tobvec(s1);
      const s2 = tostring(b2);
      test('round trip of string conversion', s1 === s2, true);
    }

    // This random number generator doesn't have to be good.
    // It just has to be fast.

    // The `letrec`: its state `x`, made afresh by each call of `stringBytevectorTests`, and the two
    // procedures over it.
    const random = (() => {
      const random14 = (n) => {
        x = (a * x + c) % (m + 1);
        return Math.trunc(x / 8) % n;
      };
      const a = 701;
      let x = 1;
      const c = 743483;
      const m = 524287;
      // Its only call of itself is a tail call: a loop.
      const loop = (q, r, n) => {
        for (;;) {
          if (q === 0) return r % n;
          // The loop's new q and r, each from its old self.
          const nextQ = Math.trunc(q / 16384);
          r = 16384 * r + random14(16384);
          q = nextQ;
        }
      };
      return (n) => (n < 16384 ? random14(n) : loop(Math.trunc(n / 16384), random14(16384), n));
    })();

    // Returns a random bytevector of length up to n,
    // with all elements less than 128.

    function randomBytevector(n) {
      // The `let*` rebinding n, an assignment.
      n = random(n);
      const bv = new Uint8Array(n);
      for (let i = 0; i !== n; i = i + 1) bv[i] = random(128);
      return bv;
    }

    // Returns a random bytevector of even length up to n.
    // Never called, as in the Scheme.

    function randomBytevector2(n) {
      // The `let*` rebinding n twice, assignments.
      n = random(n);
      n = n % 2 !== 0 ? n + 1 : n;
      const bv = new Uint8Array(n);
      for (let i = 0; i !== n; i = i + 1) bv[i] = random(128);
      return bv;
    }

    // Returns a random bytevector of multiple-of-4 length up to n.
    // Never called, as in the Scheme, whose `(/ n 4)` is an exact ratio: here a flonum, exact for
    // any length a bytevector can have.

    function randomBytevector4(n) {
      // The `let*` rebinding n twice, assignments.
      n = random(n);
      n = 4 * round(n / 4);
      const bv = new Uint8Array(n);
      for (let i = 0; i !== n; i = i + 1) bv[i] = random(128);
      return bv;
    }

    testRoundtrip(randomBytevector(10), utf8ToString, stringToUtf8);

    for (let i = 0; i !== randomStressTests; i = i + 1) {
      testRoundtrip(randomBytevector(randomStressTestMaxSize), utf8ToString, stringToUtf8);
    }
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `bv2string:${input1}:${input2}:${count}`,
    count,
    thunk: () => {
      stringBytevectorTests(hide(count, input1), hide(count, input2));
      return length(failedTests);
    },
    ok: (result) => equal(result, output)
  };
};
