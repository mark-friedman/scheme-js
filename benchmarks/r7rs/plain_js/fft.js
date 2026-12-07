/** `fft` (`src/fft.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).fft = (read) => {
  const { hide, equal } = PlainScheme;

  function four1(data) {
    const n = data.length;
    const pi2 = 6.28318530717959; // to compute the inverse, negate this value

    // bit-reversal section

    // The named `let`s loop1 and loop2, nested loops: loop2 starts from loop1's j and ends by
    // continuing loop1 with its own j and m, so the two share one j.
    let i = 0;
    let j = 0;
    while (i < n) {
      if (i < j) {
        let temp = data[i];
        data[i] = data[j];
        data[j] = temp;
        temp = data[i + 1];
        data[i + 1] = data[j + 1];
        data[j + 1] = temp;
      }
      let m = Math.trunc(n / 2);
      while (m >= 2 && j >= m) {
        j = j - m;
        m = Math.trunc(m / 2);
      }
      i = i + 2;
      j = j + m;
    }

    // Danielson-Lanczos section

    // The named `let`s loop3, loop4 and loop5, nested loops.
    for (let mmax = 2; mmax < n; mmax = mmax * 2) {
      const theta = pi2 / mmax;
      const x = Math.sin(0.5 * theta);
      const wpr = -2.0 * (x * x);
      const wpi = Math.sin(theta);
      let wr = 1.0;
      let wi = 0.0;
      for (let m = 0; m < mmax; m = m + 2) {
        for (let i = m; i < n;) {
          const j = i + mmax;
          const tempr = wr * data[j] - wi * data[j + 1];
          const tempi = wr * data[j + 1] + wi * data[j];
          data[j] = data[i] - tempr;
          data[j + 1] = data[i + 1] - tempi;
          data[i] = data[i] + tempr;
          data[i + 1] = data[i + 1] + tempi;
          i = j + mmax;
        }
        // loop4's new wr and wi, each from the old two.
        const nextWr = (wr * wpr - wi * wpi) + wr;
        const nextWi = (wi * wpr + wr * wpi) + wi;
        wr = nextWr;
        wi = nextWi;
      }
    }
  }

  // The program's global `data`, made as it loads; the run passes `run` a vector of its own.
  const data = new Array(1024).fill(0.0);

  function run(data) {
    four1(data);
    return data[0];
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `fft:${input1}:${count}`,
    count,
    thunk: () => run(hide(count, new Array(input1).fill(input2))),
    ok: (result) => equal(result, output)
  };
};
