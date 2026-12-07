/** `read1` (`src/read1.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).read1 = (read) => {
  const { hide, equal, Reader, EOF, readFile } = PlainScheme;

  function readFromFileBenchmark(input) {
    // `call-with-input-file`: the file's text, read by a `Reader` as `read` reads the port.
    const inPort = new Reader(readFile(input));
    // The `do`, a loop.
    let x = inPort.read();
    let y = false;
    let i = 0;
    while (x !== EOF) {
      y = x;
      x = inPort.read();
      i = i + 1;
    }
    return y;
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `read1:${count}`,
    count,
    thunk: () => readFromFileBenchmark(hide(count, input1)),
    ok: (result) => equal(result, output)
  };
};
