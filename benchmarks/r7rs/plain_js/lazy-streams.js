/** `lazy-streams` (`src/lazy-streams.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {})['lazy-streams'] = (read) => {
  const { hide, cons } = PlainScheme;

  const modulo = (a, b) => ((a % b) + b) % b;

  // ---------------------------------------------------------------------------
  // (scheme lazy), as this implementation's src/core/scheme/lazy.scm has it
  // ---------------------------------------------------------------------------
  //
  // A promise holds a box in one of SRFI 45's three states: done, holding the
  // value; a `delay`'s thunk, which gives the value; or a `delay-force`'s
  // thunk, which gives another promise. `force` runs the thunk of a box not
  // done. Of a `delay-force`, it copies the box of the promise the thunk gave
  // into its own, makes that promise share it, and goes round again: so a
  // chain of `delay-force`s is followed in a loop, in constant space, however
  // long it is. lazy.scm's tests that `force` is given a promise and that a
  // `delay-force`'s thunk gives one are checks, which a translation leaves out.

  // A box's states: lazy.scm's tags `done`, `value` and `lazy`.
  const DONE = 0;
  const VALUE = 1;
  const LAZY = 2;

  /** The box a promise holds, shared with the promises it has taken over. */
  class PromiseBox {
    constructor(state, payload) {
      this.state = state;
      this.payload = payload;
    }
  }

  /** A promise. */
  class LazyPromise {
    constructor(box) {
      this.box = box;
    }
  }

  // `(delay e)` is `delay(() => e)`.
  const delay = (thunk) => new LazyPromise(new PromiseBox(VALUE, thunk));

  // `(delay-force e)` is `delayForce(() => e)`.
  const delayForce = (thunk) => new LazyPromise(new PromiseBox(LAZY, thunk));

  // Its one call of itself is in tail position: a loop. The box is read again
  // after a thunk has run, since forcing the same promise inside the thunk may
  // have finished it.
  function force(promise) {
    for (;;) {
      const content = promise.box;
      if (content.state === DONE) return content.payload;
      if (content.state === VALUE) {
        const v = content.payload();
        const curr = promise.box;
        if (curr.state === DONE) return curr.payload;
        curr.state = DONE;
        curr.payload = v;
        return v;
      }
      const promise2 = content.payload();
      const curr = promise.box;
      if (curr.state === DONE) return curr.payload;
      const box2 = promise2.box;
      if (curr !== box2) {
        curr.state = box2.state;
        curr.payload = box2.payload;
        promise2.box = curr;
      }
    }
  }

  // ---------------------------------------------------------------------------
  // The program
  // ---------------------------------------------------------------------------

  function streamNull(s) {
    return force(s) === null;
  }

  function streamCar(s) {
    return force(s).car;
  }

  function streamCdr(s) {
    return force(s).cdr;
  }

  function streamFrom(n) {
    return delay(() => cons(n, streamFrom(n + 1)));
  }

  function streamMap(proc, s) {
    return delayForce(() => {
      const p = force(s);
      return p === null
        ? delay(() => null)
        : delay(() => cons(proc(p.car), streamMap(proc, p.cdr)));
    });
  }

  function streamFilter(pred, s) {
    return delayForce(() => {
      const p = force(s);
      if (p === null) return delay(() => null);
      if (pred(p.car)) return delay(() => cons(p.car, streamFilter(pred, p.cdr)));
      return streamFilter(pred, p.cdr);
    });
  }

  // The named `let`, a loop.
  //
  // In the Scheme, `stream-pipeline`'s call of `stream-take-sum` and that
  // one's entry into its loop are tail calls, so while the loop runs no frame
  // holds the stream's head: each element is garbage once the loop has passed
  // it, and the program runs in constant space. A JavaScript frame can keep an
  // argument alive for as long as it runs, after its parameter has been given
  // another value, and so would keep the head and every element forced from
  // it: 3,000,000 elements would not fit in a 48 MB heap. So the stream comes
  // in a box, which the loop empties before it starts: the box stands for the
  // frames the Scheme's tail calls release.
  function streamTakeSum(streamBox, count) {
    let s = streamBox.s;
    streamBox.s = null;
    let k = count;
    let acc = 0;
    while (!(k === 0 || streamNull(s))) {
      const s2 = streamCdr(s);
      acc = modulo(acc + streamCar(s), 1000000007);
      k = k - 1;
      s = s2;
    }
    return acc;
  }

  function streamPipeline(n) {
    return streamTakeSum({ s: pipelineStream() }, n);
  }

  // `stream-pipeline`'s argument to `stream-take-sum`, built in a function of
  // its own, which the Scheme does not need, so that no frame alive while the
  // loop runs holds the stream or the streams it is built from.
  function pipelineStream() {
    return streamMap((x) => x * 3 + 1, streamFilter((x) => !(modulo(x, 3) === 0), streamFrom(1)));
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `lazy-streams:${input1}:${count}`,
    count,
    thunk: () => streamPipeline(hide(count, input1)),
    ok: (result) => result === output
  };
};
