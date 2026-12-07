/** `modular-adt` (`src/modular-adt.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {})['modular-adt'] = (read) => {
  const { hide } = PlainScheme;

  const modulo = (a, b) => ((a % b) + b) % b;

  // ---------------------------------------------------------------------------
  // From benchmarks/modern/libs/vec2.scm
  // ---------------------------------------------------------------------------

  /** The record type `<vec2>`, made by `%make-vec2`. */
  class Vec2 {
    constructor(x, y) {
      this.x = x;
      this.y = y;
    }
  }

  // The `case-lambda`'s two clauses, `(v)` and `(x y)`: the second argument
  // defaulting to the first is the same thing.
  function makeVec2(x, y = x) {
    return new Vec2(x, y);
  }

  function vec2Add(a, b) {
    return new Vec2(a.x + b.x, a.y + b.y);
  }

  function vec2Sub(a, b) {
    return new Vec2(a.x - b.x, a.y - b.y);
  }

  function vec2Scale(a, s) {
    return new Vec2(a.x * s, a.y * s);
  }

  function vec2Dot(a, b) {
    return a.x * b.x + a.y * b.y;
  }

  function vec2Norm2(a) {
    return vec2Dot(a, a);
  }

  // ---------------------------------------------------------------------------
  // From benchmarks/modern/libs/shape.scm
  // ---------------------------------------------------------------------------

  /** The record type `<circle>`, made by `%make-circle`. */
  class Circle {
    constructor(center, radius) {
      this.center = center;
      this.radius = radius;
    }
  }

  /** The record type `<rect>`, made by `%make-rect`. */
  class Rect {
    constructor(min, max) {
      this.min = min;
      this.max = max;
    }
  }

  // The `case-lambda`'s clauses `(r)` and `(center r)`, chosen by the count
  // of arguments.
  function makeCircle(a, b) {
    return arguments.length === 1 ? new Circle(makeVec2(0.0), a) : new Circle(a, b);
  }

  // The `case-lambda`'s clauses `(w)`, `(min-pt max-pt)` and `(x1 y1 x2 y2)`,
  // chosen by the count of arguments.
  function makeRect(a, b, c, d) {
    switch (arguments.length) {
      case 1: return new Rect(makeVec2(0.0, 0.0), makeVec2(a, a));
      case 2: return new Rect(a, b);
      case 4: return new Rect(makeVec2(a, b), makeVec2(c, d));
    }
  }

  function shapeArea(s) {
    if (s instanceof Circle) {
      const r = s.radius;
      return 3 * r * r;
    }
    if (s instanceof Rect) {
      const d = vec2Sub(s.max, s.min);
      return d.x * d.y;
    }
    return 0;
  }

  function shapeContains(s, pt) {
    if (s instanceof Circle) {
      const d = vec2Sub(pt, s.center);
      const r = s.radius;
      return vec2Norm2(d) <= r * r;
    }
    if (s instanceof Rect) {
      const mn = s.min;
      const mx = s.max;
      const x = pt.x;
      const y = pt.y;
      return x >= mn.x && x <= mx.x && y >= mn.y && y <= mx.y;
    }
    return false;
  }

  // ---------------------------------------------------------------------------
  // SRFI 133, in the forms the program calls
  // ---------------------------------------------------------------------------

  // `vector-unfold` with no seeds: a vector whose elements `f` gives from their
  // indices, made as `(make-vector len)` and then filled.
  function vectorUnfold(f, len) {
    const result = new Array(len).fill(undefined);
    for (let i = 0; i < len; i++) result[i] = f(i);
    return result;
  }

  // `vector-fold` over one vector, left to right.
  function vectorFold(kons, knil, vec) {
    let state = knil;
    for (let i = 0; i < vec.length; i++) state = kons(state, vec[i]);
    return state;
  }

  // ---------------------------------------------------------------------------
  // From benchmarks/modern/libs/scene.scm
  // ---------------------------------------------------------------------------

  function buildScene(n) {
    return vectorUnfold((i) => {
      const c = makeVec2(modulo(i * 3, 17), modulo(i * 5, 17));
      return i % 2 === 0
        ? makeCircle(c, 2 + modulo(i, 5))
        : makeRect(c, vec2Add(c, makeVec2(4, 3)));
    }, n);
  }

  // The named `let`, a loop.
  function sceneQueryScore(scene, queries) {
    let q = 0;
    let acc = 0;
    while (q !== queries) {
      const pt = makeVec2(modulo(q * 7, 21), modulo(q * 11, 21));
      const hits = vectorFold((s, sh) => (shapeContains(sh, pt) ? s + 1 + shapeArea(sh) : s), 0, scene);
      q = q + 1;
      acc = modulo(acc + hits, 1000000007);
    }
    return acc;
  }

  // ---------------------------------------------------------------------------
  // The benchmark
  // ---------------------------------------------------------------------------

  function sceneScore(n) {
    const scene = buildScene(24);
    return sceneQueryScore(scene, n);
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `modular-adt:${input1}:${count}`,
    count,
    thunk: () => sceneScore(hide(count, input1)),
    ok: (result) => result === output
  };
};
