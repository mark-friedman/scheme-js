/** `ray` (`src/ray.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).ray = (read) => {
  const { hide, intern, cons, equal, writeFile, fileExists, deleteFile } = PlainScheme;

  // The program's numbers: every coordinate, radius and colour is a flonum,
  // and the exact integers -- the loops' counters, `res` and `extent` -- become
  // flonums by `inexact` before they meet one, so dropping exactness changes
  // no result. The colours written are exact integers, `(exact (round ...))`.

  const OK = intern('ok');

  // Scheme's `round`: to the nearest integer, a half to the even one, where
  // `Math.round` takes a half up.
  function round(x) {
    const r = Math.round(x);
    return r - x === 0.5 && r % 2 !== 0 ? r - 1 : r;
  }

  function makePoint(x, y, z) {
    return [x, y, z];
  }

  function pointX(p) {
    return p[0];
  }

  function pointY(p) {
    return p[1];
  }

  function pointZ(p) {
    return p[2];
  }

  function sq(x) {
    return x * x;
  }

  function mag(x, y, z) {
    return Math.sqrt(sq(x) + sq(y) + sq(z));
  }

  function unitVector(x, y, z) {
    const d = mag(x, y, z);
    return makePoint(x / d, y / d, z / d);
  }

  function distance(p1, p2) {
    return mag(pointX(p1) - pointX(p2), pointY(p1) - pointY(p2), pointZ(p1) - pointZ(p2));
  }

  function minroot(a, b, c) {
    if (a === 0) return -c / b;
    const disc = sq(b) - 4.0 * a * c;
    if (disc < 0) return false;
    const discrt = Math.sqrt(disc);
    const minusB = -b;
    const twoA = 2.0 * a;
    return Math.min((minusB + discrt) / twoA, (minusB - discrt) / twoA);
  }

  let world = null;

  // Written as a JavaScript programmer would write it: V8 holds `0.0` and `200.0` as small
  // integers, so the point begins as an array of them and becomes an array of doubles in the first
  // run, and the code that reads it keeps the feedback of both, about 22% of the run (begun as
  // doubles, 0.480 s for 200 runs against 0.615).
  const eye = makePoint(0.0, 0.0, 200.0);

  // The port `call-with-output-file` opens is a string, written to the file at
  // the end. Every number written is an exact integer, whose `write` is
  // `String`'s decimal digits.
  function tracer(pathname, res) {
    if (fileExists(pathname)) deleteFile(pathname);
    let p = '';
    const extent = res * 100;
    p += 'P2 ';
    p += String(extent);
    p += ' ';
    p += String(extent);
    p += ' 255';
    p += '\n';
    for (let y = 0; y !== extent; y = y + 1) {
      for (let x = 0; x !== extent; x = x + 1) {
        p += String(colorAt(-50.0 + x / res, -50.0 + y / res));
        p += '\n';
      }
    }
    writeFile(pathname, p);
  }

  function colorAt(x, y) {
    const ray = unitVector(x - pointX(eye), y - pointY(eye), -pointZ(eye));
    return round(sendray(eye, ray) * 255.0);
  }

  function sendray(pt, ray) {
    const x = firstHit(pt, ray);
    const s = x[0];
    const int = x[1];
    return s !== false ? lambert(s, int, ray) * surfaceColor(s) : 0.0;
  }

  // The named `let`, a loop.
  function firstHit(pt, ray) {
    let lst = world;
    let surface = false;
    let hit = false;
    let dist = 1e308;
    for (;;) {
      if (lst === null) return [surface, hit];
      const s = lst.car;
      const h = intersect(s, pt, ray);
      if (h !== false) {
        const d = distance(h, pt);
        if (d < dist) {
          surface = s;
          hit = h;
          dist = d;
        }
      }
      lst = lst.cdr;
    }
  }

  function lambert(s, int, ray) {
    const n = normal(s, int);
    return Math.max(0.0, pointX(ray) * pointX(n) + pointY(ray) * pointY(n) + pointZ(ray) * pointZ(n));
  }

  function makeSphere(color, radius, center) {
    return [color, radius, center];
  }

  function sphereColor(s) {
    return s[0];
  }

  function sphereRadius(s) {
    return s[1];
  }

  function sphereCenter(s) {
    return s[2];
  }

  function defsphere(x, y, z, r, c) {
    const s = makeSphere(c, r, makePoint(x, y, z));
    world = cons(s, world);
    return s;
  }

  function surfaceColor(s) {
    return sphereColor(s);
  }

  function intersect(s, pt, ray) {
    return sphereIntersect(s, pt, ray);
  }

  function sphereIntersect(s, pt, ray) {
    const xr = pointX(ray);
    const yr = pointY(ray);
    const zr = pointZ(ray);
    const c = sphereCenter(s);
    const n = minroot(
      sq(xr) + sq(yr) + sq(zr),
      2.0 * ((pointX(pt) - pointX(c)) * xr + (pointY(pt) - pointY(c)) * yr + (pointZ(pt) - pointZ(c)) * zr),
      sq(pointX(pt) - pointX(c)) + sq(pointY(pt) - pointY(c)) + sq(pointZ(pt) - pointZ(c)) + -sq(sphereRadius(s)));
    return n !== false
      ? makePoint(pointX(pt) + n * xr, pointY(pt) + n * yr, pointZ(pt) + n * zr)
      : false;
  }

  function normal(s, pt) {
    return sphereNormal(s, pt);
  }

  function sphereNormal(s, pt) {
    const c = sphereCenter(s);
    return unitVector(pointX(c) - pointX(pt), pointY(c) - pointY(pt), pointZ(c) - pointZ(pt));
  }

  function rayTest(res, outputFile) {
    world = null;
    defsphere(0.0, -300.0, -1200.0, 200.0, 0.8);
    defsphere(-80.0, -150.0, -1200.0, 200.0, 0.7);
    defsphere(70.0, -100.0, -1200.0, 200.0, 0.9);
    for (let x = -2; !(x > 2); x = x + 1) {
      for (let z = 2; !(z > 7); z = z + 1) {
        defsphere(x * 200.0, 300.0, z * -400.0, 40.0, 0.75);
      }
    }
    tracer(outputFile, res);
  }

  function run(input, output) {
    rayTest(input, output);
    return OK;
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `ray:${count}`,
    count,
    thunk: () => run(hide(count, input1), hide(count, input2)),
    ok: (result) => equal(result, output)
  };
};
