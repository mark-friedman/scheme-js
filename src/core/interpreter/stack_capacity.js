/**
 * @fileoverview How much of the JavaScript stack compiled frames may take,
 * measured on the engine that runs them, in the slots the emitter sizes
 * frames in (`frame-size` in `src/compiler/emit.scm`). `stackBudget` in
 * `unwind.js` gives compiled code three quarters of it.
 *
 * The measure is a recursion run until the engine stops it, the depth it
 * reached counted. Two things make that harder than it sounds.
 *
 * Engines charge for a frame differently from the emitter's estimate, and
 * differently from each other. SpiderMonkey's frames carry more of their own
 * than V8's, so a small one costs it most for its slots; and a call's
 * arguments, which the estimate leaves out, cost V8 most where a frame passes
 * four. So two recursions are run, each shaped as the emitter writes a
 * procedure that calls -- one narrow, one wide -- and the lesser taken.
 *
 * And a frame shrinks once its function is optimized: V8 optimizes a function
 * after 400 calls, and SpiderMonkey after about 1,500, concurrently, so that
 * the frames of one function recursing a few thousand deep are partly the
 * interpreter's and partly the optimized code's, in proportions that vary with
 * the moment the optimized code arrives. Measured so, a Web Worker's stack in
 * Chrome held anything from 43,700 to 60,600 slots from one Worker to the
 * next, where it holds 43,758 with optimization turned off, and the budget
 * made from the larger figure ran `cpstak` out of stack. Compiled code that recurses deep
 * for the first time does so in the interpreter's frames, so those are what
 * must be measured. Each recursion is therefore a ring of 32 functions, each
 * calling the next, so that none is called more than 261 times before the
 * measure stops: 43,758 in every Worker, and 56,177 in every Worker in
 * Firefox, as in SpiderMonkey's shell. The ring's functions are each written
 * out, since both engines count a function's calls, and keep its optimized
 * code, by its place in the source, which closures made from one function
 * would share.
 *
 * Neither recursion ends in a tail call, which JavaScriptCore would run in
 * constant space; each argument reaches what the innermost call returns, or a
 * bundler (rollup, for a build ahead of time and for `dist/`) would find the
 * wide ring's last three unused and drop them.
 */

/**
 * How many slots of compiled frames this engine's stack holds above the
 * caller, or `enough`, once that many are shown to fit. Stopping there keeps
 * the measure from filling a large stack only to learn that it is large, and
 * from throwing at all on one -- a page's main thread in Firefox or Safari,
 * a Worker's in Node -- so that a debugger told to pause on caught exceptions
 * pauses here only where the stack is smaller: V8's main thread, in Node and
 * in Chrome, holds a little less than `stackBudget` asks of the wide ring.
 *
 * @param {number} enough - How many slots are enough to know of.
 * @returns {number} Slots: at least `enough` if the stack holds that many.
 */
export function stackCapacity(enough) {
  let depth = 0;
  // One parameter and two temporaries: 8 + 1 + 2 slots.
  const narrow = [
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
    function (n) { let t0, t1; depth = n; if (n * 11 >= enough) return 0; t0 = n + 1; t1 = narrow[t0 & 31](t0); return t1 + t0; },
  ];
  // Four parameters and six temporaries, 8 + 4 + 6 slots, and a call that
  // passes four arguments.
  const wide = [
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
    function (n, b, c, d) {
      let t0, t1, t2, t3, t4, t5; depth = n; if (n * 18 >= enough) return b;
      t0 = n + 1; t1 = c; t2 = d; t3 = b; t4 = wide[t0 & 31](t0, t1, t2, t3); t5 = t4 + t0; return t5;
    },
  ];
  let least = Infinity;
  for (const [ring, slots] of [[narrow, 11], [wide, 18]]) {
    // A dozen calls each that return at once, so that none of the measure's
    // first calls of a function runs where SpiderMonkey runs a function's
    // first ten, in an interpreter that takes no native stack for a call.
    for (const f of ring) {
      for (let i = 0; i < 12; i++) f(Infinity, 0, 0, 0);
    }
    depth = 0;
    try {
      ring[0](0, 0, 0, 0);
    } catch (e) {
      // The engine's stack is full, `depth` frames up.
    }
    least = Math.min(least, (depth + 1) * slots);
  }
  return least;
}
