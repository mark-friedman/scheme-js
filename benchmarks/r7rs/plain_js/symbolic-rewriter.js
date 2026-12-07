/** `symbolic-rewriter` (`src/symbolic-rewriter.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {})['symbolic-rewriter'] = (read) => {
  const { hide, Pair, Sym, cons, datum, intern, equal, map, memq, toArray } = PlainScheme;

  const modulo = (a, b) => ((a % b) + b) % b;

  // ---------------------------------------------------------------------------
  // Constants: the program's quoted data and the symbols its patterns and
  // templates name
  // ---------------------------------------------------------------------------

  const ADD = intern('add');
  const MUL = intern('mul');
  const SEQ = intern('seq');
  const ZERO = intern('zero');
  const ZERO_NIL = datum('(zero nil)');
  const CONST_ONE = datum('(const-one)');

  // The parts of `build-sample`'s template with nothing unquoted in them:
  // R7RS (4.2.8) lets a quasiquote expression return literal structure for
  // them, and expanders do -- Scheme-JS's (`src/core/scheme/expander.scm`)
  // and psyntax's, which is Chez's -- a whole list such as `(add 2 4)` and the
  // end of a list such as the `(1)` of `(mul ,x 1)`. So here they are
  // constants too, and the rest of the template is built with `cons`.
  const ADD_2_4 = datum('(add 2 4)');
  const ONE_END = datum('(1)');
  const ADD_0_3_END = datum('((add 0 3))');

  // The 64 symbols of `tag-weight`'s `case`.
  const [
    t00, t01, t02, t03, t04, t05, t06, t07,
    t08, t09, t10, t11, t12, t13, t14, t15,
    t16, t17, t18, t19, t20, t21, t22, t23,
    t24, t25, t26, t27, t28, t29, t30, t31,
    t32, t33, t34, t35, t36, t37, t38, t39,
    t40, t41, t42, t43, t44, t45, t46, t47,
    t48, t49, t50, t51, t52, t53, t54, t55,
    t56, t57, t58, t59, t60, t61, t62, t63,
  ] = toArray(datum(`(
    t00 t01 t02 t03 t04 t05 t06 t07 t08 t09 t10 t11 t12 t13 t14 t15
    t16 t17 t18 t19 t20 t21 t22 t23 t24 t25 t26 t27 t28 t29 t30 t31
    t32 t33 t34 t35 t36 t37 t38 t39 t40 t41 t42 t43 t44 t45 t46 t47
    t48 t49 t50 t51 t52 t53 t54 t55 t56 t57 t58 t59 t60 t61 t62 t63)`));

  const tagTable = datum(`#(
    t00 t01 t02 t03 t04 t05 t06 t07 t08 t09 t10 t11 t12 t13 t14 t15
    t16 t17 t18 t19 t20 t21 t22 t23 t24 t25 t26 t27 t28 t29 t30 t31
    t32 t33 t34 t35 t36 t37 t38 t39 t40 t41 t42 t43 t44 t45 t46 t47
    t48 t49 t50 t51 t52 t53 t54 t55 t56 t57 t58 t59 t60 t61 t62 t63)`);

  // ---------------------------------------------------------------------------
  // The program
  // ---------------------------------------------------------------------------

  // The parameter `max-rewrite-depth`, which `parameterize` sets and restores.
  let maxRewriteDepth = 16;

  // What `define-tag-dispatcher` writes: a `case` of 64 clauses on the
  // symbol, here a `switch`, whose `===` tests on objects V8 makes in
  // order, as an `if` chain would.
  function tagWeight(tagArg) {
    switch (tagArg) {
      case t00: return 1;
      case t01: return 2;
      case t02: return 3;
      case t03: return 4;
      case t04: return 5;
      case t05: return 6;
      case t06: return 7;
      case t07: return 8;
      case t08: return 9;
      case t09: return 10;
      case t10: return 11;
      case t11: return 12;
      case t12: return 13;
      case t13: return 14;
      case t14: return 15;
      case t15: return 16;
      case t16: return 17;
      case t17: return 18;
      case t18: return 19;
      case t19: return 20;
      case t20: return 21;
      case t21: return 22;
      case t22: return 23;
      case t23: return 24;
      case t24: return 25;
      case t25: return 26;
      case t26: return 27;
      case t27: return 28;
      case t28: return 29;
      case t29: return 30;
      case t30: return 31;
      case t31: return 32;
      case t32: return 33;
      case t33: return 34;
      case t34: return 35;
      case t35: return 36;
      case t36: return 37;
      case t37: return 38;
      case t38: return 39;
      case t39: return 40;
      case t40: return 41;
      case t41: return 42;
      case t42: return 43;
      case t43: return 44;
      case t44: return 45;
      case t45: return 46;
      case t46: return 47;
      case t47: return 48;
      case t48: return 49;
      case t49: return 50;
      case t50: return 51;
      case t51: return 52;
      case t52: return 53;
      case t53: return 54;
      case t54: return 55;
      case t55: return 56;
      case t56: return 57;
      case t57: return 58;
      case t58: return 59;
      case t59: return 60;
      case t60: return 61;
      case t61: return 62;
      case t62: return 63;
      case t63: return 64;
      default: return 0;
    }
  }

  // Whether a value is a list of three elements the first of which is `op`:
  // the shape every pattern `(op p1 p2)` of the program tests first.
  const isOp2 = (x, op) =>
    x instanceof Pair && x.car === op && x.cdr instanceof Pair && x.cdr.cdr instanceof Pair && x.cdr.cdr.cdr === null;

  // `list?`, which a pattern ending in an ellipsis tests.
  function isList(x) {
    while (x instanceof Pair) x = x.cdr;
    return x === null;
  }

  // Each `match` is a function of the value matched, which its catamorphisms
  // `,(v)` call on a part, as SRFI 241's match expression is; its clauses are
  // tested in order, each in full. A clause's catamorphisms are called after
  // its pattern has matched, left to right.

  function simplifyExpr(expr, depth) {
    if (depth > maxRewriteDepth) throw new Error(`depth-exceeded ${depth}`);
    // `(cut simplify-expr <> (+ depth 1))`, whose `(+ depth 1)` is evaluated at each call.
    const recur = (e) => simplifyExpr(e, depth + 1);
    function match(x) {
      // (,n (guard (number? n)) n)
      if (typeof x === 'number') return x;
      // (,s (guard (symbol? s)) (if (memv s '(zero nil)) 0 s)), `memv` of a symbol being `memq`
      if (x instanceof Sym) return memq(x, ZERO_NIL) !== false ? 0 : x;
      // ((add 0 ,(b)) b)
      if (isOp2(x, ADD) && x.cdr.car === 0) return match(x.cdr.cdr.car);
      // ((add ,(a) 0) a)
      if (isOp2(x, ADD) && x.cdr.cdr.car === 0) return match(x.cdr.car);
      // ((add ,(a) ,(b)) ...)
      if (isOp2(x, ADD)) {
        const a = match(x.cdr.car);
        const b = match(x.cdr.cdr.car);
        if (typeof a === 'number' && typeof b === 'number') return a + b;
        if (equal(a, 0)) return b;
        if (equal(b, 0)) return a;
        if (equal(a, CONST_ONE)) return cons(ADD, cons(1, cons(b, null)));
        return cons(ADD, cons(a, cons(b, null)));
      }
      // ((mul 0 ,_) 0)
      if (isOp2(x, MUL) && x.cdr.car === 0) return 0;
      // ((mul ,_ 0) 0)
      if (isOp2(x, MUL) && x.cdr.cdr.car === 0) return 0;
      // ((mul 1 ,(b)) b)
      if (isOp2(x, MUL) && x.cdr.car === 1) return match(x.cdr.cdr.car);
      // ((mul ,(a) 1) a)
      if (isOp2(x, MUL) && x.cdr.cdr.car === 1) return match(x.cdr.car);
      // ((mul ,(a) ,(b)) ...)
      if (isOp2(x, MUL)) {
        const a = match(x.cdr.car);
        const b = match(x.cdr.cdr.car);
        return typeof a === 'number' && typeof b === 'number' ? a * b : cons(MUL, cons(a, cons(b, null)));
      }
      // ((seq ,xs ...) ...): `xs` is the list of the elements after `seq`,
      // and `(seq ,@simplified)` ends in the list spliced, not a copy of it.
      if (x instanceof Pair && x.car === SEQ && isList(x.cdr)) {
        const xs = x.cdr;
        const simplified = map(recur, xs);
        return cons(SEQ, simplified);
      }
      // (,_ expr): the expression `simplify-expr` was given, wherever the
      // match has got to.
      return expr;
    }
    return match(expr);
  }

  function scoreAst(expr) {
    function match(x) {
      // (,n (guard (number? n)) n)
      if (typeof x === 'number') return x;
      // (,s (guard (symbol? s)) (+ 1 (tag-weight s)))
      if (x instanceof Sym) return 1 + tagWeight(x);
      // ((add ,(a) ,(b)) (+ 3 a b))
      if (isOp2(x, ADD)) {
        const a = match(x.cdr.car);
        const b = match(x.cdr.cdr.car);
        return 3 + a + b;
      }
      // ((mul ,(a) ,(b)) (+ 5 a b))
      if (isOp2(x, MUL)) {
        const a = match(x.cdr.car);
        const b = match(x.cdr.cdr.car);
        return 5 + a + b;
      }
      // ((seq ,(xs) ...) (apply + 7 xs))
      if (x instanceof Pair && x.car === SEQ && isList(x.cdr)) {
        const xs = map(match, x.cdr);
        let sum = 7;
        for (let l = xs; l !== null; l = l.cdr) sum = sum + l.car;
        return sum;
      }
      // (,_ 1)
      return 1;
    }
    return match(expr);
  }

  function buildSample(i) {
    const t1 = tagTable[modulo(i, 64)];
    const t2 = tagTable[modulo(i * 7 + 13, 64)];
    const x = 1 + modulo(i, 9);
    // `(seq (add (mul ,x 1) (add 0 3))
    //       (mul (add 2 4) (add zero ,t1))
    //       (add (mul 0 ,t2) ,t2))
    return cons(SEQ,
      cons(cons(ADD, cons(cons(MUL, cons(x, ONE_END)), ADD_0_3_END)),
        cons(cons(MUL, cons(ADD_2_4, cons(cons(ADD, cons(ZERO, cons(t1, null))), null))),
          cons(cons(ADD, cons(cons(MUL, cons(0, cons(t2, null))), cons(t2, null))),
            null))));
  }

  function rewriteAll(n) {
    // `parameterize`.
    const saved = maxRewriteDepth;
    maxRewriteDepth = 32;
    try {
      // The named `let`, a loop.
      let i = 0;
      let acc = 0;
      while (i !== n) {
        const ast = buildSample(i);
        // `(guard (err (#t 1)) ...)`.
        let val;
        try {
          // `(or (and-let* ((rw (simplify-expr ast 0)) ((pair? rw))) (score-ast rw)) 0)`.
          const rw = simplifyExpr(ast, 0);
          const scored = rw !== false && rw instanceof Pair ? scoreAst(rw) : false;
          val = scored !== false ? scored : 0;
        } catch (err) {
          val = 1;
        }
        acc = modulo(acc + val, 1000000007);
        i = i + 1;
      }
      return acc;
    } finally {
      maxRewriteDepth = saved;
    }
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `symbolic-rewriter:${input1}:${count}`,
    count,
    thunk: () => rewriteAll(hide(count, input1)),
    ok: (result) => result === output
  };
};
