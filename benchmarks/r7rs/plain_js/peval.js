/** `peval` (`src/peval.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).peval = (read) => {
  const {
    Pair, Sym, hide, intern, cons, fromArray, length, append, map, forEach, listRef, memq, assq, equal, datum
  } = PlainScheme;

  // The quoted symbols, built once as the program loads.
  const QUOTE = datum('quote');
  const IF = datum('if');
  const BEGIN = datum('begin');
  const LET = datum('let');
  const LETREC = datum('letrec');
  const LAMBDA = datum('lambda');
  const PLUS = datum('+');
  const TIMES = datum('*');
  const CONS = datum('cons');
  const LIST = datum('list');

  // The quoted lists, built once as the program loads.
  const NO_BINDING = datum('(())'); // peval's '(())
  const FALSES = datum('(#f ())'); // s!'s '(#f ())
  const QUOTED_EMPTY = datum("'()"); // s!'s ''(), the list (quote ())

  // `number?`, which the primitives pass to `xevery?`.
  const isNumber = (x) => typeof x === 'number';

  // ---------------------------------------------------------------------------
  // Utilities
  // ---------------------------------------------------------------------------

  // The named `let`, a loop.
  function xevery(pred, l) {
    for (;;) {
      if (l === null) return true;
      if (pred(l.car) === false) return false;
      l = l.cdr;
    }
  }

  // The named `let`, a loop.
  function some(pred, l) {
    for (;;) {
      if (l === null) return false;
      const x = pred(l.car);
      if (x !== false) return x;
      l = l.cdr;
    }
  }

  // The program's own `map2`. Its named `let` calls itself only outside tail position: a recursion.
  function map2(f, l1, l2) {
    function loop(l1, l2) {
      return l1 instanceof Pair ? cons(f(l1.car, l2.car), loop(l1.cdr, l2.cdr)) : null;
    }
    return loop(l1, l2);
  }

  // The named `let`, a loop.
  function getLastPair(l) {
    for (;;) {
      const x = l.cdr;
      if (!(x instanceof Pair)) return l;
      l = x;
    }
  }

  // ---------------------------------------------------------------------------
  // The partial evaluator
  // ---------------------------------------------------------------------------

  function partialEvaluate(proc, args) {
    return peval(alphatize(proc, null), args);
  }

  // Arguments are evaluated left to right, here as everywhere in this file: the order in which
  // `new-variable` numbers the variables follows it, and the Scheme leaves that order unspecified.
  function alphatize(exp, env) {
    function alpha(exp) {
      if (constExpr(exp)) return quot(constValue(exp));
      if (exp instanceof Sym) {
        const x = assq(exp, env);
        return x !== false ? x.cdr : exp;
      }
      if (exp.car === IF || exp.car === BEGIN) return cons(exp.car, map(alpha, exp.cdr));
      if (exp.car === LET || exp.car === LETREC) {
        const newEnv = newVariables(map((x) => x.car, exp.cdr.car), env);
        return cons(exp.car,
          cons(map((x) => cons(assq(x.car, newEnv).cdr,
            cons(exp.car === LET ? alpha(x.cdr.car) : alphatize(x.cdr.car, newEnv), null)),
          exp.cdr.car),
          cons(alphatize(exp.cdr.cdr.car, newEnv), null)));
      }
      if (exp.car === LAMBDA) {
        const newEnv = newVariables(exp.cdr.car, env);
        return cons(LAMBDA,
          cons(map((x) => assq(x, newEnv).cdr, exp.cdr.car),
            cons(alphatize(exp.cdr.cdr.car, newEnv), null)));
      }
      return map(alpha, exp);
    }
    return alpha(exp);
  }

  function constExpr(expr) {
    return !(expr instanceof Sym) && (!(expr instanceof Pair) || expr.car === QUOTE);
  }

  function constValue(expr) {
    return expr instanceof Pair ? expr.cdr.car : expr;
  }

  function quot(val) {
    return cons(QUOTE, cons(val, null));
  }

  function newVariables(parms, env) {
    return append(map((x) => cons(x, newVariable(x)), parms), env);
  }

  let currentNum = 0;

  function newVariable(name) {
    currentNum = currentNum + 1;
    return intern(name.name + '_' + String(currentNum));
  }

  function peval(proc, args) {
    const parms = proc.cdr.car;
    const body = proc.cdr.cdr.car;
    return simplify(cons(LAMBDA,
      cons(removeConstant(parms, args),
        cons(betaSubst(body, map2((x, y) => (isNotConstant(y) ? NO_BINDING : cons(x, quot(y))), parms, args)),
          null))));
  }

  // `(list '?)`, made once as the program loads.
  const notConstant = cons(datum('?'), null);

  // `not-constant?`: the `is` keeps it apart from `not-constant`.
  function isNotConstant(x) {
    return x === notConstant;
  }

  // Its tail call of itself is a jump; its other call of itself stays a call.
  function removeConstant(l, a) {
    for (;;) {
      if (l === null) return null;
      if (isNotConstant(a.car)) return cons(l.car, removeConstant(l.cdr, a.cdr));
      l = l.cdr;
      a = a.cdr;
    }
  }

  // Its tail call of itself is a jump; its other call of itself stays a call.
  function extractConstant(l, a) {
    for (;;) {
      if (l === null) return null;
      if (isNotConstant(a.car)) {
        l = l.cdr;
        a = a.cdr;
        continue;
      }
      return cons(l.car, extractConstant(l.cdr, a.cdr));
    }
  }

  function betaSubst(exp, env) {
    function bs(exp) {
      if (constExpr(exp)) return quot(constValue(exp));
      if (exp instanceof Sym) {
        const x = assq(exp, env);
        return x !== false ? x.cdr : exp;
      }
      if (exp.car === IF || exp.car === BEGIN) return cons(exp.car, map(bs, exp.cdr));
      if (exp.car === LET || exp.car === LETREC) {
        return cons(exp.car,
          cons(map((x) => cons(x.car, cons(bs(x.cdr.car), null)), exp.cdr.car),
            cons(bs(exp.cdr.cdr.car), null)));
      }
      if (exp.car === LAMBDA) return cons(LAMBDA, cons(exp.cdr.car, cons(bs(exp.cdr.cdr.car), null)));
      return map(bs, exp);
    }
    return bs(exp);
  }

  // ---------------------------------------------------------------------------
  // The expression simplifier
  // ---------------------------------------------------------------------------

  // `simplify!`, and its `simp!`, `s!`, `remove-empty-calls!` and `rec!`: each `where` is a pair
  // whose car is the expression, changed in place.
  function simplify(exp) {
    function simp(where, env) {
      // Its tail calls of itself are jumps, each with the same `where`; its other calls of itself
      // stay calls.
      function s(where) {
        for (;;) {
          const exp = where.car;
          if (constExpr(exp)) return; // leave constants the way they are
          if (exp instanceof Sym) return; // leave variable references the way they are
          if (exp.car === IF) {
            s(exp.cdr);
            if (constExpr(exp.cdr.car)) {
              where.car = memq(constValue(exp.cdr.car), FALSES) !== false
                ? (length(exp) === 3 ? QUOTED_EMPTY : exp.cdr.cdr.cdr.car)
                : exp.cdr.cdr.car;
              continue;
            }
            forEachBang(s, exp.cdr.cdr);
            return;
          }
          if (exp.car === BEGIN) {
            forEachBang(s, exp.cdr);
            // The named `let`, a loop: remove all useless expressions.
            let exps = exp;
            while (exps.cdr.cdr !== null) {
              const x = exps.cdr.car;
              if (constExpr(x) || x instanceof Sym || (x instanceof Pair && x.car === LAMBDA)) {
                exps.cdr = exps.cdr.cdr;
              } else {
                exps = exps.cdr;
              }
            }
            if (exp.cdr.cdr === null) where.car = exp.cdr.car;
            return;
          }
          if (exp.car === LET || exp.car === LETREC) {
            const newEnv = cons(exp, env);
            // Its tail calls of itself are jumps; its other call of itself stays a call.
            function keep(i) {
              for (;;) {
                if (i >= length(where.car.cdr.car)) return null;
                const variable = listRef(where.car.cdr.car, i).car;
                const val = assq(variable, where.car.cdr.car).cdr.car;
                const refs = refCount(where.car, variable);
                const selfRefs = refCount(val, variable);
                const totalRefs = refs.car - selfRefs.car;
                const operRefs = refs.cdr.car - selfRefs.cdr.car;
                if (totalRefs === 0) {
                  i = i + 1;
                  continue;
                }
                if (constExpr(val)
                    || val instanceof Sym
                    || (val instanceof Pair && val.car === LAMBDA && totalRefs === 1 && operRefs === 1 && selfRefs.car === 0)
                    || (refs.cdr.cdr.car && totalRefs === 1)) {
                  where.car = betaSubst(where.car, cons(cons(variable, val), null));
                  i = i + 1;
                  continue;
                }
                return cons(variable, keep(i + 1));
              }
            }
            simp(exp.cdr.cdr, newEnv);
            forEachBang((x) => simp(x.car.cdr, newEnv), exp.cdr.car);
            const toKeep = keep(0);
            if (length(toKeep) < length(where.car.cdr.car)) {
              if (toKeep === null) where.car = where.car.cdr.cdr.car;
              else where.car.cdr.car = map((v) => assq(v, where.car.cdr.car), toKeep);
              continue;
            }
            if (toKeep === null) where.car = where.car.cdr.cdr.car;
            return;
          }
          if (exp.car === LAMBDA) {
            simp(exp.cdr.cdr, cons(exp, env));
            return;
          }
          forEachBang(s, exp);
          if (exp.car instanceof Sym) { // is the operator position a var ref?
            const frame = bindingFrame(exp.car, env);
            if (frame !== false) { // is it a bound variable?
              const proc = boundExpr(exp.car, frame);
              if (proc instanceof Pair && proc.car === LAMBDA && some(constExpr, exp.cdr)) {
                const args = argPattern(exp.cdr);
                const newProc = peval(proc, args);
                const newArgs = removeConstant(exp.cdr, args);
                where.car = cons(addBinding(newProc, frame, exp.car), newArgs);
              }
            } else {
              where.car = constantFoldGlobal(exp.car, exp.cdr);
            }
          } else if (!(exp.car instanceof Pair)) {
            // Nothing to do.
          } else if (exp.car.car === LAMBDA) {
            where.car = cons(LET,
              cons(map2((a, b) => cons(a, cons(b, null)), exp.car.cdr.car, exp.cdr), // (map2 list ...)
                cons(exp.car.cdr.cdr.car, null)));
            continue;
          }
          return;
        }
      }

      s(where);
    }

    function removeEmptyCalls(where, env) {
      // Its tail calls of itself, ending the `if` arm and the `lambda` arm, are jumps; its other
      // calls of itself stay calls.
      function rec(where) {
        for (;;) {
          const exp = where.car;
          if (constExpr(exp)) return;
          if (exp instanceof Sym) return;
          if (exp.car === IF) {
            rec(exp.cdr);
            rec(exp.cdr.cdr);
            where = exp.cdr.cdr.cdr;
            continue;
          }
          if (exp.car === BEGIN) {
            forEachBang(rec, exp.cdr);
            return;
          }
          if (exp.car === LET || exp.car === LETREC) {
            const newEnv = cons(exp, env);
            removeEmptyCalls(exp.cdr.cdr, newEnv);
            forEachBang((x) => removeEmptyCalls(x.car.cdr, newEnv), exp.cdr.car);
            return;
          }
          if (exp.car === LAMBDA) {
            where = exp.cdr.cdr;
            continue;
          }
          forEachBang(rec, exp.cdr);
          if (exp.cdr === null && exp.car instanceof Sym) {
            const frame = bindingFrame(exp.car, env);
            if (frame !== false) { // is it a bound variable?
              const proc = boundExpr(exp.car, frame);
              if (proc instanceof Pair && proc.car === LAMBDA) {
                changed = true;
                where.car = proc.cdr.cdr.car;
              }
            }
          }
          return;
        }
      }

      rec(where);
    }

    let changed = false;

    const x = cons(exp, null);
    // The named `let`, a loop.
    for (;;) {
      changed = false;
      simp(x, null);
      removeEmptyCalls(x, null);
      if (!changed) return x.car;
    }
  }

  // `var` is JavaScript's, so the variable is `variable` here and below.
  function refCount(exp, variable) {
    let total = 0;
    let oper = 0;
    let alwaysEvaled = true;
    // Its tail calls of itself, ending the `let` arm and the `lambda` arm, are jumps; its other
    // calls of itself stay calls. The procedures it passes to `for-each` capture `ae`, which
    // a jump reassigns, but each is done with before the jump.
    function rc(exp, ae) {
      for (;;) {
        if (constExpr(exp)) return;
        if (exp instanceof Sym) {
          if (exp === variable) {
            total = total + 1;
            alwaysEvaled = ae && alwaysEvaled;
          }
          return;
        }
        if (exp.car === IF) {
          rc(exp.cdr.car, ae);
          forEach((x) => rc(x, false), exp.cdr.cdr);
          return;
        }
        if (exp.car === BEGIN) {
          forEach((x) => rc(x, ae), exp.cdr);
          return;
        }
        if (exp.car === LET || exp.car === LETREC) {
          forEach((x) => rc(x.cdr.car, ae), exp.cdr.car);
          exp = exp.cdr.cdr.car;
          continue;
        }
        if (exp.car === LAMBDA) {
          exp = exp.cdr.cdr.car;
          ae = false;
          continue;
        }
        forEach((x) => rc(x, ae), exp);
        if (exp.car instanceof Sym) {
          if (exp.car === variable) oper = oper + 1;
        }
        return;
      }
    }
    rc(exp, true);
    return cons(total, cons(oper, cons(alwaysEvaled, null)));
  }

  // Its calls of itself are tail calls: a loop.
  function bindingFrame(variable, env) {
    for (;;) {
      if (env === null) return false;
      if (env.car.car === LET || env.car.car === LETREC) {
        if (assq(variable, env.car.cdr.car) !== false) return env.car;
      } else if (env.car.car === LAMBDA) {
        if (memq(variable, env.car.cdr.car) !== false) return env.car;
      } else {
        throw new Error('ill-formed environment');
      }
      env = env.cdr;
    }
  }

  function boundExpr(variable, frame) {
    if (frame.car === LET || frame.car === LETREC) return assq(variable, frame.cdr.car).cdr.car;
    if (frame.car === LAMBDA) return notConstant;
    throw new Error('ill-formed frame');
  }

  function addBinding(val, frame, name) {
    // Its calls of itself are tail calls: a loop.
    function findVal(val, bindings) {
      for (;;) {
        if (bindings === null) return false;
        if (equal(val, bindings.car.cdr.car)) return bindings.car.car; // *kludge* equal? is not exactly what we want...
        bindings = bindings.cdr;
      }
    }
    const found = findVal(val, frame.cdr.car);
    if (found !== false) return found;
    const variable = newVariable(name);
    getLastPair(frame.cdr.car).cdr = cons(cons(variable, cons(val, null)), null);
    return variable;
  }

  // `for-each!`, which calls `proc!` on each pair of the list (`forEach` is `(scheme base)`'s
  // `for-each`). Its one call of itself is a tail call: a loop.
  function forEachBang(proc, l) {
    for (; l !== null; l = l.cdr) proc(l);
  }

  // It calls itself only outside tail position: a recursion.
  function argPattern(exps) {
    if (exps === null) return null;
    return cons(constExpr(exps.car) ? constValue(exps.car) : notConstant, argPattern(exps.cdr));
  }

  // ---------------------------------------------------------------------------
  // Knowledge about primitive procedures
  // ---------------------------------------------------------------------------

  // `*primitives*`, built once as the program loads.
  const primitives = fromArray([
    cons(datum('car'), (args) => length(args) === 1
      && args.car instanceof Pair
      && quot(args.car.car)),
    cons(datum('cdr'), (args) => length(args) === 1
      && args.car instanceof Pair
      && quot(args.car.cdr)),
    cons(datum('+'), (args) => xevery(isNumber, args)
      && quot(sum(args, 0))),
    cons(datum('*'), (args) => xevery(isNumber, args)
      && quot(product(args, 1))),
    cons(datum('-'), (args) => length(args) > 0
      && xevery(isNumber, args)
      && quot(args.cdr === null ? -args.car : args.car - sum(args.cdr, 0))),
    cons(datum('/'), (args) => length(args) > 1
      && xevery(isNumber, args)
      && quot(args.cdr === null ? 1 / args.car : args.car / product(args.cdr, 1))),
    cons(datum('<'), (args) => length(args) === 2
      && xevery(isNumber, args)
      && quot(args.car < args.cdr.car)),
    cons(datum('='), (args) => length(args) === 2
      && xevery(isNumber, args)
      && quot(args.car === args.cdr.car)),
    cons(datum('>'), (args) => length(args) === 2
      && xevery(isNumber, args)
      && quot(args.car > args.cdr.car)),
    cons(datum('eq?'), (args) => length(args) === 2
      && quot(args.car === args.cdr.car)),
    cons(datum('not'), (args) => length(args) === 1
      && quot(args.car === false)),
    cons(datum('null?'), (args) => length(args) === 1
      && quot(args.car === null)),
    cons(datum('pair?'), (args) => length(args) === 1
      && quot(args.car instanceof Pair)),
    cons(datum('symbol?'), (args) => length(args) === 1
      && quot(args.car instanceof Sym))
  ]);

  // Its call of itself is a tail call: a loop.
  function sum(lst, n) {
    for (; lst !== null; lst = lst.cdr) n = n + lst.car;
    return n;
  }

  // Its call of itself is a tail call: a loop.
  function product(lst, n) {
    for (; lst !== null; lst = lst.cdr) n = n * lst.car;
    return n;
  }

  function reduceGlobal(name, args) {
    const x = assq(name, primitives);
    return x !== false && x.cdr(args);
  }

  function constantFoldGlobal(name, exprs) {
    // It calls itself only outside tail position: a recursion.
    function flatten(args, op) {
      if (args === null) return null;
      if (args.car instanceof Pair && args.car.car === op) return append(flatten(args.car.cdr, op), flatten(args.cdr, op));
      return cons(args.car, flatten(args.cdr, op));
    }

    const args = name === PLUS || name === TIMES // associative ops
      ? flatten(exprs, name)
      : exprs;
    const folded = xevery(constExpr, args) && reduceGlobal(name, map(constValue, args));
    if (folded !== false) return folded;
    const pattern = argPattern(args);
    const nonConst = removeConstant(args, pattern);
    // The Scheme's `const`, a word JavaScript keeps.
    const constants = map(constValue, extractConstant(args, pattern));
    if (name === PLUS) { // + is commutative
      const x = reduceGlobal(PLUS, constants);
      if (x !== false) {
        const y = constValue(x);
        return cons(PLUS, y === 0 ? nonConst : cons(x, nonConst));
      }
      return cons(name, args);
    }
    if (name === TIMES) { // * is commutative
      const x = reduceGlobal(TIMES, constants);
      if (x !== false) {
        const y = constValue(x);
        return cons(TIMES, y === 1 ? nonConst : cons(x, nonConst));
      }
      return cons(name, args);
    }
    if (name === CONS) {
      if (constExpr(args.cdr.car) && constValue(args.cdr.car) === null) return cons(LIST, cons(args.car, null));
      if (args.cdr.car instanceof Pair && args.cdr.car.car === LIST) return cons(LIST, cons(args.car, args.cdr.car.cdr));
      return cons(name, args);
    }
    return cons(name, args);
  }

  // ---------------------------------------------------------------------------
  // Examples
  // ---------------------------------------------------------------------------

  function tryPeval(proc, args) {
    return partialEvaluate(proc, args);
  }

  // The examples and the other quoted constants, built once as the program loads.
  const example1 = datum(`
    (lambda (a b c)
      (if (null? a) b (+ (car a) c)))`);

  const example2 = datum(`
    (lambda (x y)
      (let ((q (lambda (a b) (if (< a 0) b (- 10 b)))))
        (if (< x 0) (q (- y) (- x)) (q y x))))`);

  const example3 = datum(`
    (lambda (l n)
      (letrec ((add-list
                (lambda (l n)
                  (if (null? l)
                      '()
                      (cons (+ (car l) n) (add-list (cdr l) n))))))
        (add-list l n)))`);

  const example4 = datum(`
    (lambda (exp env)
      (letrec ((eval
                (lambda (exp env)
                  (letrec ((eval-list
                            (lambda (l env)
                              (if (null? l)
                                  '()
                                  (cons (eval (car l) env)
                                        (eval-list (cdr l) env))))))
                    (if (symbol? exp) (lookup exp env)
                        (if (not (pair? exp)) exp
                            (if (eq? (car exp) 'quote) (car (cdr exp))
                                (apply (eval (car exp) env)
                                       (eval-list (cdr exp) env)))))))))
        (eval exp env)))`);

  const example5 = datum(`
    (lambda (a b)
      (letrec ((funct
                (lambda (x)
                  (+ x b (if (< x 1) 0 (funct (- x 1)))))))
        (funct a)))`);

  const example6 = datum(`
    (lambda ()
      (letrec ((fib
                (lambda (x)
                  (if (< x 2) x (+ (fib (- x 1)) (fib (- x 2)))))))
        (fib 10)))`);

  const example7 = datum(`
    (lambda (input)
      (letrec ((copy (lambda (in)
                       (if (pair? in)
                           (cons (copy (car in))
                                 (copy (cdr in)))
                           in))))
        (copy input)))`);

  // Defined by the Scheme though `test` does not use it.
  const example8 = datum(`
    (lambda (input)
      (letrec ((reverse (lambda (in result)
                          (if (pair? in)
                              (reverse (cdr in) (cons (car in) result))
                              result))))
        (reverse input '())))`);

  const LIST_10_11 = datum('(10 11)');
  const LIST_1_2_3 = datum('(1 2 3)');
  const X = datum('x');
  const LIST_F_1_2_3 = datum('(f 1 2 3)');
  const ALPHABET = datum('(a b c d e f g h i j k l m n o p q r s t u v w x y z)');

  function test(input1, input2) {
    currentNum = 0;
    return cons(tryPeval(example1, cons(LIST_10_11, cons(notConstant, cons(1, null)))),
      cons(tryPeval(example2, cons(notConstant, cons(1, null))),
        cons(tryPeval(example3, cons(notConstant, cons(1, null))),
          cons(tryPeval(example3, cons(LIST_1_2_3, cons(notConstant, null))),
            cons(tryPeval(example4, cons(X, cons(notConstant, null))),
              cons(tryPeval(example4, cons(LIST_F_1_2_3, cons(notConstant, null))),
                cons(tryPeval(example5, cons(5, cons(notConstant, null))),
                  cons(tryPeval(example6, null),
                    cons(tryPeval(example7, cons(ALPHABET, null)),
                      cons(tryPeval(input1, input2),
                        null))))))))));
  }

  // `list?`, which `scheme.js` lacks, for the check of the result.
  function isList(x) {
    let slow = x;
    for (;;) {
      if (x === null) return true;
      if (!(x instanceof Pair)) return false;
      x = x.cdr;
      if (x === null) return true;
      if (!(x instanceof Pair)) return false;
      x = x.cdr;
      slow = slow.cdr;
      if (x === slow) return false;
    }
  }

  const count = read();
  const input1 = read();
  const input2 = read();
  const output = read();
  return {
    name: `peval:${count}`,
    count,
    thunk: () => test(hide(count, input1), hide(count, input2)),
    ok: (result) => isList(result) && length(result) === 10 && equal(listRef(result, 9), output)
  };
};
