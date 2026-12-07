/** `sboyer` (`src/sboyer.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).sboyer = (read) => {
  const { Pair, hide, intern, cons, map, assq, equal, datum } = PlainScheme;

  const alist = datum(`
         ((x f (plus (plus a b)
                     (plus c (zero))))
          (y f (times (times a b)
                      (plus c d)))
          (z f (reverse (append (append a b)
                                (nil))))
          (u equal (plus a b)
             (difference x y))
          (w lessp (remainder a b)
             (member a (length b))))`);

  const term = datum(`
         (implies (and (implies x y)
                       (and (implies y z)
                            (and (implies z u)
                                 (implies u w))))
                  (implies x w))`);

  let setupBoyer = () => true; // assigned below
  let testBoyer = () => true; // assigned below

  // The `(let () ...)` whose body assigns `setupBoyer` and `testBoyer`: a scope of its own.
  (() => {
    // ---------------------------------------------------------------------------
    // The first phase: the lemmas are attached to symbol-records, one for each
    // symbol, kept in an association list.
    // ---------------------------------------------------------------------------

    // The quoted constants of the procedures below, each built once as the program loads.
    const LEMMA_LIST = datum(`
            ((equal (compile form)
                    (reverse (codegen (optimize form)
                                      (nil))))
             (equal (eqp x y)
                    (equal (fix x)
                           (fix y)))
             (equal (greaterp x y)
                    (lessp y x))
             (equal (lesseqp x y)
                    (not (lessp y x)))
             (equal (greatereqp x y)
                    (not (lessp x y)))
             (equal (boolean x)
                    (or (equal x (t))
                        (equal x (f))))
             (equal (iff x y)
                    (and (implies x y)
                         (implies y x)))
             (equal (even1 x)
                    (if (zerop x)
                        (t)
                        (odd (_1- x))))
             (equal (countps- l pred)
                    (countps-loop l pred (zero)))
             (equal (fact- i)
                    (fact-loop i 1))
             (equal (reverse- x)
                    (reverse-loop x (nil)))
             (equal (divides x y)
                    (zerop (remainder y x)))
             (equal (assume-true var alist)
                    (cons (cons var (t))
                          alist))
             (equal (assume-false var alist)
                    (cons (cons var (f))
                          alist))
             (equal (tautology-checker x)
                    (tautologyp (normalize x)
                                (nil)))
             (equal (falsify x)
                    (falsify1 (normalize x)
                              (nil)))
             (equal (prime x)
                    (and (not (zerop x))
                         (not (equal x (add1 (zero))))
                         (prime1 x (_1- x))))
             (equal (and p q)
                    (if p (if q (t)
                              (f))
                        (f)))
             (equal (or p q)
                    (if p (t)
                        (if q (t)
                            (f))))
             (equal (not p)
                    (if p (f)
                        (t)))
             (equal (implies p q)
                    (if p (if q (t)
                              (f))
                        (t)))
             (equal (fix x)
                    (if (numberp x)
                        x
                        (zero)))
             (equal (if (if a b c)
                        d e)
                    (if a (if b d e)
                        (if c d e)))
             (equal (zerop x)
                    (or (equal x (zero))
                        (not (numberp x))))
             (equal (plus (plus x y)
                          z)
                    (plus x (plus y z)))
             (equal (equal (plus a b)
                           (zero))
                    (and (zerop a)
                         (zerop b)))
             (equal (difference x x)
                    (zero))
             (equal (equal (plus a b)
                           (plus a c))
                    (equal (fix b)
                           (fix c)))
             (equal (equal (zero)
                           (difference x y))
                    (not (lessp y x)))
             (equal (equal x (difference x y))
                    (and (numberp x)
                         (or (equal x (zero))
                             (zerop y))))
             (equal (meaning (plus-tree (append x y))
                             a)
                    (plus (meaning (plus-tree x)
                                   a)
                          (meaning (plus-tree y)
                                   a)))
             (equal (meaning (plus-tree (plus-fringe x))
                             a)
                    (fix (meaning x a)))
             (equal (append (append x y)
                            z)
                    (append x (append y z)))
             (equal (reverse (append a b))
                    (append (reverse b)
                            (reverse a)))
             (equal (times x (plus y z))
                    (plus (times x y)
                          (times x z)))
             (equal (times (times x y)
                           z)
                    (times x (times y z)))
             (equal (equal (times x y)
                           (zero))
                    (or (zerop x)
                        (zerop y)))
             (equal (exec (append x y)
                          pds envrn)
                    (exec y (exec x pds envrn)
                          envrn))
             (equal (mc-flatten x y)
                    (append (flatten x)
                            y))
             (equal (member x (append a b))
                    (or (member x a)
                        (member x b)))
             (equal (member x (reverse y))
                    (member x y))
             (equal (length (reverse x))
                    (length x))
             (equal (member a (intersect b c))
                    (and (member a b)
                         (member a c)))
             (equal (nth (zero)
                         i)
                    (zero))
             (equal (exp i (plus j k))
                    (times (exp i j)
                           (exp i k)))
             (equal (exp i (times j k))
                    (exp (exp i j)
                         k))
             (equal (reverse-loop x y)
                    (append (reverse x)
                            y))
             (equal (reverse-loop x (nil))
                    (reverse x))
             (equal (count-list z (sort-lp x y))
                    (plus (count-list z x)
                          (count-list z y)))
             (equal (equal (append a b)
                           (append a c))
                    (equal b c))
             (equal (plus (remainder x y)
                          (times y (quotient x y)))
                    (fix x))
             (equal (power-eval (big-plus1 l i base)
                                base)
                    (plus (power-eval l base)
                          i))
             (equal (power-eval (big-plus x y i base)
                                base)
                    (plus i (plus (power-eval x base)
                                  (power-eval y base))))
             (equal (remainder y 1)
                    (zero))
             (equal (lessp (remainder x y)
                           y)
                    (not (zerop y)))
             (equal (remainder x x)
                    (zero))
             (equal (lessp (quotient i j)
                           i)
                    (and (not (zerop i))
                         (or (zerop j)
                             (not (equal j 1)))))
             (equal (lessp (remainder x y)
                           x)
                    (and (not (zerop y))
                         (not (zerop x))
                         (not (lessp x y))))
             (equal (power-eval (power-rep i base)
                                base)
                    (fix i))
             (equal (power-eval (big-plus (power-rep i base)
                                          (power-rep j base)
                                          (zero)
                                          base)
                                base)
                    (plus i j))
             (equal (gcd x y)
                    (gcd y x))
             (equal (nth (append a b)
                         i)
                    (append (nth a i)
                            (nth b (difference i (length a)))))
             (equal (difference (plus x y)
                                x)
                    (fix y))
             (equal (difference (plus y x)
                                x)
                    (fix y))
             (equal (difference (plus x y)
                                (plus x z))
                    (difference y z))
             (equal (times x (difference c w))
                    (difference (times c x)
                                (times w x)))
             (equal (remainder (times x z)
                               z)
                    (zero))
             (equal (difference (plus b (plus a c))
                                a)
                    (plus b c))
             (equal (difference (add1 (plus y z))
                                z)
                    (add1 y))
             (equal (lessp (plus x y)
                           (plus x z))
                    (lessp y z))
             (equal (lessp (times x z)
                           (times y z))
                    (and (not (zerop z))
                         (lessp x y)))
             (equal (lessp y (plus x y))
                    (not (zerop x)))
             (equal (gcd (times x z)
                         (times y z))
                    (times z (gcd x y)))
             (equal (value (normalize x)
                           a)
                    (value x a))
             (equal (equal (flatten x)
                           (cons y (nil)))
                    (and (nlistp x)
                         (equal x y)))
             (equal (listp (gopher x))
                    (listp x))
             (equal (samefringe x y)
                    (equal (flatten x)
                           (flatten y)))
             (equal (equal (greatest-factor x y)
                           (zero))
                    (and (or (zerop y)
                             (equal y 1))
                         (equal x (zero))))
             (equal (equal (greatest-factor x y)
                           1)
                    (equal x 1))
             (equal (numberp (greatest-factor x y))
                    (not (and (or (zerop y)
                                  (equal y 1))
                              (not (numberp x)))))
             (equal (times-list (append x y))
                    (times (times-list x)
                           (times-list y)))
             (equal (prime-list (append x y))
                    (and (prime-list x)
                         (prime-list y)))
             (equal (equal z (times w z))
                    (and (numberp z)
                         (or (equal z (zero))
                             (equal w 1))))
             (equal (greatereqp x y)
                    (not (lessp x y)))
             (equal (equal x (times x y))
                    (or (equal x (zero))
                        (and (numberp x)
                             (equal y 1))))
             (equal (remainder (times y x)
                               y)
                    (zero))
             (equal (equal (times a b)
                           1)
                    (and (not (equal a (zero)))
                         (not (equal b (zero)))
                         (numberp a)
                         (numberp b)
                         (equal (_1- a)
                                (zero))
                         (equal (_1- b)
                                (zero))))
             (equal (lessp (length (delete x l))
                           (length l))
                    (member x l))
             (equal (sort2 (delete x l))
                    (delete x (sort2 l)))
             (equal (dsort x)
                    (sort2 x))
             (equal (length (cons x1
                                  (cons x2
                                        (cons x3 (cons x4
                                                       (cons x5
                                                             (cons x6 x7)))))))
                    (plus 6 (length x7)))
             (equal (difference (add1 (add1 x))
                                2)
                    (fix x))
             (equal (quotient (plus x (plus x y))
                              2)
                    (plus x (quotient y 2)))
             (equal (sigma (zero)
                           i)
                    (quotient (times i (add1 i))
                              2))
             (equal (plus x (add1 y))
                    (if (numberp y)
                        (add1 (plus x y))
                        (add1 x)))
             (equal (equal (difference x y)
                           (difference z y))
                    (if (lessp x y)
                        (not (lessp y z))
                        (if (lessp z y)
                            (not (lessp y x))
                            (equal (fix x)
                                   (fix z)))))
             (equal (meaning (plus-tree (delete x y))
                             a)
                    (if (member x y)
                        (difference (meaning (plus-tree y)
                                             a)
                                    (meaning x a))
                        (meaning (plus-tree y)
                                 a)))
             (equal (times x (add1 y))
                    (if (numberp y)
                        (plus x (times x y))
                        (fix x)))
             (equal (nth (nil)
                         i)
                    (if (zerop i)
                        (nil)
                        (zero)))
             (equal (last (append a b))
                    (if (listp b)
                        (last b)
                        (if (listp a)
                            (cons (car (last a))
                                  b)
                            b)))
             (equal (equal (lessp x y)
                           z)
                    (if (lessp x y)
                        (equal (t) z)
                        (equal (f) z)))
             (equal (assignment x (append a b))
                    (if (assignedp x a)
                        (assignment x a)
                        (assignment x b)))
             (equal (car (gopher x))
                    (if (listp x)
                        (car (flatten x))
                        (zero)))
             (equal (flatten (cdr (gopher x)))
                    (if (listp x)
                        (cdr (flatten x))
                        (cons (zero)
                              (nil))))
             (equal (quotient (times y x)
                              y)
                    (if (zerop y)
                        (zero)
                        (fix x)))
             (equal (get j (set i val mem))
                    (if (eqp j i)
                        val
                        (get j mem))))`);
    const EQUAL = intern('equal');
    const LEMMAS = intern('lemmas');
    const IF = intern('if');
    const OR = intern('or');
    const IMPLIES = intern('implies');
    const AND = intern('and');
    const STAR = intern('*');
    // `'(f)` is written twice in the Scheme, in `test` and in `setup-boyer`, `'(t)` once;
    // nothing changes them, so one constant serves both places.
    const QUOTED_F = datum('(f)');
    const QUOTED_T = datum('(t)');

    function setup() {
      return addLemmaLst(LEMMA_LIST);
    }

    // Its one call of itself is a tail call: a loop.
    function addLemmaLst(lst) {
      for (;;) {
        if (lst === null) return true;
        addLemma(lst.car);
        lst = lst.cdr;
      }
    }

    function addLemma(term) {
      if (term instanceof Pair && term.car === EQUAL && term.cdr.car instanceof Pair) {
        return put(term.cdr.car.car, LEMMAS, cons(translateTerm(term), get(term.cdr.car.car, LEMMAS)));
      }
      throw new Error('ADD-LEMMA did not like term:  ', { cause: term });
    }

    // Translates a term by replacing its constructor symbols by symbol-records.

    function translateTerm(term) {
      if (!(term instanceof Pair)) return term;
      return cons(symbolToSymbolRecord(term.car), translateArgs(term.cdr));
    }

    function translateArgs(lst) {
      if (lst === null) return null;
      return cons(translateTerm(lst.car), translateArgs(lst.cdr));
    }

    // For debugging only, never called, as in the Scheme.
    function untranslateTerm(term) {
      if (!(term instanceof Pair)) return term;
      return cons(getName(term.car), map(untranslateTerm, term.cdr));
    }

    function put(sym, property, value) {
      return putLemmas(symbolToSymbolRecord(sym), value);
    }

    function get(sym, property) {
      return getLemmas(symbolToSymbolRecord(sym));
    }

    function symbolToSymbolRecord(sym) {
      const x = assq(sym, symbolRecordsAlist);
      if (x !== false) return x.cdr;
      const r = makeSymbolRecord(sym);
      symbolRecordsAlist = cons(cons(sym, r), symbolRecordsAlist);
      return r;
    }

    // Association list of symbols and symbol-records.

    let symbolRecordsAlist = null;

    // A symbol-record is a vector, as in the Scheme, so an array, with two fields:
    // the symbol (for debugging) and the list of lemmas associated with the symbol.

    function makeSymbolRecord(sym) {
      return [sym, null];
    }

    function putLemmas(symbolRecord, lemmas) {
      symbolRecord[1] = lemmas;
    }

    function getLemmas(symbolRecord) {
      return symbolRecord[1];
    }

    function getName(symbolRecord) {
      return symbolRecord[0];
    }

    function symbolRecordEqual(r1, r2) {
      return r1 === r2;
    }

    // ---------------------------------------------------------------------------
    // The second phase: the test problem is made, rewritten by the lemmas, and
    // checked to be a tautology.
    // ---------------------------------------------------------------------------

    function test(alist, term, n) {
      // The `do`, a loop over its own `term` and `n`, for which the parameters serve.
      for (; n !== 0; n = n - 1) term = cons(OR, cons(term, cons(QUOTED_F, null)));
      term = applySubst(translateAlist(alist), translateTerm(term));
      return tautp(term);
    }

    function translateAlist(alist) {
      if (alist === null) return null;
      return cons(cons(alist.car.car, translateTerm(alist.car.cdr)), translateAlist(alist.cdr));
    }

    function applySubst(alist, term) {
      if (!(term instanceof Pair)) {
        const tempTemp = assq(term, alist);
        return tempTemp !== false ? tempTemp.cdr : term;
      }
      return cons(term.car, applySubstLst(alist, term.cdr));
    }

    function applySubstLst(alist, lst) {
      if (lst === null) return null;
      return cons(applySubst(alist, lst.car), applySubstLst(alist, lst.cdr));
    }

    function tautp(x) {
      return tautologyp(rewrite(x), null, null);
    }

    // Its tail calls of itself (the inner `cond`'s first two arms and the `and`'s last operand) are
    // jumps; its other call of itself, the `and`'s first operand, stays a call.
    function tautologyp(x, trueLst, falseLst) {
      for (;;) {
        if (truep(x, trueLst)) return true;
        if (falsep(x, falseLst)) return false;
        if (!(x instanceof Pair)) return false;
        if (x.car === ifConstructor) {
          if (truep(x.cdr.car, trueLst)) {
            x = x.cdr.cdr.car;
            continue;
          }
          if (falsep(x.cdr.car, falseLst)) {
            x = x.cdr.cdr.cdr.car;
            continue;
          }
          if (!tautologyp(x.cdr.cdr.car, cons(x.cdr.car, trueLst), falseLst)) return false;
          const nextFalseLst = cons(x.cdr.car, falseLst);
          x = x.cdr.cdr.cdr.car;
          falseLst = nextFalseLst;
          continue;
        }
        return false;
      }
    }

    let ifConstructor = STAR; // becomes symbolToSymbolRecord(IF)

    let rewriteCount = 0; // sanity check

    // The next procedure is Henry Baker's sharing CONS, which avoids allocation if the
    // result is already in hand. The REWRITE and REWRITE-ARGS procedures have been
    // modified to use SCONS instead of CONS.

    function scons(x, y, original) {
      return x === original.car && y === original.cdr ? original : cons(x, y);
    }

    function rewrite(term) {
      rewriteCount = rewriteCount + 1;
      if (!(term instanceof Pair)) return term;
      return rewriteWithLemmas(scons(term.car, rewriteArgs(term.cdr), term), getLemmas(term.car));
    }

    function rewriteArgs(lst) {
      if (lst === null) return null;
      return scons(rewrite(lst.car), rewriteArgs(lst.cdr), lst);
    }

    // Its one call of itself is a tail call: a loop. Its tail call of `rewrite` stays a call.
    function rewriteWithLemmas(term, lst) {
      for (;;) {
        if (lst === null) return term;
        if (oneWayUnify(term, lst.car.cdr.car)) return rewrite(applySubst(unifySubst, lst.car.cdr.cdr.car));
        lst = lst.cdr;
      }
    }

    let unifySubst = STAR;

    function oneWayUnify(term1, term2) {
      unifySubst = null;
      return oneWayUnify1(term1, term2);
    }

    function oneWayUnify1(term1, term2) {
      if (!(term2 instanceof Pair)) {
        const tempTemp = assq(term2, unifySubst);
        if (tempTemp !== false) return termEqual(term1, tempTemp.cdr);
        if (typeof term2 === 'number') return equal(term1, term2); // This bug fix makes nboyer 10-25% slower!
        unifySubst = cons(cons(term2, term1), unifySubst);
        return true;
      }
      if (!(term1 instanceof Pair)) return false;
      if (term1.car === term2.car) return oneWayUnify1Lst(term1.cdr, term2.cdr);
      return false;
    }

    // Its one call of itself is a tail call: a loop.
    function oneWayUnify1Lst(lst1, lst2) {
      for (;;) {
        if (lst1 === null) return lst2 === null;
        if (lst2 === null) return false;
        if (!oneWayUnify1(lst1.car, lst2.car)) return false;
        lst1 = lst1.cdr;
        lst2 = lst2.cdr;
      }
    }

    function falsep(x, lst) {
      return termEqual(x, falseTerm) || termMember(x, lst);
    }

    function truep(x, lst) {
      return termEqual(x, trueTerm) || termMember(x, lst);
    }

    let falseTerm = STAR; // becomes translateTerm(QUOTED_F)
    let trueTerm = STAR; // becomes translateTerm(QUOTED_T)

    // The next two procedures were in the original benchmark but were never used.

    function transOfImplies(n) {
      return translateTerm(cons(IMPLIES, cons(transOfImplies1(n), cons(cons(IMPLIES, cons(0, cons(n, null))), null))));
    }

    function transOfImplies1(n) {
      if (equal(n, 1)) return cons(IMPLIES, cons(0, cons(1, null)));
      return cons(AND, cons(cons(IMPLIES, cons(n - 1, cons(n, null))), cons(transOfImplies1(n - 1), null)));
    }

    // Translated terms can be circular structures, which can't be compared using
    // Scheme's equal? and member procedures, so we use these instead.

    function termEqual(x, y) {
      if (x instanceof Pair) {
        return y instanceof Pair && symbolRecordEqual(x.car, y.car) && termArgsEqual(x.cdr, y.cdr);
      }
      return equal(x, y);
    }

    // Its one call of itself is a tail call: a loop.
    function termArgsEqual(lst1, lst2) {
      for (;;) {
        if (lst1 === null) return lst2 === null;
        if (lst2 === null) return false;
        if (!termEqual(lst1.car, lst2.car)) return false;
        lst1 = lst1.cdr;
        lst2 = lst2.cdr;
      }
    }

    // Its one call of itself is a tail call: a loop.
    function termMember(x, lst) {
      for (;;) {
        if (lst === null) return false;
        if (termEqual(x, lst.car)) return true;
        lst = lst.cdr;
      }
    }

    setupBoyer = () => {
      symbolRecordsAlist = null;
      ifConstructor = symbolToSymbolRecord(IF);
      falseTerm = translateTerm(QUOTED_F);
      trueTerm = translateTerm(QUOTED_T);
      return setup();
    };

    testBoyer = (alist, term, n) => {
      rewriteCount = 0;
      const answer = test(alist, term, n);
      return answer ? rewriteCount : false;
    };
  })();

  const count = read();
  const input = read();
  const output = read();
  return {
    name: `sboyer:${input}:${count}`,
    count,
    thunk: () => {
      setupBoyer();
      return testBoyer(alist, term, hide(count, input));
    },
    ok: (rewrites) => typeof rewrites === 'number' && rewrites === output
  };
};
