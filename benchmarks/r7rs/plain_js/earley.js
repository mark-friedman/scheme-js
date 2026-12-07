/** `earley` (`src/earley.scm`) in plain JavaScript, translated as `README.md` says. */
(globalThis.PLAIN_JS_KERNELS ??= {}).earley = (read) => {
  const { Pair, hide, cons, datum, fromArray, toArray, length, reverse, append, map, member, equal } = PlainScheme;

  // The quoted constants, built once as the program loads.
  const GRAMMAR = datum('( (s (a) (s s)) )');
  const S = datum('s');
  const A = datum('a');

  // The nested named `let`s of the Scheme below, each of whose ends calls the
  // `let` around it in tail position, are nested loops. `ind` returns an index
  // or #f, and a configuration set's slots hold an index, -1 or #f: 0 is true
  // in Scheme, so those are compared with `false`.

  function makeParser(grammar, lexer) {
    // Return vector of non-terminals in grammar.
    function nonTerminals(grammar) {
      // Use equal? for equality tests.
      function addNt(nt, nts) {
        return member(nt, nts) !== false ? nts : cons(nt, nts);
      }

      let nts = null;
      for (let defs = grammar; defs instanceof Pair; defs = defs.cdr) {
        const def = defs.car;
        const head = def.car;
        nts = addNt(head, nts);
        for (let rules = def.cdr; rules instanceof Pair; rules = rules.cdr) {
          const rule = rules.car;
          for (let l = rule; l instanceof Pair; l = l.cdr) {
            const nt = l.car;
            nts = addNt(nt, nts);
          }
        }
      }
      return toArray(reverse(nts)); // goal non-terminal must be at index 0
    }

    // Return index of non-terminal `nt` in `nts`.
    function ind(nt, nts) {
      for (let i = nts.length - 1; i >= 0; i = i - 1) {
        if (equal(nts[i], nt)) return i;
      }
      return false;
    }

    // Return nb of configurations in grammar.
    function nbConfigurations(grammar) {
      let nbConfs = 0;
      for (let defs = grammar; defs instanceof Pair; defs = defs.cdr) {
        const def = defs.car;
        for (let rules = def.cdr; rules instanceof Pair; rules = rules.cdr) {
          const rule = rules.car;
          for (let l = rule; l instanceof Pair; l = l.cdr) nbConfs = nbConfs + 1;
          nbConfs = nbConfs + 1;
        }
      }
      return nbConfs;
    }

    // First, associate a numeric identifier to every non-terminal in the
    // grammar (with the goal non-terminal associated with 0).
    const nts = nonTerminals(grammar); // id map = list of non-terms
    const nbNts = nts.length; // the number of non-terms
    const nbConfs = nbConfigurations(grammar) + nbNts; // the nb of confs
    const starters = new Array(nbNts).fill(null); // starters for every non-term
    const enders = new Array(nbNts).fill(null); // enders for every non-term
    const predictors = new Array(nbNts).fill(null); // predictors for every non-term
    const steps = new Array(nbConfs).fill(false); // what to do in a given conf
    const names = new Array(nbConfs).fill(false); // name of rules

    function setupTables(grammar, nts, starters, enders, predictors, steps, names) {
      function addConf(conf, nt, nts, klass) {
        const i = ind(nt, nts);
        klass[i] = cons(conf, klass[i]);
      }

      const nbNts = nts.length;

      for (let i = nbNts - 1; i >= 0; i = i - 1) {
        steps[i] = i - nbNts;
        names[i] = cons(nts[i], cons(0, null));
        enders[i] = cons(i, null);
      }

      // `conf` is threaded through all three loops, as their `let`s pass it on.
      let conf = nts.length;
      for (let defs = grammar; defs instanceof Pair; defs = defs.cdr) {
        const def = defs.car;
        const head = def.car;
        let ruleNum = 1;
        for (let rules = def.cdr; rules instanceof Pair; rules = rules.cdr) {
          const rule = rules.car;
          names[conf] = cons(head, cons(ruleNum, null));
          addConf(conf, head, nts, starters);
          for (let l = rule; l instanceof Pair; l = l.cdr) {
            const nt = l.car;
            steps[conf] = ind(nt, nts);
            addConf(conf, nt, nts, predictors);
            conf = conf + 1;
          }
          steps[conf] = ind(head, nts) - nbNts;
          addConf(conf, head, nts, enders);
          conf = conf + 1;
          ruleNum = ruleNum + 1;
        }
      }
    }

    // Now, for each non-terminal, compute the starters, enders and predictors and
    // the names and steps tables.
    setupTables(grammar, nts, starters, enders, predictors, steps, names);

    // Build the parser description
    const parserDescr = [lexer, nts, starters, enders, predictors, steps, names];

    return (input) => {
      // Return index of non-terminal `nt` in `nts`.
      function ind(nt, nts) {
        for (let i = nts.length - 1; i >= 0; i = i - 1) {
          if (equal(nts[i], nt)) return i;
        }
        return false;
      }

      // Transform token to parsing format.
      function compTok(tok, nts) {
        let l2 = null;
        for (let l1 = tok.cdr; l1 instanceof Pair; l1 = l1.cdr) {
          const i = ind(l1.car, nts);
          if (i !== false) l2 = cons(i, l2);
        }
        return cons(tok.car, reverse(l2));
      }

      function inputToTokens(input, lexer, nts) {
        return toArray(map((tok) => compTok(tok, nts), lexer(input)));
      }

      function makeStates(nbToks, nbConfs) {
        const states = new Array(nbToks + 1).fill(false);
        for (let i = nbToks; i >= 0; i = i - 1) {
          const v = new Array(nbConfs + 1).fill(false);
          v[0] = -1;
          states[i] = v;
        }
        return states;
      }

      function confSetGet(state, conf) {
        return state[conf + 1];
      }

      function confSetGetStar(state, stateNum, conf) {
        const confSet = confSetGet(state, conf);
        if (confSet !== false) return confSet;
        const newSet = new Array(stateNum + 6).fill(false);
        newSet[1] = -3; // old elems tail (points to head)
        newSet[2] = -1; // old elems head
        newSet[3] = -1; // new elems tail (points to head)
        newSet[4] = -1; // new elems head
        state[conf + 1] = newSet;
        return newSet;
      }

      function confSetMergeNew(confSet) {
        confSet[confSet[1] + 5] = confSet[4];
        confSet[1] = confSet[3];
        confSet[3] = -1;
        confSet[4] = -1;
      }

      function confSetHead(confSet) {
        return confSet[2];
      }

      function confSetNext(confSet, i) {
        return confSet[i + 5];
      }

      function confSetMember(state, conf, i) {
        const confSet = state[conf + 1];
        return confSet !== false ? confSetNext(confSet, i) : false;
      }

      function confSetAdjoin(state, confSet, conf, i) {
        const tail = confSet[3]; // put new element at tail
        confSet[i + 5] = -1;
        confSet[tail + 5] = i;
        confSet[3] = i;
        if (tail < 0) {
          confSet[0] = state[0];
          state[0] = conf;
        }
      }

      function confSetAdjoinStar(states, stateNum, l, i) {
        const state = states[stateNum];
        for (let l1 = l; l1 instanceof Pair; l1 = l1.cdr) {
          const conf = l1.car;
          const confSet = confSetGetStar(state, stateNum, conf);
          if (confSetNext(confSet, i) === false) confSetAdjoin(state, confSet, conf, i);
        }
      }

      function confSetAdjoinStarStar(states, statesStar, stateNum, conf, i) {
        const state = states[stateNum];
        if (confSetMember(state, conf, i) !== false) {
          const stateStar = statesStar[stateNum];
          const confSetStar = confSetGetStar(stateStar, stateNum, conf);
          if (confSetNext(confSetStar, i) === false) confSetAdjoin(stateStar, confSetStar, conf, i);
          return true;
        }
        return false;
      }

      function confSetUnion(state, confSet, conf, otherSet) {
        for (let i = confSetHead(otherSet); i >= 0; i = confSetNext(otherSet, i)) {
          if (confSetNext(confSet, i) === false) confSetAdjoin(state, confSet, conf, i);
        }
      }

      function forw(states, stateNum, starters, enders, predictors, steps, nts) {
        function predict(state, stateNum, confSet, conf, nt, starters, enders) {
          // add configurations which start the non-terminal `nt` to the
          // right of the dot
          for (let l = starters[nt]; l instanceof Pair; l = l.cdr) {
            const starter = l.car;
            const starterSet = confSetGetStar(state, stateNum, starter);
            if (confSetNext(starterSet, stateNum) === false) confSetAdjoin(state, starterSet, starter, stateNum);
          }

          // check for possible completion of the non-terminal `nt` to the
          // right of the dot
          for (let l = enders[nt]; l instanceof Pair; l = l.cdr) {
            const ender = l.car;
            if (confSetMember(state, ender, stateNum) !== false) {
              const next = conf + 1;
              const nextSet = confSetGetStar(state, stateNum, next);
              confSetUnion(state, nextSet, next, confSet);
            }
          }
        }

        function reduce(states, state, stateNum, confSet, head, preds) {
          // a non-terminal is now completed so check for reductions that
          // are now possible at the configurations `preds`
          for (let l = preds; l instanceof Pair; l = l.cdr) {
            const pred = l.car;
            for (let i = head; i >= 0; i = confSetNext(confSet, i)) {
              const predSet = confSetGet(states[i], pred);
              if (predSet !== false) {
                const next = pred + 1;
                const nextSet = confSetGetStar(state, stateNum, next);
                confSetUnion(state, nextSet, next, predSet);
              }
            }
          }
        }

        const state = states[stateNum];
        const nbNts = nts.length;
        for (let conf = state[0]; conf >= 0; conf = state[0]) {
          const step = steps[conf];
          const confSet = state[conf + 1];
          const head = confSet[4];
          state[0] = confSet[0];
          confSetMergeNew(confSet);
          if (step >= 0) {
            predict(state, stateNum, confSet, conf, step, starters, enders);
          } else {
            const preds = predictors[step + nbNts];
            reduce(states, state, stateNum, confSet, head, preds);
          }
        }
      }

      function forward(starters, enders, predictors, steps, nts, toks) {
        const nbToks = toks.length;
        const nbConfs = steps.length;
        const states = makeStates(nbToks, nbConfs);
        const goalStarters = starters[0];
        confSetAdjoinStar(states, 0, goalStarters, 0); // predict goal
        forw(states, 0, starters, enders, predictors, steps, nts);
        for (let i = 0; i < nbToks; i = i + 1) {
          const tokNts = toks[i].cdr;
          confSetAdjoinStar(states, i + 1, tokNts, i); // scan token
          forw(states, i + 1, starters, enders, predictors, steps, nts);
        }
        return states;
      }

      function produce(conf, i, j, enders, steps, toks, states, statesStar, nbNts) {
        const prev = conf - 1;
        if (conf >= nbNts && steps[prev] >= 0) {
          for (let l = enders[steps[prev]]; l instanceof Pair; l = l.cdr) {
            const ender = l.car;
            const enderSet = confSetGet(states[j], ender);
            if (enderSet !== false) {
              for (let k = confSetHead(enderSet); k >= 0; k = confSetNext(enderSet, k)) {
                // `(and ...)` for its effects: the second adjoin only if the first succeeds.
                if (k >= i && confSetAdjoinStarStar(states, statesStar, k, prev, i)) {
                  confSetAdjoinStarStar(states, statesStar, j, ender, k);
                }
              }
            }
          }
        }
      }

      function back(states, statesStar, stateNum, enders, steps, nbNts, toks) {
        const stateStar = statesStar[stateNum];
        for (let conf = stateStar[0]; conf >= 0; conf = stateStar[0]) {
          const confSet = stateStar[conf + 1];
          const head = confSet[4];
          stateStar[0] = confSet[0];
          confSetMergeNew(confSet);
          for (let i = head; i >= 0; i = confSetNext(confSet, i)) {
            produce(conf, i, stateNum, enders, steps, toks, states, statesStar, nbNts);
          }
        }
      }

      function backward(states, enders, steps, nts, toks) {
        const nbToks = toks.length;
        const nbConfs = steps.length;
        const nbNts = nts.length;
        const statesStar = makeStates(nbToks, nbConfs);
        const goalEnders = enders[0];
        for (let l = goalEnders; l instanceof Pair; l = l.cdr) {
          const conf = l.car;
          confSetAdjoinStarStar(states, statesStar, nbToks, conf, 0);
        }
        for (let i = nbToks; i >= 0; i = i - 1) {
          back(states, statesStar, i, enders, steps, nbNts, toks);
        }
        return statesStar;
      }

      function parsed(nt, i, j, nts, enders, states) {
        const ntStar = ind(nt, nts);
        if (ntStar !== false) {
          const nbNts = nts.length; // unused, as in the Scheme
          for (let l = enders[ntStar]; l instanceof Pair; l = l.cdr) {
            const conf = l.car;
            if (confSetMember(states[j], conf, i) !== false) return true;
          }
          return false;
        }
        return false;
      }

      // Recursive: its calls of itself are not tail calls.
      function derivTrees(conf, i, j, enders, steps, names, toks, states, nbNts) {
        const name = names[conf];

        if (name !== false) { // `conf` is at the start of a rule (either special or not)
          if (conf < nbNts) return cons(cons(name, cons(toks[i].car, null)), null);
          return cons(cons(name, null), null);
        }

        const prev = conf - 1;
        let l2 = null;
        for (let l1 = enders[steps[prev]]; l1 instanceof Pair; l1 = l1.cdr) {
          const ender = l1.car;
          const enderSet = confSetGet(states[j], ender);
          if (enderSet !== false) {
            for (let k = confSetHead(enderSet); k >= 0; k = confSetNext(enderSet, k)) {
              if (k >= i && confSetMember(states[k], prev, i) !== false) {
                const prevTrees = derivTrees(prev, i, k, enders, steps, names, toks, states, nbNts);
                const enderTrees = derivTrees(ender, k, j, enders, steps, names, toks, states, nbNts);
                for (let l3 = enderTrees; l3 instanceof Pair; l3 = l3.cdr) {
                  const enderTree = cons(l3.car, null);
                  for (let l4 = prevTrees; l4 instanceof Pair; l4 = l4.cdr) {
                    l2 = cons(append(l4.car, enderTree), l2);
                  }
                }
              }
            }
          }
        }
        return l2;
      }

      function derivTreesStar(nt, i, j, nts, enders, steps, names, toks, states) {
        const ntStar = ind(nt, nts);
        if (ntStar !== false) {
          const nbNts = nts.length;
          let trees = null;
          for (let l = enders[ntStar]; l instanceof Pair; l = l.cdr) {
            const conf = l.car;
            if (confSetMember(states[j], conf, i) !== false) {
              trees = append(derivTrees(conf, i, j, enders, steps, names, toks, states, nbNts), trees);
            }
          }
          return trees;
        }
        return false;
      }

      // Recursive: its calls of itself are not tail calls.
      function nbDerivTrees(conf, i, j, enders, steps, toks, states, nbNts) {
        const prev = conf - 1;
        if (conf < nbNts || steps[prev] < 0) return 1;
        let n = 0;
        for (let l = enders[steps[prev]]; l instanceof Pair; l = l.cdr) {
          const ender = l.car;
          const enderSet = confSetGet(states[j], ender);
          if (enderSet !== false) {
            for (let k = confSetHead(enderSet); k >= 0; k = confSetNext(enderSet, k)) {
              if (k >= i && confSetMember(states[k], prev, i) !== false) {
                const nbPrevTrees = nbDerivTrees(prev, i, k, enders, steps, toks, states, nbNts);
                const nbEnderTrees = nbDerivTrees(ender, k, j, enders, steps, toks, states, nbNts);
                n = n + nbPrevTrees * nbEnderTrees;
              }
            }
          }
        }
        return n;
      }

      function nbDerivTreesStar(nt, i, j, nts, enders, steps, toks, states) {
        const ntStar = ind(nt, nts);
        if (ntStar !== false) {
          const nbNts = nts.length;
          let nbTrees = 0;
          for (let l = enders[ntStar]; l instanceof Pair; l = l.cdr) {
            const conf = l.car;
            if (confSetMember(states[j], conf, i) !== false) {
              nbTrees = nbDerivTrees(conf, i, j, enders, steps, toks, states, nbNts) + nbTrees;
            }
          }
          return nbTrees;
        }
        return false;
      }

      const lexer = parserDescr[0];
      const nts = parserDescr[1];
      const starters = parserDescr[2];
      const enders = parserDescr[3];
      const predictors = parserDescr[4];
      const steps = parserDescr[5];
      const names = parserDescr[6];
      const toks = inputToTokens(input, lexer, nts);

      return [
        nts,
        starters,
        enders,
        predictors,
        steps,
        names,
        toks,
        backward(forward(starters, enders, predictors, steps, nts, toks), enders, steps, nts, toks),
        parsed,
        derivTreesStar,
        nbDerivTreesStar
      ];
    };
  }

  function parseToParsed(parse, nt, i, j) {
    const nts = parse[0];
    const enders = parse[2];
    const states = parse[7];
    const parsed = parse[8];
    return parsed(nt, i, j, nts, enders, states);
  }

  function parseToTrees(parse, nt, i, j) {
    const nts = parse[0];
    const enders = parse[2];
    const steps = parse[4];
    const names = parse[5];
    const toks = parse[6];
    const states = parse[7];
    const derivTreesStar = parse[9];
    return derivTreesStar(nt, i, j, nts, enders, steps, names, toks, states);
  }

  function parseToNbTrees(parse, nt, i, j) {
    const nts = parse[0];
    const enders = parse[2];
    const steps = parse[4];
    const toks = parse[6];
    const states = parse[7];
    const nbDerivTreesStar = parse[10];
    return nbDerivTreesStar(nt, i, j, nts, enders, steps, toks, states);
  }

  function test(input) {
    const p = makeParser(GRAMMAR, (l) => map((x) => cons(x, cons(x, null)), l));
    const x = p(input);
    const n = length(input);
    return length(parseToTrees(x, S, 0, n));
  }

  const count = read();
  const input1 = read();
  const output = read();
  return {
    name: `earley:${count}`,
    count,
    thunk: () => test(hide(count, fromArray(new Array(input1).fill(A)))),
    ok: (result) => equal(result, output)
  };
};
