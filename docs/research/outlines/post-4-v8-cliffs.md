# Post 4 — What V8 rewards (a measurement post, or a short series)

**Type.** A practitioner measurement post: the blog version of [paper 3](paper-3-what-v8-rewards.md).
It also works as a series, one post per engine behaviour.

**Length.** 3,000–5,000 words as one post, or 800–1,200 words for each of five or six posts. A
before-and-after table per effect, and one short JavaScript reproduction per effect.

**Working titles.**
- *Six V8 cliffs we hit compiling Scheme to JavaScript*
- *We measured the ceiling first: optimizations our compiler didn't need*
- *What V8 rewards: notes from compiling a dynamic language to JavaScript*

**The one thing a reader should leave with.** If you generate JavaScript, measure what an optimization
could buy before building it. The large effects were engine behaviours you only see in V8's traces,
not the optimizations a textbook ranks first.

**Modelled on:**
- **Vyacheslav Egorov, "Maybe you don't need Rust and WASM to speed up your JS" (2018)** for:
  - the exact V8 version and flags;
  - a baseline;
  - one effect per section, with its cause from a trace or the disassembly, a minimal diff and the
    number;
  - lessons split between JavaScript developers and engine implementers;
  - guesses labelled as guesses.
- **V8's "Maglev" post** for stating the test setup.
- **The "Sea of Nodes" post** for its respectful tone toward the designs not chosen.

---

## Beats

### 1. The provocation (first paragraph)

**Points to make:**
- **The provocation.** Our compiler's biggest speedups did not come from compiler optimizations. Of
  about thirty we measured, most would have bought 0–8%.
- **What did matter:** six things V8 does, each worth 1.2–7 times on the code it touched.

### 2. Setup

**Points to make:**
- **Engine and code.** Node v24.11.1, V8 version (look it up), Apple M1 Pro; what the generated code
  looks like, in two sentences.
- **How we measure:**
  - an unsound switch for the ceiling;
  - two copies of the repository side by side;
  - equal counts;
  - the median of N runs.
- **Link:** the stocktake harness.

**Evidence:** [../method.md](../method.md) §3–§5; [../results.md](../results.md) §1.

### 3. The ceilings: what we didn't build (one table)

The table of [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) §3, cut to eight rows, with one
sentence each.

**The punchline.** In a closed world, the one assumption worth making was "this primitive hasn't been
redefined" (1.16 times). Knowing the callee was worth nothing (1.00 times), because V8 already
predicts it.

### 4–9. One section per engine behaviour

Each section follows Egorov's pattern:
1. **The symptom,** with a number.
2. **How it was found:** `--trace-deopt`, `--trace-turbo-inlining`, a heap profile.
3. **A 15–25-line JavaScript reproduction** that shows the effect without any Scheme.
4. **The fix** in the generated code.
5. **Before and after.**
6. **V8-specific or general?** Say which, with a guess labelled as a guess, unless SpiderMonkey and
   JavaScriptCore were tried.

The six behaviours:
- **OSR and a never-taken branch:** a box in a branch that never runs slowed a hot float loop about 7
  times (R120).
- **One closure or three:** function context specialization only when a function has one closure, so
  a library made three times ran slower (R163).
- **Object literals pretenured:** saved frames as literals went to the old generation. Constructors
  instead made `ctak` 1.63 times faster (R164, task 135).
- **Dictionary mode:** a frozen null-prototype namespace, and `name` set after creation. Through the
  page bundle `nboyer` ran 1.92 times faster once fixed (R141, R110).
- **Slow paths inside a loop:** they keep TurboFan from compiling the loop as plain JavaScript. 1.05 ns
  a step against 0.57; 0.51 with the slow paths moved out (R165).
- **The inlining budget that wasn't the problem:** raising TurboFan's 460-byte limit changed little
  (R154). A negative result about the engine itself.

**Evidence:** [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) §4; the findings named.

### 10. Measuring went wrong more often than the code did

The table of [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) §5, cut to five rows. The copy
of the repository that ran a fifth faster (R142) is the best anecdote.

### 11. Lessons

**For people generating JavaScript:**
- measure ceilings;
- one closure per hot function;
- constructors for hot shapes;
- slow paths out of loops;
- no late `name`.

**For engine people** (Egorov's split): which of these would be worth documenting or changing.

---

## Before publishing

- Write the reproductions, and run them on a current Node, with Chrome's V8 version pinned.
- If possible, run them on SpiderMonkey and JavaScriptCore.
- Search the V8 blog and source for prior descriptions of each effect.
