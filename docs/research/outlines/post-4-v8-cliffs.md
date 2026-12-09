# Post 4: What V8 rewards (a measurement post, or a short series)

**Type.** A practitioner measurement post: the blog version of [paper 3](paper-3-what-v8-rewards.md).
It also works as a series, one post per engine behaviour. The draft is
[../drafts/post-4-v8-cliffs.md](../drafts/post-4-v8-cliffs.md).

**Length.** 4,000 to 5,500 words as one post, or 800 to 1,200 words for each of eight posts. A
before-and-after table per effect, and one short JavaScript reproduction per effect.

**Working titles.**
- *Eight V8 cliffs we hit compiling Scheme to JavaScript*
- *We measured the ceiling first: optimizations our compiler didn't need*
- *What V8 rewards: notes from compiling a dynamic language to JavaScript*

**The one thing a reader should leave with.** If you generate JavaScript, measure what an optimization
could buy before building it. The large effects were engine behaviours you only see in V8's traces,
not the optimizations a textbook ranks first.

**Why eight, not six.** The second stretch of work (2026-11-24 to 2026-12-08) added two V8 behaviours
that changed the generated code and that a practitioner can meet without Scheme: a `throw` that gets
dearer after about 200,000 (R217), and one type record per function shared by every caller (R185).
The ARM64 context-slot finding (R187 to R189) stays a short aside, since its cost was never explained.
JavaScriptCore's size limits and the stack depth per engine go in a short "Off V8" section, since they
are not V8's.

**Modelled on:**
- **Vyacheslav Egorov, "Maybe you don't need Rust and WASM to speed up your JS" (2018,
  `egorov2018rust`)** for:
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
- **The provocation.** Our compiler's biggest speedups did not come from compiler optimizations. Of 47
  ideas in our record, we measured 45, and most of the textbook's would have bought 0 to 9%.
- **What did matter:** eight things V8 does; seven worth about 1.1 to 8 times on the code they
  touched, the eighth (the inlining limit) not the cause we took it for.

### 2. Setup

**Points to make:**
- **Engine and code.** Node v24.11.1, V8 13.6.233.10-node.28 (results.md §1.1), Apple M1 Pro; what the generated code
  looks like, in two sentences. The suite ran on SpiderMonkey, JavaScriptCore and three browsers too,
  but the cliffs were diagnosed on V8 only.
- **How we measure:**
  - an unsound switch or a hand-edited build for the ceiling;
  - two copies of the repository side by side, A-B-B-A;
  - equal counts;
  - the median of N runs.
- **Link:** the runner and the ninth stocktake's report (`stock-2026-12-07.md`, `.html`).

**Evidence:** [../method.md](../method.md) §3 to §5, §14; [../results.md](../results.md) §1, §4.

### 3. The ceilings: what we didn't build (one table)

The tables of [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) §3, cut to twelve rows, with a
sentence or two each: direct calls, local calls, cross-library inlining (R214), contification (R216),
type inference (R162), the call-site tests and the one boolean (R215), tail-filling builders (R220),
Maranget trees (R209), TurboFan's inlining (R154), a closure as one function (built), the library's
`map` written at the call (R191, built), primitive guards (built).

**The punchline.** In a closed world, the one assumption worth making was "this primitive hasn't been
redefined" (1.16 times). Knowing the callee was worth nothing (1.00 times).

**The caution.** A hand ceiling can cheat: `ctak` 18x became 2.44x (R219), `map` 1.17x became 1.04x and
1.32x slower interpreted (R223).

### 4 to 11. One section per engine behaviour

Each section follows Egorov's pattern:
1. **The symptom,** with a number.
2. **How it was found:** `--trace-turbo-inlining`, `--prof`, a flag, a second copy of the runtime, the
   disassembly.
3. **A 15 to 25-line JavaScript reproduction** that shows the effect without any Scheme.
4. **The fix** in the generated code.
5. **Before and after.**
6. **V8-specific or general?** Say which, with a guess labelled as a guess, unless SpiderMonkey and
   JavaScriptCore were tried.

The eight behaviours:
- **OSR and a never-taken branch:** a box in a branch that never runs slowed a hot float loop about 7
  times (R120).
- **One closure or three:** function context specialization only when a function has one closure, so
  a library made three times ran slower (R163). Fixed by sharing the libraries (task 137).
- **Object literals pretenured:** saved frames as literals went to the old generation. Constructors
  instead made `ctak` 1.63 times faster (R164, task 135). `ctak` is two-state at the ninth stocktake.
- **Dictionary mode:** a frozen null-prototype namespace, and `name` set after creation. Through the
  page bundle `nboyer` ran 1.92 times faster once fixed (R141, R110).
- **Slow paths inside a loop:** they keep TurboFan from compiling the loop as plain JavaScript. 1.05 ns
  a step against 0.57; fixed by a copy of the loop on small integers, `sum` 2.29 to 2.41 times (R165,
  task 141, R173, R174).
- **The inlining budget that wasn't the problem:** raising TurboFan's 460-byte limit changed little
  (R154), but crossing it moved `sum` and explains `case-lambda` (R207).
- **A throw that gets dearer:** 840 ns, then 4,280 after 200,000. Escape by `throw` made `fibc` 8
  times slower, so escapes return instead (R217, R219). The DevTools `Runtime` domain's throw cost (task 151).
- **One type record per function, every caller:** the compiler's types carried into the program's
  helpers; `vector-ref` inline per site, `cpstak` 1.35 to 1.02 of built (R185, task 160).

Then a short aside, **one we can't explain:** ARM64 context-slot reach and `triangl` (R187 to R189).

**Evidence:** [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) §4; the findings named.

### 12. Off V8

Short. The other engines' runs ("of the speed our compiled code has on V8, a part is V8's"), the rule
"Chrome and V8 decide", JavaScriptCore's size limits (R192) and why the fix that slowed V8 was not
taken, and the stack per engine measured at load (R190).

### 13. Measuring went wrong more often than the code did

The table of [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) §5, cut to nine rows. The copy
of the repository that ran a fifth faster (R142) is the best anecdote. Puppeteer's protocol (task 151) is the one most likely to bite a
reader, and the parent-commit baseline (R212) is the one about pace.

### 14. Lessons

**For people generating JavaScript:**
- measure ceilings, and check they leave out nothing the real version must keep;
- one closure per hot function;
- constructors for hot shapes;
- slow paths out of loops;
- no late `name`;
- no `throw` for frequent control flow;
- inline hot helpers per site;
- benchmark in a process that has run other code, for longer than a microbenchmark;
- a parent commit for a baseline, `--trace-gc` for allocation, nothing attached to the page.

**For engine people** (Egorov's split): which of these would be worth documenting or changing,
including the throw step.

---

## Before publishing

- Write the reproductions, and run them on a current Node, with Chrome's V8 version pinned.
- If possible, run them on SpiderMonkey and JavaScriptCore.
- Search the V8 blog, source and tracker for prior descriptions of each effect, the throw step
  especially.
