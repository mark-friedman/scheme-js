# Paper 3: What V8 rewards: ceilings, cliffs and negative results

**Type.** Measurement and negative-results paper, workshop length.

**Working titles.**
- *What V8 Rewards: Ceilings, Cliffs and Negative Results from Compiling Scheme to JavaScript*
- *Measure the Ceiling First: Optimizations a Scheme-to-JavaScript Compiler Did Not Need*
- *Forty-Five Ceilings: What Mattered and What Didn't When Compiling a Dynamic Language to V8*

**Thesis, in one sentence.** For a dynamic-language compiler targeting a modern JavaScript engine, most
classic compiler optimizations proved not worth building once their unsound upper bounds were
measured. The large effects came from the engine's own behaviours and from measurement hygiene.

**Audience.** Implementers of compile-to-JavaScript languages; VM researchers.

**Venue and format.** Details are in [README.md](README.md), *Venues*.
- **MPLR:** research, 12 pages; or work in progress or industry, 6 pages. Deadline 11 June 2027, to be
  confirmed.
- **VMIL:** research or experience, 6-10 pages. It has no negative-results category, so frame the paper
  as an experience paper with measurements.

The draft has grown with the second stretch of work (2026-11-24 to 2026-12-08). At 12 pages, Table 1b
and §4.10 are the first candidates to shorten.

The blog version is [post-4-v8-cliffs.md](post-4-v8-cliffs.md). The draft is
[../drafts/paper-3-what-v8-rewards.md](../drafts/paper-3-what-v8-rewards.md).

**Opening device** (Serrano and Findler, MPLR 2025, `serrano2025wasm`). A boxed note under the
abstract: *This paper reports measurements and negative results; its techniques are not new. Its
purpose is to save compile-to-JavaScript implementers from building what will not pay.* Poirier, Rohou
and Serrano (`poirier2025falselead`) state the same purpose for their negative result: "to prevent other
researchers from entering the same dead-end".

**Why it is publishable.** Negative results are rarely written down, and these are quantified,
reproducible, and paired with the mechanism that explains each one. The project's method makes them
checkable:

- each was a belief recorded before it was measured;
- each measurement is an unsound ceiling, or a hand prototype;
- each result is in an append-only findings log (R1 to R223).

---

## The argument in four points

1. **Classic optimizations had low ceilings on V8.** Each was measured unsound, as an upper bound,
   before any design:
   - direct calls to known procedures, 1.00 to 1.03 times;
   - inlining across libraries, 1.00 on `modular-adt` (R214);
   - contification, level on `parsing` (R216);
   - effect analysis to drop call-site tests: the cost was the tests, not their size. One boolean built instead, 1.074 of a 1.107 ceiling (R215);
   - type and range inference, unnecessary;
   - lazy basic block versioning, not worth its machinery;
   - decision trees for `match`, tail modulo cons, multiple values in registers, a `case-lambda` form:
     each closed at its gate.

   The exceptions: primitive guards (1.16), a closure as one function (built, 1.088), and the
   library's higher-order procedures written at the call with their `lambda` (R191, built as cp0,
   `deriv` 1.46), a kind of inlining the first inlining ceiling did not measure.
2. **What mattered were engine behaviours** that no amount of IR work would have found: OSR exits,
   function context specialization, allocation-site pretenuring, dictionary-mode properties, slow
   paths in loops, TurboFan's inlining limit (not the cause, but a threshold), a `throw` dearer after
   about 200,000, one type record per function shared by every caller, and ARM64 context-slot reach.
   Between about 1.1 and 8 times on the code they touched. On other engines, JavaScriptCore's size
   limits and SpiderMonkey's `arguments` object changed the code under the rule that V8 decides.
3. **The measurements themselves were the biggest source of error:**
   - overfitted microbenchmarks;
   - an unsound configuration behind every early speedup;
   - a repository copy running code a fifth faster;
   - calibrated counts that differed between configurations;
   - Puppeteer's DevTools protocol doubling a throw's cost;
   - builds loaded as sloppy scripts;
   - a heap column read as allocation;
   - a benchmark measuring its own error path;
   - a baseline that was not the parent commit's;
   - machine load.
4. **A method that worked:** write the belief down, measure an unsound ceiling, then a profile, then
   two copies side by side. Keep the falsified beliefs. A ceiling is not a forecast, and a ceiling that
   leaves out what the sound version must keep bounds nothing.

---

## Section by section

### 1. Introduction (about 1 page)

**Points to make:**
- **The setting.** A self-hosted R7RS compiler to JavaScript, in production use in its own
  implementation, built from 2026-09-18 to 2026-12-08 in two stretches, the second ending with five
  days on an optimization plan written outside the project's process, with every design decision
  measured. Cite paper 1 or the system description for the design.
- **The claim.** On V8, the optimizations a compiler textbook ranks highest were mostly not worth
  building. The engine's own behaviours, and errors in measuring, decided more.
- **Engines.** Every diagnosis is V8's. The suite also ran on SpiderMonkey and JavaScriptCore and in
  three browsers before the plan; say so, and say what it changed (§4.10).
- **Contributions:**
  1. 47 alternatives, 45 measured, with numbers, including the outside plan's 13 gates;
  2. nine V8 behaviours that changed code generation, each with its mechanism and its size, and two
     other engines' limits;
  3. a catalogue of measurement errors and how each was caught;
  4. the method, as a checklist.

**Evidence:** [../results.md](../results.md) §6 (the ceilings table); [../method.md](../method.md) §4,
§13, §14.

### 2. The system and the method (about 1 page)

**Points to make:**
- **The system in one paragraph:** native-stack calls, a resumable twin per procedure, one boolean for
  every call's way back, a tier above an interpreter, closed and open units. Point to paper 1.
- **How each idea was tested:**
  - an unsound switch, a hand-edited build or a prototype that leaves out what the idea would remove,
    so the gain cannot be exceeded;
  - built ahead of time, to remove the tier's compile time;
  - two copies of the repository alike but for the change, A-B-B-A (R142);
  - counts equal across configurations (R166);
  - the rules the errors added: allocation from `--trace-gc` (R206), a parent-commit baseline (R212),
    library projections measured on the library's procedure in every configuration (R223), a fix
    found in a build timed in the process (R187).
- **The instruments:**
  - the canonical suite by workload class, the five modern programs apart, plain JavaScript as faithful
    translations since 2026-12-06;
  - the ninth stocktake (2026-12-07) for current figures;
  - `run_codegen.js` per construct, in both tiers (17 groups, then 48);
  - `run_tier.js` over the test files, the corpus and page-shaped programs;
  - `run_fast.js`, whose per-milestone figures are not stocktake figures.
- **The findings log:** 223 entries, 32 from the plan's five days, each since R109 stating the belief
  before the measurement.

**Evidence:** [../method.md](../method.md) §3 to §6, §14.2; [../results.md](../results.md) §1, §4.

### 3. Ceilings that said "don't build it" (about 2 pages)

**Table 1**, the first stretch: idea / what the unsound ceiling left out / programs / measured /
decision, and later. From [../considered_and_rejected.md](../considered_and_rejected.md) §2 and §9.3,
and [../results.md](../results.md) §6:

| idea | ceiling | decision, and later | source |
|---|---|---|---|
| direct calls to known globals, closed world | 1.00x | not built | R68, R153 |
| direct calls to known local procedures | 1.01-1.06x, geometric mean 1.03 | not built | task 138 |
| a closure as one function (no JavaScript-facing wrapper) | lists 1.08x | built soundly, list 1.088x, call 1.097x | task 139, task 142 |
| letting TurboFan inline our procedures | `nboyer` +1.5%, `deriv` -3%, `earley` -12% | not pursued | R154 |
| an inliner of the compiler's own | about 2% each in stack room and capture checks | demoted; then the library's higher-order procedures written at the call paid | R153, R191, P5.1 |
| no stack-room check; no capture check after calls | 1.02x each | demoted to code-size work | R153 |
| type and range inference for small integers | unnecessary: a 32-bit test gave 1.28x where removing every test gave 1.09x | not built | R162 |
| lazy basic block versioning | V8 already specializes typable tests | not recommended | assessment §C |
| dropping the reader's span from every pair | `earley` +5%, `sboyer` -3% | not done | task 53 |
| lexical addressing in the interpreter | at most about 1.17x | not done; slots built later in P7.2 | R4 |
| hash tables for the lowering's environments | lists average 1.85 and 6.8 entries | not done | task 17 |
| inline vector checks | slower than the primitive | reverted; inline later for R185's reason | R72, task 160 |
| **the one ceiling that paid: primitive guards in a closed world** | 1.16x of a 1.31x total | built | R153 |

**Table 1b**, the outside plan's 13 gates (from [../method.md](../method.md) §14.3): closed-world
records, native `async`, `R.MV` registers, multi-entry `case-lambda`, Maranget trees, hashed frames,
cross-library summaries, effect analysis, contification, escape by `throw`, TMC and trampoline
registers, floats across procedures, the closure-threaded interpreter.

**Points to make:**
- **What the closed world bought.** It looked as if it would pay on calls, and it paid only on guards
  (R153). The call path's costs are spread too thinly for any one removal to matter: "what a local
  maximum looks like" ([../results.md](../results.md) §3.4.6). The second stretch closed distance by
  several modest changes; at the ninth stocktake built ahead is 3.59x Chez on calls, 3.58x on lists,
  0.59x on floats.
- **Research questions** (Poirier, Rohou and Serrano's device), for the ceilings worth a paragraph:
  direct calls (and R214), V8's inlining and ours (R154 then R191), type inference (R162), the tests
  at every call site (R215), contification (R216), a closure as one function, primitive guards.
  - **RQa:** did the mechanism do what it should?
  - **RQb:** did it pay?

  Then explain why not. Separating "worked" from "paid" is what makes a negative result convincing.
- **A ceiling is not a forecast** (§3.3). The evaluator in Scheme (R148). Then the second stretch's
  six pairs of ceiling and built: closures reached, resumable forms 1.44 to 1.18, the boolean 1.107 to
  1.074, escapes `ctak` 18 to 2.44 (R219), floats 4.9/8.7/4.3 to 4.43/5.72/3.45, `map` 1.17 to 1.04
  and 1.32 slower interpreted (R223). Two hand ceilings left out what the sound version had to keep.

**Reasoning.** Lead with the tables. The paper's value is the breadth of measured negatives.

### 4. Engine behaviours that decided code generation (about 2.5 pages)

One subsection each: the symptom, the diagnosis tool, the mechanism, the fix, and the size of the
effect.

| behaviour | symptom | effect of the fix | source |
|---|---|---|---|
| **OSR exit inlined at a never-taken branch** | a raw-double loop slower than the boxed loop it replaced; a call or box in a never-taken branch slowed the loop about 7x | loops exit by `break` and box afterwards | R120 |
| **Function context specialization only with one closure** | library procedures slower in-process than built; each made three times, in three registries | libraries shared once per process: list class 1.10 to 1.04 of built, up front | R163, task 137; V8 code review 2680313002 |
| **Allocation-site pretenuring** | saved frames from object literals pretenured; `ctak`, `fibc`, `puzzle` 1.3-1.5x their built time | per-shape constructors: `ctak` 1.63x under the tier; `ctak` two-state at the ninth stocktake | R164, task 135 |
| **Dictionary-mode properties** | a frozen null-prototype namespace, and `name` set after creation | through the page bundle `nboyer` 1.92x, `browse` 1.77x (R141); `fib(30)` 50 to 34 ms (R110) | R141, R110 |
| **Slow paths inside a loop** | `sum`'s loop 1.05 ns a step against plain JavaScript's 0.57 | a copy on small integers: `sum` 2.29-2.41x, fixnum 1.24-1.26x; R173, R174 on the way | R165, task 141 |
| **TurboFan's 460-byte inlining limit** | the obvious explanation for slow calls | not the cause; a threshold for `sum` (0.89x) and `case-lambda` (R207) | R154, task 136, R207 |
| **A `throw` dearer after about 200,000** | escape by `throw`: `fibc` 8x slower | escapes returned: `fibc` 9.84x, `ctak` 2.44x; also the `Runtime` domain's throw cost | R217, R219, task 151 |
| **One type record per function, every caller** | same code slower in-process: `cpstak` 1.35, `puzzle` 1.13 | `vector-ref` inline per site: `cpstak` 1.02, `puzzle` 1.06 | R185, task 160 |
| **ARM64 context-slot reach** | `triangl` 1.10-1.12x after two variables declared | cells declared first: 1.11x, 1.08x; the cost not explained (R189) | R187-R189, tasks 168, 169 |

**§4.10, other engines, under "Chrome and V8 decide".** JavaScriptCore's 10,000-byte caller and
60,000-byte top-tier limits (R192, P1.5: a fix that slowed V8 to 0.934x was not taken), SpiderMonkey's `arguments` object in sloppy scripts (R184), and the stack each engine gives, now
measured at load (R190, task 170). The other engines' full runs predate the plan.

**Points to make:**
- **None of these is visible in the IR.** Each needed the engine's own traces.
- **Five depended on the process's history,** including the number of throws already made.
- **Some are already documented by V8,** some apparently not. Check before claiming novelty: the V8
  blog posts in [../bibliography.md](../bibliography.md) cover tiers, not these cliffs.
- **Do they generalize?** Any compiler emitting closures per instance, frames as object literals,
  slow paths in hot loops, exceptions for frequent control transfer, or helpers shared with unrelated
  callers will meet them.

### 5. Measurement errors, and what caught them (about 1.5 pages)

**Table 3.**

| error | what it did | caught by | source |
|---|---|---|---|
| overfitted microbenchmarks | 98.0% of calls on inlined primitives against 34.2% in real code; about 12x became 1.39x | a question: "how do we know these are the right benchmarks?" | R20 |
| an unsound configuration | every early tier figure measured with the unsound guard; the sound one compiled 0 of 41 programs | the canonical suite's first run | R28 |
| a copy of the repository | `fibc` about a fifth slower from the repository than from an identical scratch copy | an implausible result | R142 |
| different calibrated counts | the tier "2.55x slower than up front" on `compiler` was 4.96 against 4.95 ms at equal counts | equal-count reruns | R166, R155 |
| a profile with 66% overhead | suggested an optimization that measured 7% slower | an A/B test | R19 |
| a loop timed alone | V8 inlined it with a constant | the machine code | R165, R173 |
| kernels deciding policy | the tier's compile policy pointed the wrong way on kernels | the corpus and page sets | task 80 |
| instruments claiming more than they checked | "982 of 982", "40/40", "994 of 994" | tests that needed the thing | [../ai_assisted_process.md](../ai_assisted_process.md) §6 |
| the debugging protocol attached | continuations built ahead 3.3x slower in Chrome | Chrome with nothing attached | task 151 |
| builds loaded as sloppy scripts | engine and browser figures of sloppy code | a Firefox profile | R184 |
| a heap column read as allocation | 2,382 then 414 MB allocated while the column rose 1.0 to 10.9 MB | `--trace-gc` | R206 |
| a benchmark measuring its error path | `symbolic-rewriter` raised and caught an error every iteration | a profile | R208 |
| a baseline not the parent's | 24.2 ns against the parent's 15.1; calls 1.08-1.42x slower | the next stocktake, bisection | R212 |
| machine state | load, swap, a laptop sleeping through a run; two-state cells | `pmset` logs, load per program | [../method.md](../method.md) §12, [../results.md](../results.md) §7 |

**Reasoning.** This section is what readers will reuse. Keep it practical.

### 5b. First runs and warmed runs, kept apart (about 0.5 page)

**Model.** Barrett et al. (`barrett2017warmup`) keep process executions separate from in-process
iterations.

**Points to make:**
- **What a first run is dominated by.** Under the tier, compiling is 41 to 64% of a short program's
  first run (R167).
- **What the stocktake measures.** Calibrated, warmed medians.
- **What happens when they are confused.** At equal counts the tier and up front are the same once
  warm (R166), but the stocktake's unequal counts made them look 2.5 times apart. The ninth stocktake
  still reports `compiler` and `sjscompiler` at calibrated counts.
- **The rule:** report both, and never compare across counts.

### 6. Discussion (about 0.75 page)

**Points to make:**
- What generalizes to other compile-to-JavaScript languages, and what is specific to Scheme
  (continuations, the tower, frequent escapes).
- **A plan's estimates as hypotheses**, kept to what measurement showed: 28 beliefs contradicted, 15
  held, 6 partly or untested (method.md §14.4, but the list is not in the repository, so publish it or drop the count). Built gains below
  the estimates, and the plan's thesis contradicted for each of its three
  levers. The AI-process framing belongs to paper 2.
- **Engine-specificity.** Every diagnosis is V8's; part of compiled code's speed is V8's (§4.10).
  State it as the main threat.
- **The method's cost.** A stocktake takes about five hours. Raw data was not kept for three weeks.

### 7. Related work (about 0.5 page)

- Warm-up and benchmarking methodology on VMs (`barrett2017warmup`, `fleming1986lie`).
- V8's own descriptions of its tiers (`v8-2017-ignition-turbofan`, `swirski2021sparkplug`,
  `verwaest2023maglev`, `mercadier2025sea`) and the closure-count review (`v8-cl-2680313002`).
- Lazy basic block versioning (Chevalier-Boisvert and Feeley), as the standard answer to type tests
  that was not needed here.
- The techniques the gates closed, as sound techniques that did not pay here: contification
  (`fluet2001contification`), tail modulo cons (`bour2021tmc`, `allain2025tmc`), Maranget's trees
  (`maranget2008compiling`), Ashley and Dybvig's registers (`ashley1994efficient`), Chez's
  cross-library optimization (`chez-csug-cp0`), `case-lambda`'s ancestor (`dybvig1990variable`), and
  cp0's namesake (`waddell1997fast`).
- Compile-to-JavaScript systems' performance reports: js_of_ocaml, Stopify's evaluation, Thivierge
  and Feeley, Serrano and Findler (`serrano2025wasm`), Poirier et al. (`poirier2025falselead`).

### 7b. Threats to validity (Barrett et al.)

- One engine and one version for the diagnoses; other engines not run since the plan began.
- One machine, loaded at times; ARM64 only.
- Kernels, and modern programs written for the plan.
- Unsound ceilings measuring an upper bound only, and only of what they remove.
- Per-milestone figures are not stocktake figures.
- Two-state cells.
- Effects measured on the programs that showed them.

### 7c. Suggestions for the community (Barrett et al.)

1. **Measure an unsound ceiling before designing,** and check it leaves out nothing the sound version
   must keep.
2. **Compare two copies alike but for the change,** and a change against its parent commit.
3. **Equalize counts across configurations.**
4. **Check every program's answer, and profile a new benchmark once.**
5. **Count allocation from the collector's trace.**
6. **Run browser measurements with nothing attached to the page.**
7. **Keep the raw run records from the first day.**

### 8. Conclusion

The checklist, in five lines.

---

## Claims to avoid

- "V8 does X" as a general law. Say "in V8 as shipped in Node v24.11.1 / Chrome, on this code".
- Generalizing a ceiling beyond the programs it was measured on. Each table row should name its
  programs.
- Blending a `run_fast.js` milestone figure with a stocktake class figure.
- Claiming the throw step (R217) or the per-caller records (R185) are undocumented before searching.

## Before writing

1. **Re-measure each engine behaviour on a current Node,** and record the V8 version.
2. **Try the behaviours on SpiderMonkey and JavaScriptCore,** even as micro-reproductions, to
   separate V8 from JavaScript. The suite has run there; the reproductions have not.
3. **Write each behaviour as a minimal reproduction:** a 20-line JavaScript file each. Those make the
   paper.
4. **Check the V8 blog and source for prior descriptions** of each cliff.
5. **Decide on the 28/15/6 count:** publish the belief-by-belief list ([../sources/plan_beliefs.md](../sources/plan_beliefs.md)) with the paper's artifact, or drop it.

## Model papers and borrowed structure

- **Serrano and Findler, Wasm backends for managed languages (MPLR 2025):** the no-novelty disclaimer, the protocol as bullets, geometric mean with geometric standard deviation; one figure per ablation.
  It is also the newest Scheme-on-V8 comparison to cite.
- **Poirier, Rohou and Serrano, The False Lead of Optimizing Inline Caches (Programming 2025):** the negative result up front, research questions that separate "worked" from "paid", and a
  why-section.
- **Barrett et al., Virtual Machine Warmup Blows Hot and Cold (OOPSLA 2017):** first runs separate from warmed runs, *Threats to Validity*, and *Suggestions for the
  Community*.
- **Egorov's post (2018),** for the blog version.

Details: [README.md](README.md), *Model papers and posts*.
