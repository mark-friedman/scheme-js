# Paper 3 — What V8 rewards: ceilings, cliffs and negative results

**Type.** Measurement and negative-results paper, workshop length.

**Working titles.**
- *What V8 Rewards: Ceilings, Cliffs and Negative Results from Compiling Scheme to JavaScript*
- *Measure the Ceiling First: Optimizations a Scheme-to-JavaScript Compiler Did Not Need*
- *Thirty Ceilings: What Mattered and What Didn't When Compiling a Dynamic Language to V8*

**Thesis, in one sentence.** For a dynamic-language compiler targeting a modern JavaScript engine, most
classic compiler optimizations proved not worth building once their unsound upper bounds were
measured. The large effects came from the engine's own behaviours and from measurement hygiene.

**Audience.** Implementers of compile-to-JavaScript languages; VM researchers.

**Venue and format.** Details are in [README.md](README.md), *Venues*.
- **MPLR:** research, 12 pages; or work in progress or industry, 6 pages. Deadline 11 June 2027, to be
  confirmed.
- **VMIL:** research or experience, 6-10 pages. It has no negative-results category, so frame the paper
  as an experience paper with measurements.

The blog version is [post-4-v8-cliffs.md](post-4-v8-cliffs.md).

**Opening device** (Serrano and Findler, MPLR 2025). A boxed note under the abstract: *This paper
reports measurements and negative results; its techniques are not new. Its purpose is to save
compile-to-JavaScript implementers from building what will not pay.* Poirier, Rohou and Serrano state
the same purpose for their negative result: "to prevent other researchers from entering the same
dead-end".

**Why it is publishable.** Negative results are rarely written down, and these are quantified,
reproducible, and paired with the mechanism that explains each one. The project's method makes them
checkable:

- each was a belief recorded before it was measured;
- each measurement is an unsound ceiling;
- each result is in an append-only findings log.

---

## The argument in four points

1. **Classic optimizations had low ceilings on V8.** Each was measured unsound, as an upper bound,
   before any design:
   - direct calls to known procedures, 1.00–1.03 times;
   - a closure as one function, 1.08;
   - an inliner of our own, about 2%;
   - type and range inference, unnecessary;
   - lazy basic block versioning, not worth its machinery.
2. **What mattered were engine behaviours** that no amount of IR work would have found: OSR exits,
   TurboFan's inlining budget, function context specialization, allocation-site pretenuring,
   dictionary-mode properties, slow paths in loops. Each was worth 1.2–7 times on the code it touched.
3. **The measurements themselves were the biggest source of error:**
   - overfitted microbenchmarks;
   - an unsound configuration behind every early speedup;
   - a repository copy running code a fifth faster;
   - calibrated counts that differed between configurations;
   - machine load.
4. **A method that worked:** write the belief down, measure an unsound ceiling, then a profile, then
   two copies side by side. Keep the falsified beliefs.

---

## Section by section

### 1. Introduction (about 1 page)

**Points to make:**
- **The setting.** A self-hosted R7RS compiler to JavaScript, in production use in its own
  implementation, built over a month with every design decision measured. Cite paper 1 or the system
  description for the design.
- **The claim.** On V8, the optimizations a compiler textbook ranks highest were mostly not worth
  building. The engine's own behaviours, and errors in measuring, decided more.
- **Contributions:**
  1. about 30 ceilings, with numbers;
  2. six engine behaviours that changed code generation, each with its mechanism and its size;
  3. a catalogue of measurement errors and how each was caught;
  4. the method, as a checklist.

**Evidence:** [../results.md](../results.md) §6 (the ceilings table); [../method.md](../method.md) §4.

### 2. The system and the method (about 1 page)

**Points to make:**
- **The system in one paragraph:** native-stack calls, a resumable twin per procedure, a tier above an
  interpreter, closed and open units. Point to paper 1.
- **How each idea was tested:**
  - an unsound switch that leaves out what the idea would remove, so the gain cannot be exceeded;
  - built ahead of time, to remove the tier's compile time;
  - two copies of the repository alike but for the change (R142);
  - counts equal across configurations (R166).
- **The instruments:**
  - the canonical suite by workload class;
  - `run_codegen.js` per construct, in both tiers;
  - `run_tier.js` over the test files, the corpus and page-shaped programs.
- **The findings log:** 168 entries, each stating the belief before the measurement.

**Evidence:** [../method.md](../method.md) §3–§6; [../results.md](../results.md) §1.

### 3. Ceilings that said "don't build it" (about 1.5 pages)

**Table 1.** Idea / what the unsound ceiling left out / measured gain / decision / finding. From
[../considered_and_rejected.md](../considered_and_rejected.md) §2 and §9.3, and
[../results.md](../results.md) §6:

| idea | ceiling | decision | source |
|---|---|---|---|
| direct calls to known globals, closed world | 1.00x | not built | R68, R153 |
| direct calls to known local procedures | 1.01-1.06x, geometric mean 1.03 | not built | task 138 |
| a closure as one function (no JavaScript-facing wrapper) | lists 1.08x | open as a sound version (142) | task 139 |
| letting TurboFan inline our procedures | `nboyer` +1.5%, `deriv` -3%, `earley` -12% | not pursued | R154 |
| an inliner of the compiler's own | about 2% each in stack room and capture checks | demoted | R153 |
| no stack-room check; no capture check after calls | 1.02x each | demoted to code-size work | R153 |
| type and range inference for small integers | unnecessary: a 32-bit test gave 1.28x where removing every test gave 1.09x more | not built | R162 |
| lazy basic block versioning | V8 already specializes typable tests | not recommended | assessment §C |
| dropping the reader's span from every pair | `earley` +5%, `sboyer` -3% | not done | task 53 |
| lexical addressing in the interpreter | at most about 1.17x | not done | R4 |
| hash tables for the lowering's environments | lists average 1.85 and 6.8 entries | not done | task 17 |
| inline vector checks | slower than the primitive | reverted | R72 |
| **the one ceiling that paid: primitive guards in a closed world** | 1.16x of a 1.31x total | built | R153 |

**Points to make:**
- **What the closed world bought.** It looked as if it would pay on calls, and it paid only on guards
  (R153). The call path's costs are spread too thinly for any one removal to matter: "what a local
  maximum looks like" ([../results.md](../results.md) §4.6).
- **A ceiling is not a forecast.** The evaluator in Scheme's ceiling, 1.27–1.31 times, did not predict
  its first versions at 2–8 times (R148). Report this; it is the method's own limit.

**Reasoning.** Lead with the table. The paper's value is the breadth of measured negatives.

**Research questions** (Poirier, Rohou and Serrano's device). For the four or five ceilings worth a
paragraph, ask two questions:
- **RQa:** did the mechanism do what it should? For example, were the calls direct, the checks gone?
- **RQb:** did it pay?

Then explain why not. For direct calls: V8's inline caches already predicted the callee, so removing
the lookup removed nothing the machine was doing. Separating "worked" from "paid" is what makes a
negative result convincing.

### 4. Engine behaviours that decided code generation (about 2 pages)

One subsection each: the symptom, the diagnosis tool (`--trace-deopt`, `--trace-turbo-inlining`,
heap profiles), the mechanism, the fix, and the size of the effect.

| behaviour | symptom | effect of the fix | source |
|---|---|---|---|
| **OSR exit inlined at a never-taken branch** | a raw-double loop slower than the boxed loop it replaced; a call or box in a never-taken branch slowed the loop about 7x | loops exit by `break` and box afterwards | R120 |
| **Function context specialization only with one closure** | library procedures slower in-process than built; each made three times, in three registries | diagnosed; a remedy is open (task 137) | R163; V8 code review 2680313002 |
| **Allocation-site pretenuring** | saved frames from object literals pretenured into the old generation; `ctak`, `fibc`, `puzzle` 1.3-1.5x their built time | per-shape constructors: `ctak` 1.63x under the tier | R164, task 135 |
| **Dictionary-mode properties** | a frozen null-prototype namespace, and `name` set after creation, kept property reads slow | through the page bundle `nboyer` 1.92x, `browse` 1.77x (R141); with `name` set later, `fib(30)` under the tier had slowed from 34 to 50 ms (R110) | R141, R110 |
| **Slow paths inside a loop** | `sum`'s loop 1.05 ns a step against plain JavaScript's 0.57 | 0.51 ns with the slow paths moved out of the loop | R165, task 136 |
| **TurboFan's 460-byte inlining limit** | the obvious explanation for slow calls | not the cause: raising it changed little | R154 |

**Points to make:**
- **None of these is visible in the IR.** Each needed the engine's own traces.
- **Some are already documented by V8,** some apparently not. Check before claiming novelty: the V8
  blog posts in [../bibliography.md](../bibliography.md) cover tiers, not these cliffs.
- **Do they generalize?** Any compiler emitting closures per instance, frames as object literals, or
  slow paths in hot loops will meet them.

### 5. Measurement errors, and what caught them (about 1.5 pages)

**Table 3.**

| error | what it did | caught by | source |
|---|---|---|---|
| overfitted microbenchmarks | 98.0% of calls on inlined primitives against 34.2% in real code; about 12x became 1.39x | a question: "how do we know these are the right benchmarks?" | R20 |
| an unsound configuration | every early tier figure measured with the unsound guard; the sound one compiled 0 of 41 programs | the canonical suite's first run | R28 |
| a copy of the repository | `fibc` about a fifth slower from the repository than from an identical scratch copy, with no change touching it | an implausible result | R142 |
| different calibrated counts | the tier "2.55x slower than up front" on `compiler` was 4.96 against 4.95 ms at equal counts | equal-count reruns | R166, R155 |
| a profile with 66% overhead | suggested an optimization that measured 7% slower | an A/B test | R19 |
| kernels deciding policy | the tier's compile policy pointed the wrong way on kernels | the corpus and page sets | task 80 |
| instruments claiming more than they checked | "982 of 982", "40/40", "994 of 994" | tests that needed the thing | [../ai_assisted_process.md](../ai_assisted_process.md) §6 |
| machine state | load, swap, a laptop sleeping through a run | `pmset` logs, load per program | [../method.md](../method.md) §12 |

**Reasoning.** This section is what readers will reuse. Keep it practical.

### 5b. First runs and warmed runs, kept apart (about 0.5 page)

**Model.** Barrett et al. keep process executions separate from in-process iterations.

**Points to make:**
- **What a first run is dominated by.** Under the tier, compiling is 41–64% of a short program's first
  run (R167).
- **What the stocktake measures.** Calibrated, warmed medians.
- **What happens when they are confused.** At equal counts the tier and up front are the same once
  warm (R166), but the stocktake's unequal counts made them look 2.5 times apart.
- **The rule:** report both, and never compare across counts.

### 6. Discussion (about 0.5 page)

**Points to make:**
- What generalizes to other compile-to-JavaScript languages, and what is specific to Scheme
  (continuations, the tower).
- **Engine-specificity.** Every number is V8's. SpiderMonkey and JavaScriptCore may differ, so state
  it as the main threat.
- **The method's cost.** A stocktake takes five hours. Raw data was not kept for three weeks.

### 7. Related work (about 0.5 page)

- Warm-up and benchmarking methodology on VMs (see the model papers in [README.md](README.md)).
- V8's own descriptions of its tiers (`v8-2017-ignition-turbofan`, `verwaest2023maglev`,
  `mercadier2025sea`).
- Lazy basic block versioning (Chevalier-Boisvert and Feeley), as the standard answer to type tests
  that was not needed here.
- Compile-to-JavaScript systems' performance reports: js_of_ocaml, Stopify's evaluation, Thivierge
  and Feeley.

### 7b. Threats to validity (Barrett et al.)

- One engine and one version.
- One machine, loaded at times.
- Kernels.
- Unsound ceilings measuring an upper bound only.
- Effects measured on the programs that showed them.

### 7c. Suggestions for the community (Barrett et al.)

1. **Measure an unsound ceiling before designing.**
2. **Compare two copies alike but for the change,** never a copy against the working tree.
3. **Equalize counts across configurations.**
4. **Check every program's answer before keeping its time.**
5. **Keep the raw run records from the first day.**

### 8. Conclusion

The checklist, in five lines.

---

## Claims to avoid

- "V8 does X" as a general law. Say "in V8 as shipped in Node v24.11.1 / Chrome 146, on this code".
- Generalizing a ceiling beyond the programs it was measured on. Each table row should name its
  programs.

## Before writing

1. **Re-measure each engine behaviour on a current Node,** and record the V8 version.
2. **Try the six behaviours on SpiderMonkey and JavaScriptCore,** even as micro-reproductions, to
   separate V8 from JavaScript.
3. **Write each behaviour as a minimal reproduction:** a 20-line JavaScript file each. Those make the
   paper.
4. **Check the V8 blog and source for prior descriptions** of each cliff.

## Model papers and borrowed structure

- **Serrano and Findler, Wasm backends for managed languages (MPLR 2025):** the no-novelty disclaimer;
  the protocol as bullets; geometric mean with geometric standard deviation; one figure per ablation.
  It is also the newest Scheme-on-V8 comparison to cite.
- **Poirier, Rohou and Serrano, The False Lead of Optimizing Inline Caches (Programming 2025):** the
  negative result up front; research questions that separate "worked" from "paid"; a why-section.
- **Barrett et al., Virtual Machine Warmup Blows Hot and Cold (OOPSLA 2017):** first runs separate from
  warmed runs; *Threats to Validity*; *Suggestions for the Community*.
- **Egorov's post (2018),** for the blog version.

Details: [README.md](README.md), *Model papers and posts*.
