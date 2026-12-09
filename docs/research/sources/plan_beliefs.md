# The optimizer plan's beliefs, judged by measurement

The list behind the counts in [../method.md](../method.md) §14.4 (28 contradicted, 15 held, 6 partly
held or not tested), and quoted in the drafts. It reads
[../../new_compiler_optimizer_plan.md](../../new_compiler_optimizer_plan.md) as a set of beliefs, one
item per distinct belief stated in its text (§1 to §4, and the §6 gates as first committed or as
edited), each judged by what the record measured. "Contradicted" requires a measurement in the record;
the finding is given where one exists ([../../compiler_findings.md](../../compiler_findings.md)).
Compiled on 2026-12-08 from the plan, findings R192 to R223, `compiler_plan_completed.md` and
`CHANGES.md`, at `224bf8b`. The plan was written by Gemini Carbon in Google Antigravity and revised
on Claude Fable 5.2's review, by Mark's account the same day
([../notes_for_writing.md](../notes_for_writing.md), questions 10 to 12;
[../ai_assisted_process.md](../ai_assisted_process.md) §9), so this is a list of an AI-written design's
beliefs, as committed after that review.

**References.** `PLAN:n` is line *n* of the plan at `224bf8b` (its corrections of 2026-12-08 changed no
line count), `PLAN0:n` line *n* as first committed (`19cae2e`), `CH:n` line *n* of `CHANGES.md`, `CP:n`
line *n* of `compiler_plan.md`. A section sign alone (§F3) is the plan's section.

**How the 28 divide.** Items 1 to 23 and 25 are answered by numbered findings, some findings answering
more than one item; items 24 and 26 to 28 by figures recorded only in the plan's checklist. Item 25, the
plan's opening thesis, rests on several findings. One judgement in the list is a reading, not a count:
item 12 of the held list held at the low end of its range, through mechanisms other than the plan's.

## 1. Contradicted (plan belief → what was measured)
1. §2.1 `parsing`: "42 un-contified lexer state closures" a root cause → states made once per file; merged ceiling level (R216).
2. §2.1/§F3 `cpstak`: "2 heap allocations per trampoline bounce" → 22 bounces/iteration among 63,609 calls (R220).
3. §2.1/§2.2.3 call sites: "7-statement call-site bloat preventing V8 inlining" → cost was the tests, not bytecode; loop out of line 1.004x (R215).
4. §2.1/§D1: `[fn]` boxing of local procedures costs `nboyer`/`sboyer`/`earley` → 1.01-1.06x, `earley` unchanged (R205).
5. §2.2.4 / §E3: callees have bounded depth so `can-unwind?`/`can-return-tailcall?` strip tests → a tail call without room returns `TailCall`; analysis would hold only for self-looping procedures (R215).
6. §E3: call-site bytecode ~80% smaller → TurboFan inlining → not the lever (R215); built alternative 1.074x.
7. §2.3.1/§C2: callbacks' two arrays matter on `event-loop` → `event-loop` barely calls such procedures; 1.02x (R194).
8. §2.3.1 `define-class` cost = dynamic wrappers / WeakMap checks → compiled methods ran through the interpreter (R193, R195).
9. §2.3.3/§D3: `case-lambda` slow because of variadic list dispatch → 0.8 ns dispatch; V8 inlining limit (R207).
10. §2.3.3/§D5: O(N^2) `syntactic-env` chains → constant factor 1.10x; `syntax-rules` the larger part (R211).
11. §D5: liveness `BigInt`s >53 locals a cost → 11 ms of 2.7 s (R210).
12. §C3.1: closed-world records would remove R158's 60% of `gcbench` → premise gone; inline constructor slowest (1.69 vs 1.21 s) (R200).
13. §C4: native JS `async` as fast path → `guard` is ~700 of 870 ns, needed either way (R202).
14. §C5: SRFI 125 cost in rest lists and eq/symbol/string tables → already fixed arity and native; cost in other equalities (R201).
15. §D4: Maranget decision trees for `match` → no faster than closure-free chain (R209).
16. §E2: cross-library ≤15-node inlining is what `modular-adt` needs → hand ceiling 1.00x (R214); budget 15 > best 8.
17. §F1: contification gains on `parsing` and `symbolic-rewriter` → level / nothing to merge (R216).
18. §F2 (PLAN0): native `try`/`catch` escape, "zero frame reification" cheap → 8x slower on `fibc` (R217).
19. §F2 (rewritten, at a4ed34c): interpreter keeps winds/handlers as frames → Scheme lists since P1.4 (R218).
20. §F3: lazy-clone TRMC keeps task 176 at zero fast-path cost → clone at resume fails task 176 test (R220).
21. §F3: TRMC gains on `nboyer`, `compiler` → 1.016x; absent from profile (R220).
22. §F4: `ray`'s cost = boxes → boxes 3.0x of 4.9x; rest repeated reads (R221).
23. P1.5 title/hypothesis: JSC regression from float checks (tasks 160-166) → task 149's inline nested loops (R192).
24. PLAN0 P1.3 gate: "~3x speedup in run_codegen.js" → 1.29x / 1.02x / 0.97x (no R-number).
25. §1 thesis: the 4x-37.5x gaps are "structural artifacts of compiling one procedure at a time without whole-unit simplification, contification, or effect analysis" → each of those three measured as not the lever (R214/R153, R216, R215); the gaps that closed did so by other means (escape regions, raw doubles, library rewrites, small-procedure copies, one-boolean call ending).
26. PLAN0 §C3.2 `$self` parameter worth building → within 5 ns of what is left (PLAN:391; no R-number).
27. PLAN0 §D2 `R.MV` registers needed → 12.4 vs 3.2 ns, not worth the callers' cost (PLAN:396; no R-number).
28. PLAN0 §G2 closure-threaded interpreter needed → trampoline dispatch is what remains and closures would keep it (PLAN:414; no R-number).

## 2. Held (in direction; magnitudes from the record)
1. §A1 `'()` global trap (~6 ns/read) → 12.5 -> 2.5 ns (P1.1), 1.6 ns after 179.
2. §A2 WeakMap tax on integer record reads → 18.3 -> 6.9 ns.
3. §A3 delay-force O(N) retention → 100k chains in O(1) (tests); but see 183 (pipeline still unbounded).
4. §A4 tier declines of control forms → 0 declines; `event-loop` 3.17x.
5. §B1 missing inlines (/, -, min/max, list) → micro 3.7-49x; `destruc` 1.724x etc.
6. §B2 tower/bitwise slow paths → 2.2-4.2x micro.
7. §B3.1 `read1` unbuffered reads → `read1` 2.232x.
8. §2.3.1/§C1 one megamorphic interop site → property read 8.9x; `dom-scene` 1.39x.
9. §2.3.3/§D2 `let-values` allocations → `values-pipeline` 13.5x, allocation /15.
10. §D4 quasiquote constant tails / literal comparisons → 4.2x / 7.4-19x micro.
11. §E1 gate (≥10% on deriv/sjscompiler/peval/modular-adt) → geomean 1.21x.
12. §2.2 deriv compounding "~1.75-2.0x" → `deriv` 1.46x (P5.1 alone); 1.6-1.75 over 179+P5.1-P5.3 by the ninth stocktake (CH:21195) — held at the low end, through different mechanisms (call-protocol strip not built).
13. §2.1 `ctak`/`fibc`: full capture for upward escapes is the cost → `fibc` 9.84x, `ctak` 2.44x (P6.2).
14. §F4 gate ceilings (ray 4.9x, mbrotZ 8.7x, fft 4.3x) → 4.43x, 5.7x, 3.45x.
15. §2.1 float class "compiler-recoverable" → floats 2.25-2.30x; built ahead now 0.49-0.66 of native compilers.

## 3. Partly / not tested
- §B3.4/§2.1: `case` `if` chains as a cause in `parsing` → 1.048x only (partly).
- §2.3.2 "80x-300x" tier cliff → never measured as such.
- §3 "10-20x faster runs" → quick 4.08 s; baseline comparison not recorded.
- §F4 `Float64Array` to protect `PACKED_DOUBLE_ELEMENTS` → not built; the gains came without it (not tested).
- §G1 bundle/startup gate (43-60% / 50-70%) → not built; task 41's 2026-11-27 figures (5,117 vs 7,854 KB; 40 vs 60 ms import).
- §E2 batched `new Function` → bounded at ~6% of tier time by reasoning, not built.

## 4. Counts
- Contradicted: **28**: 24 answered by numbered findings (items 1 to 23, and 25, which rests on R153, R214, R215 and R216), 4 by checklist figures alone (items 24, 26, 27, 28). The findings involved: R192, R193 with R195, R194, R200, R201, R202, R205, R207, R209, R210, R211, R214, R215, R216, R217, R218, R220, R221.
- Held: **15**. Partly/not tested: **6**.
- Language-cost estimates (not speed): PLAN0 P1.1 "2 lines JS" → 0 JS (then 0 again in 179); P1.2 "~6 lines" → +12/-6; P3.4 "0 lines JS" → +92/-6;
  P4.2 "~15 lines JS" → +50/-1 runtime.js + 29 math.js; P5.3 "0 lines JS" (PLAN0) → +74/-27; P6.2/P6.4 "0 lines JS" (PLAN0 P6.4) → +461/-36 and +138/-4;
  P7.2 "~150 lines" → +752/-52.

