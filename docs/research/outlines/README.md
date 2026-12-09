# Outlines: papers and posts about the compiler

Draft outlines for Mark to write from. Each gives the thesis, the points to make section by section,
the reasoning behind each point, and the evidence for it, pointing into the rest of this dossier. The
prose is Mark's. Each outline is modelled on published pieces of the same kind (*Model papers and
posts*, below).

Drafted 2026-11-06 from the dossier as of commit `4f6d37d`; brought up to the dossier at `224bf8b`
on 2026-12-08, after the optimizer arc and the ninth stocktake. Venue details were read on 2026-11-06
from the calls for papers; check them again before submitting.

## The pieces

| # | piece | kind | thesis in brief | strongest evidence |
|---|---|---|---|---|
| P1 | [paper-1-continuations-and-the-debugger.md](paper-1-continuations-and-the-debugger.md) | systems paper | Native JavaScript frames, so the browser's debugger shows Scheme, *and* full multi-shot `call/cc`; faster overall than the explicit stack | the bake-off (R10 to R13); the stocktake against the other implementations; escape regions (P6.2) |
| P2 | [paper-2-building-it-with-an-ai-assistant.md](paper-2-building-it-with-an-ai-assistant.md) | experience report | A self-hosted compiler built with an AI assistant, made trustworthy by written disciplines and the human's questions; a plan written by one AI model and reviewed by another, run as hypotheses | 223 findings; the transcripts (first month); 433 commits; the plan's history; [../sources/plan_beliefs.md](../sources/plan_beliefs.md) |
| P3 | [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) | measurement and negative results | On V8, most classic optimizations weren't worth building; engine behaviours and measurement errors decided more | the ceilings, with the optimizer arc's gate decisions; the engine behaviours, each with its mechanism |
| B1 | [post-1-announcement.md](post-1-announcement.md) | announcement | Scheme in the browser, compiled, with `call/cc` and DevTools | the stocktake chart; a DevTools screenshot |
| B2 | [post-2-how-call-cc-compiles.md](post-2-how-call-cc-compiles.md) | technical explainer | How it works, and why the native stack beat the explicit stack | generated code; the bake-off |
| B3 | [post-3-building-it-with-claude-code.md](post-3-building-it-with-claude-code.md) | first-person process post | The most useful document was the list of what turned out false | the findings log; the division of labour |
| B4 | [post-4-v8-cliffs.md](post-4-v8-cliffs.md) | measurement post or series | Measure ceilings first; eight V8 cliffs | P3's material, with minimal reproductions |

**How they overlap.**
- **P1 and B2** share the design. B2 is the generous, credit-giving telling; P1 hedges novelty
  carefully.
- **P3 and B4** share the measurements.
- **P2 and B3** share the process. B3 is personal; P2 is the classified, counted version.
- **B1** points to all three.

**A suggested order.**
1. **B1, the announcement,** first. It is short, it needs the release anyway, and every later piece can
   link to it.
2. **B2, the explainer,** while the design is fresh. It drafts most of P1's §2 to §5.
3. **B3, the process post.**
4. **The papers, by deadline** (see *Venues*): P2 to FSE Industry (23 Jan 2027) or ICFP experience
   reports (25 Feb 2027); P1 to ELS (around March) or the Scheme Workshop (around June); P3 to MPLR
   (11 Jun 2027, to be confirmed) or VMIL (around August).

**Shared preconditions.** Several outlines need the same work first:

1. **Merge and release.** Merge `compiler-investigation` to `main`, release, and update the live REPL.
   Needed by B1 and B2.
2. **Re-run the stocktake and the bake-off** on a quiet machine, with variance. Needed by P1, P3, B1 and
   B2.
3. **Take the DevTools screenshot.** The scopes support was checked and brought up to date on
   2026-11-07 (task 144): Chrome 157's Scope pane shows Scheme's variables with the browser feature
   `DevToolsSourceMapScopesInSourcesPanel` on. Needed by P1, B1 and B2
   ([../bibliography.md](../bibliography.md), correction 12).
4. **Re-run the other engines** (SpiderMonkey, JavaScriptCore, the browsers): measured in November
   2026, before the optimizer arc; P3's reproductions on them are still untried. Put off on
   2026-12-08: the pieces use the November figures, labelled as before the arc.
5. **Decide whether transcript excerpts may be published.** Needed by P2 and B3
   ([../notes_for_writing.md](../notes_for_writing.md), question 5).
6. **Tag the findings by kind and by how each was found** (223 now; R192 to R223 are sorted by origin). P2's central table; a day's work.

## Venues

Read on 2026-11-06. "Unconfirmed" means the call wasn't yet posted, and the date given is a guess from
the last edition.

| venue | categories and limits | what it judges | next deadline | fits |
|---|---|---|---|---|
| **Scheme and Functional Programming Workshop** | full papers and experience reports 6-12 pp; position 2-4 pp; acmart sigplan, light double-blind | "elegance of the paper and the relevance of its topic to the interests of Schemers" | 2026's was 22 May (extended to 5 June); 2027 likely beside ICFP 2027, unconfirmed | **P1** (its natural home; Thivierge and Feeley appeared there) |
| **European Lisp Symposium** | papers ≤ 8 pp; experience reports ≤ 6 pp; demos ≤ 4 pp; ACM SIGS | category descriptions only | 2026's was 15 March; 2027 likely March, unconfirmed | **P1**, short; or P2 as a Lisp experience report |
| **MPLR** | research ≤ 12 pp; work in progress ≤ 6; industry and tool ≤ 6 (12 if justified); double-blind | research: "relevance, novelty, technical rigor, and contribution" | 11 June 2027 (to be confirmed), at SPLASH | **P3**; or P1 |
| **VMIL** | research and experience 6-10 pp; work in progress ≤ 6; no negative-results category | "novelty, clarity, timeliness, relevance, and potential to stimulate discussion" | 2026's was 14 Aug; 2027 unconfirmed | **P3** |
| **ICFP experience reports** | ≤ 12 pp, acmsmall; the title must end "(Experience Report)" | whether it "illuminates some aspect of the use of functional programming"; anecdote acceptable; before-and-after comparisons effective; **group evidence weighs more than one person's** | 25 Feb 2027 | **P2**, framed around Scheme and FP, not AI alone. Paraskevopoulou's 2026 report on Claude Code proofs is a precedent |
| **FSE 2027 Industry** | short 5+1 pp (suited to experience reports); long 10+2 pp | significance, soundness, lessons learned, generality | 23 Jan 2027 | **P2**, short |
| **Onward! Essays** | ≤ 14 pp, single-blind; may be "a story about the circumstances of its creation" | potential impact of the ideas, quality of presentation | 2026's was 15 May; 2027 unconfirmed | **P2** as an essay on writing down what turned out false |
| **DLS** | no edition since 2023 | — | — | none; ignore it in favour of MPLR |

## Model papers and posts

What each outline borrows, and from what. Each source was read in full on 2026-11-06.

**Papers:**

| model | why it is a model | borrowed by |
|---|---|---|
| Thivierge and Feeley, Scheme Workshop 2012 | carries one example (`foreach`) through Scheme, VM code and JavaScript. "We are interested here in comparing the approaches, not the compilers" | P1: one procedure carried through every stage; the bake-off framed as approaches. *Not* its missing repetitions and variance |
| Baxter et al., Stopify, PLDI 2018 | numbered claims in the introduction, each pointing at its section; a worked example early; CDFs with 95% CIs; related work by topic | P1: the contributions list and related work by mechanism; also the closest prior system to compare against |
| Flatt et al., Rebuilding Racket on Chez Scheme (Experience Report), ICFP 2019 | the thesis in the abstract's first sentence; one classifying table as the spine (55% of the paper); "our evidence ... is anecdotal", backed by hard counts | P2: the 168 beliefs classified in one table, and candour backed by counts |
| Yoo and Krishnamurthi, Whalesong, DLS 2013 | names its slowness and the fix: direct JavaScript calls when no capture is possible | P1's related work, as B's direction. *Not* its thin evaluation |
| Barrett et al., Virtual Machine Warmup Blows Hot and Cold, OOPSLA 2017 | separate process runs from in-process iterations; confidence intervals; *Threats to Validity*; *Suggestions for the Community* | P3: method, threats, and suggestions |
| Marr, Daloze and Mössenböck, Are We Fast Yet?, DLS 2016 | explicit rules that make programs comparable across languages; a *Generalizability* section | P1 §6: the comparison's rules and generalizability |
| Serrano and Findler, Wasm backends for managed languages, MPLR 2025 | a boxed "this study contains no novelty"; the protocol as bullets; geometric mean with geometric standard deviation; one figure per ablation | P3: the disclaimer and the layout. Also the newest Scheme-on-V8 comparison to cite |
| Poirier, Rohou and Serrano, The False Lead of Optimizing Inline Caches, Programming 2025 | a negative result stated up front "to prevent other researchers from entering the same dead-end"; research questions separating "the mechanism worked" from "it paid"; a why-section | P3: the research questions and why-sections per ceiling |
| Paraskevopoulou, Machine-Generated, Machine-Checked Proofs for a Verified Compiler (Experience Report), 2026 (PACMPL; likely ICFP 2026) | Claude Code used on compiler work; a phase-by-phase experience section; what the LLM did well and its limitations; a comparison with human-written work; transcripts kept | P2: the experience section's shape and the artifact |
| Nikolov et al., AI for internal code migrations at Google, ICSE SEIP 2025 | "not a research study" disclaimer; case studies; seven lettered takeaways | P2, if it goes to an SE venue |

**Posts:**

| model | why it is a model | borrowed by |
|---|---|---|
| Matthew Flatt, Racket-on-Chez status posts (2018-2020) | the verdict, then the caveat at once; ratio charts against Chez with the reference as a bar; a note on how each section's figures were measured | B1 |
| Spritely, Hoot release posts (2023, 2026) | a one-line definition; scannable feature and limitation lists; minimum versions; separate calls to action | B1 |
| Andy Wingo, "wastrel milestone" (2026) | "try it" near the top; caveats on representations and heap size | B1 |
| Andy Wingo, "cps in hoot" (2024) and "a world to win" (2023) | the design space with named prior art, before the design; one small function carried through; numbered steps; "was it worth it?" | B2 |
| V8, "Land ahoy: leaving the Sea of Nodes" (2025) | side-by-side diagrams of one program under both designs; respect for the design not chosen | B2's bake-off; B4's tone |
| Bob Nystrom, "What Color is Your Function?" (2015) | the general-audience framing of why JavaScript can't suspend its stack | B2's bridge for non-Schemers |
| Nicholas Carlini, "Building a C compiler with a team of parallel Claudes" (Anthropic, 2026) | the scale and result at once; lessons as what verification needed; explicit limitations; cost | B3 |
| Mitchell Hashimoto, "Vibing a Non-Trivial Ghostty Feature" (2025) | a chronology of turning points; every session linked; what the human did and what the agent did | B3 |
| Emil Stenström, "How I wrote JustHTML using coding agents" (2025) | a near-abandonment turn; "the problem needs an oracle" | B3 |
| Vyacheslav Egorov, "Maybe you don't need Rust and WASM to speed up your JS" (2018) | the V8 version and flags pinned; one effect per section, each with its cause, a diff and the number; lessons split between users and engine authors | B4 |

## Cautions that apply to every piece

- **Novelty.** Claim the combination, never a single element ([../novelty.md](../novelty.md)). Credit
  Loitsch for the sentinel and the twin, Pettyjohn et al. for the debugger argument, and Stopify as
  the closest system.
- **Citations.** Take them from [../bibliography.md](../bibliography.md), not from the older
  documents or from memory.
- **Numbers.** Take them from [../results.md](../results.md), with the conditions each was measured
  under. Never blend workload classes into one figure.
- **DevTools.** Say what is verified (frames, names, source positions, stepping) separately from what
  is experimental (Scheme variables via scopes).
