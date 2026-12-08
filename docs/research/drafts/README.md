# Drafts

First drafts of the seven pieces outlined in [../outlines/](../outlines/README.md), written on
2026-11-07 for Mark to rewrite in his own voice. Each follows its outline and [STYLE.md](STYLE.md):

- no em or en dashes;
- none of the vocabulary and constructions readers associate with machine-written text;
- every number from the dossier, its source in a hidden `<!-- -->` comment;
- every gap a visible `[TODO: ...]`.

| draft | kind | words (prose, 2026-12-08) | lines with TODOs |
|---|---|---|---|
| [paper-1-continuations-and-the-debugger.md](paper-1-continuations-and-the-debugger.md) | systems paper, pandoc Markdown with `[@key]` citations | about 9,900 | 9 |
| [paper-2-building-it-with-an-ai-assistant.md](paper-2-building-it-with-an-ai-assistant.md) | experience report (ICFP framing) | about 9,700, long for ICFP's 12 pages | 29 |
| [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) | measurement and negative results | about 11,100 | 20 |
| [post-1-announcement.md](post-1-announcement.md) | announcement | about 2,000 | 15 |
| [post-2-how-call-cc-compiles.md](post-2-how-call-cc-compiles.md) | technical explainer | about 4,700 | 5 |
| [post-3-building-it-with-claude-code.md](post-3-building-it-with-claude-code.md) | personal process post | about 3,700 | 17 |
| [post-4-v8-cliffs.md](post-4-v8-cliffs.md) | V8 measurement post, now eight cliffs | about 5,400 | 18 |

## Checks run on 2026-11-07

- **Banned words:** `STYLE.md`'s check reports 0 for every draft.
- **Punctuation:** no prose paragraph carries more than one semicolon, outside lists and citation
  brackets; no exclamation marks in the papers, and one in post 3 (Mark's "Aargh!").
- **Links:** every relative link resolves.
- **Numbers:** each number's source comment was written beside it. While drafting, the agents caught
  three errors in the outlines, now fixed there too:
  - the headline range against Chez is 2.05 to 6.07 times, not 2.5 to 6.1 (now 2.05 to 6.04 after the
    2026-11-07 stocktake);
  - in R142 the repository ran `fibc` slower than its copy, not the copy slower than the repository;
  - the 4.5 s interpreted `map` time is for a million elements, not 100,000.

## Done since

- **2026-11-07: the figures moved to the fourth stocktake.** Every figure the drafts and outlines took
  from the stocktake of 2026-10-17 now comes from the stocktake of 2026-11-07
  ([../results.md](../results.md) §4), or is marked as history where the text is about history:
  2.05 to 6.04 times Chez outside bignums and continuations, 31.7 on continuations, 0.015 to 0.78 of
  Gambit's JavaScript backend's time. Paper 1's statistics paragraph now says what the intervals show,
  and the "link to the stocktake report" TODOs point at `benchmarks/results/stock-2026-11-07.md` and
  `.html`. The "lines with TODOs" column above is counted after this update.

- **2026-12-08: brought up to the optimizer arc and the ninth stocktake.** The dossier was brought
  to `224bf8b` first; the drafts then took their figures from it. Figures presented as current are the
  ninth stocktake's (2026-12-07, [../results.md](../results.md) §4), the fourth's kept as history
  (§3.4). Generated code was replaced with [../design.md](../design.md)'s regenerated excerpts, since
  call sites changed shape (P5.3). Paper 1 and post 2 gain continuations used only to escape, compiled
  as regions (P6.2), and the one-boolean call ending; paper 3 and post 4 (now *eight* cliffs) gain the
  arc's gate decisions, the throw-cost step, per-caller type records, ARM64 context slots, the other
  engines, and four new measurement errors; paper 2 and post 3 gain the optimizer plan as an outside
  plan run as hypotheses, with the belief-by-belief list in
  [../sources/plan_beliefs.md](../sources/plan_beliefs.md), and say nothing of who wrote it or made
  its first fifteen commits (questions 10 to 12 in [../notes_for_writing.md](../notes_for_writing.md)).
  Each outline was updated to match its draft. The word counts above exclude comments, code blocks and
  tables, so they read a little differently from the first counts. STYLE.md's check gives 0 for every
  draft and outline.

## What the drafts need before they are Mark's

**Decisions only Mark can make:**
- the affiliation;
- the cost in dollars, for post 3 and paper 2;
- whether to publish transcript excerpts;
- an AI-disclosure statement, including that these drafts were written with an AI's help;
- which near-failure to tell in post 3 (the draft uses the evaluator port);
- whether post 3's paragraph about not reading all the code is true for him.

**Work that is not writing:**
- merge `compiler-investigation` and release, so "try it" works;
- build the third, single-body prototype for paper 1;
- the DevTools screenshot. Current Chrome's support was checked: Chrome 157 reads the scopes in its
  Scope pane behind the `DevToolsSourceMapScopesInSourcesPanel` feature, off by default, so only the
  screenshot remains;
- the figures and diagrams, described in place;
- tag the findings for paper 2's central table (168 when first drafted; R192 to R223, the optimizer arc's, are sorted
  too, by whether the belief was in the optimizer plan's text);
- write the six minimal JavaScript reproductions for paper 3 and post 4;
- re-run SpiderMonkey, JavaScriptCore and the browsers: they were measured in November 2026, before
  the optimizer arc, and the drafts label those figures so.

**Citations.** The model papers and posts the drafts name are now in
[../references.bib](../references.bib): `barrett2017warmup`, `marr2016fastyet`, `serrano2025wasm`,
`poirier2025falselead`, `paraskevopoulou2026proofs`, `nikolov2025migrations`, `carlini2026ccompiler`,
`hashimoto2025ghostty`, `egorov2018rust`, `nystrom2015color`. The drafts' "[TODO: add ... to the
bibliography]" notes can be replaced with those keys.

**Open questions the drafts flag:**
- **Proper tail calls in Safari.** "Only Safari implements ES2015 proper tail calls" has no source in
  the dossier.
- **V8 version.** It was read on this machine (13.6.233.10-node.28 under Node v24.11.1) and needs
  confirming against the runs.
- **R7RS gap.** The second R7RS gap is worded two ways in the dossier.
- **The compiler as a benchmark.** Its ratio to Chez is given as 4.94 times per iteration compiled up
  front, 3.1 times past the first iteration.
