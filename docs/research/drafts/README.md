# Drafts

First drafts of the seven pieces outlined in [../outlines/](../outlines/README.md), written on
2026-11-07 for Mark to rewrite in his own voice. Each follows its outline and [STYLE.md](STYLE.md):

- no em or en dashes;
- none of the vocabulary and constructions readers associate with machine-written text;
- every number from the dossier, its source in a hidden `<!-- -->` comment;
- every gap a visible `[TODO: ...]`.

| draft | kind | words (prose, 2026-12-08) | lines with TODOs |
|---|---|---|---|
| [paper-1-continuations-and-the-debugger.md](paper-1-continuations-and-the-debugger.md) | systems paper, pandoc Markdown with `[@key]` citations | about 9,900 | 8 |
| [paper-2-building-it-with-an-ai-assistant.md](paper-2-building-it-with-an-ai-assistant.md) | experience report (ICFP framing) | about 9,700, long for ICFP's 12 pages | 26 |
| [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) | measurement and negative results | about 11,100 | 19 |
| [post-1-announcement.md](post-1-announcement.md) | announcement | about 2,000 | 15 |
| [post-2-how-call-cc-compiles.md](post-2-how-call-cc-compiles.md) | technical explainer | about 4,700 | 4 |
| [post-3-building-it-with-claude-code.md](post-3-building-it-with-claude-code.md) | personal process post | about 3,700 | 15 |
| [post-4-v8-cliffs.md](post-4-v8-cliffs.md) | V8 measurement post, now eight cliffs | about 5,400 | 17 |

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
  [../sources/plan_beliefs.md](../sources/plan_beliefs.md), and said nothing of who wrote it or made
  its first fifteen commits until Mark answered questions 10 to 12 in
  [../notes_for_writing.md](../notes_for_writing.md) (next entry). Each outline was updated to match its draft. The word counts above exclude comments, code blocks and
  tables, so they read a little differently from the first counts. STYLE.md's check gives 0 for every
  draft and outline.

- **2026-12-08, later: who wrote the optimizer plan.** Mark answered questions 10 to 12. The drafts
  first said Google's Antigravity, running "the Fable model", wrote the plan, revised on Claude Code's
  comments. Mark corrected that the same day (next entry), and no draft or outline says it now.
  Antigravity made the first fifteen commits of the run (`19cae2e` to `576f5f8`, the plan through
  P2.4), and Claude Code the 42 from P3.1 on. The plan and its outcomes may be described in a paper,
  because judging AI-generated plans and designs is useful.

- **2026-12-08, corrected: Gemini Carbon wrote it, Claude Fable 5.2 reviewed it.** Mark's correction:
  Google's Gemini Carbon wrote the plan in Antigravity, and Claude Fable 5.2 commented on it before
  the first commit. The review is in the record, Claude Code session `d1fc3204` (2026-12-02T21:50Z to
  2026-12-03T00:53Z): Fable 5.2 called Gemini's 517-line draft "a good inventory and a poor plan" and
  proposed the ceiling rule the committed plan adopts. Mark also gave his reasons: he suspected Claude
  Code might be too conservative in the optimizations it tried and wanted to try the new Gemini, and
  he went back to Claude Code at P3.1 when Antigravity's quota ran out. Paper 2's Section 6 (now "An
  AI-written plan, run as hypotheses", with the review, its predictions and how they fared) and post
  3 say this, the two "why" TODOs are gone, and paper 2 notes that both outside reviews, Fable 5.1's
  in September and Fable 5.2's, were useful. The outlines match. The drafts name no model for
  Antigravity's fifteen commits, since Mark named none.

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
  the optimizer arc, and the drafts label those figures so. Put off by Mark on 2026-12-08; until
  then the November figures stand, labelled.

**Citations.** The model papers and posts the drafts name are now in
[../references.bib](../references.bib): `barrett2017warmup`, `marr2016fastyet`, `serrano2025wasm`,
`poirier2025falselead`, `paraskevopoulou2026proofs`, `nikolov2025migrations`, `carlini2026ccompiler`,
`hashimoto2025ghostty`, `egorov2018rust`, `nystrom2015color`. The drafts' "[TODO: add ... to the
bibliography]" notes can be replaced with those keys.

**Open questions the drafts flag:**
- **Proper tail calls in Safari** -- settled 2026-12-08. Paper 1 and post 2 cite WebKit's account
  (`saboff2016ptc`), the compatibility table read that day (`compattable_es6`: Safari and iOS pass,
  Chrome, Edge, Firefox, Node and Deno don't), V8's reason for not shipping them (`v8team2016modern`)
  and the abandoned opt-in (`tc39_ptcsyntax`).
- **V8 version** -- settled 2026-12-08: 13.6.233.10-node.28, the V8 of Node v24.11.1, which every run
  record names (results.md §1.1).
- **R7RS gap.** The second R7RS gap is worded two ways in the dossier.
- **The compiler as a benchmark.** Its ratio to Chez is given as 4.94 times per iteration compiled up
  front, 3.1 times past the first iteration.
