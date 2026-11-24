# Drafts

First drafts of the seven pieces outlined in [../outlines/](../outlines/README.md), written on
2026-11-07 for Mark to rewrite in his own voice. Each follows its outline and [STYLE.md](STYLE.md):

- no em or en dashes;
- none of the vocabulary and constructions readers associate with machine-written text;
- every number from the dossier, its source in a hidden `<!-- -->` comment;
- every gap a visible `[TODO: ...]`.

| draft | kind | words (prose) | lines with TODOs |
|---|---|---|---|
| [paper-1-continuations-and-the-debugger.md](paper-1-continuations-and-the-debugger.md) | systems paper, pandoc Markdown with `[@key]` citations | about 7,800 | 9 |
| [paper-2-building-it-with-an-ai-assistant.md](paper-2-building-it-with-an-ai-assistant.md) | experience report (ICFP framing) | about 6,900 | 24 |
| [paper-3-what-v8-rewards.md](paper-3-what-v8-rewards.md) | measurement and negative results | about 6,400, plus a 320-word abstract to trim | 23 |
| [post-1-announcement.md](post-1-announcement.md) | announcement | about 1,350 | 13 |
| [post-2-how-call-cc-compiles.md](post-2-how-call-cc-compiles.md) | technical deep dive | about 3,600 | 6 |
| [post-3-building-it-with-claude-code.md](post-3-building-it-with-claude-code.md) | personal process post | about 2,900 | 11 |
| [post-4-v8-cliffs.md](post-4-v8-cliffs.md) | V8 measurement post | about 3,300 | 15 |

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
- tag the 168 findings for paper 2's central table;
- write the six minimal JavaScript reproductions for paper 3 and post 4;
- try SpiderMonkey and JavaScriptCore.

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
