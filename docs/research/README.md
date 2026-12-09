# Research dossier: the Scheme-JS compiler

Material for articles and papers about Scheme-JS and its compiler, gathered in one place. It covers:

- the ideas;
- what may be new;
- the influences, and the ideas weighed and set aside;
- how the work differs from prior work;
- a verified bibliography;
- how the work was planned and measured;
- how it was built with an AI assistant;
- the results.

It is **source material, not a draft**. Every claim points at its evidence: code, a finding, a task,
a measurement, or a session transcript. A paper can therefore cite the primary source and not this
dossier.

**Snapshot.** Branch `compiler-investigation` at commit `4ba11f0` (2026-12-08), brought up to date
2026-12-08. First gathered 2026-11-06 at `4f6d37d` (2026-10-18), its benchmark figures updated on
2026-11-07 to the fourth stocktake, at `3470f85`. The results are now those of the ninth stocktake, of
2026-12-07 at `d2f8d86`. The other files name `224bf8b`, the commit before: `4ba11f0` added only a
section to the results document and an entry to `CHANGES.md`, which results.md and timeline.md take in.

The compiler work ran from **2026-09-18 to 2026-12-08**: tasks numbered up to 185, of which 166 are
complete and 13 open, and the optimizer plan's 27 milestones, P0.1 to P7.2 (2026-12-03 to 2026-12-07),
193 completed rows in all; 434 commits (271 to the first gathering, counted as there, and 163 since); findings R1 to R223. It
was built in Claude Code sessions with Mark Friedman, but for the optimizer arc's first 15 commits,
which carry no Claude attribution ([ai_assisted_process.md](ai_assisted_process.md) §9). The interpreter it extends dates from 2025-11-21.
Nothing was committed between 2026-10-19 and 2026-11-06, nor between 2026-11-08 and 2026-11-23.

## Files

| file | what it holds |
|---|---|
| [design.md](design.md) | the compiler's main ideas, described as the code does them, with excerpts of generated JavaScript |
| [interpreter_foundations.md](interpreter_foundations.md) | the interpreter, expander, value representations and interop the compiler builds on |
| [novelty.md](novelty.md) | candidate contributions, each with its evidence, its nearest prior work, and how confident the claim can be |
| [influences.md](influences.md) | every influence, tagged by how it was actually used, and ranked by its importance to the final design |
| [considered_and_rejected.md](considered_and_rejected.md) | the ideas weighed and not used, why, and what would reopen them |
| [related_work.md](related_work.md) | a comparison with prior Scheme→JavaScript systems and continuation techniques, where this work differs, and the order to cite them in |
| [bibliography.md](bibliography.md), [references.bib](references.bib) | the verified bibliography, with provenance tags and where each reference is used |
| [method.md](method.md) | how the work was planned, assessed and prioritized |
| [ai_assisted_process.md](ai_assisted_process.md) | how it was built with Claude Code: scale, division of labour, guardrails, failure modes |
| [results.md](results.md) | the measurements: the starting point, progress, the nine cross-implementation stocktakes, the optimizer plan's milestones, other engines and the browsers, ceilings |
| [timeline.md](timeline.md) | dated milestones |
| [outlines/](outlines/README.md) | draft outlines for three papers and four blog posts, each with its points, reasoning and evidence, modelled on published pieces of the same kind, with current venues |
| [drafts/](drafts/README.md) | first drafts of all seven pieces, for Mark to rewrite, with the style guide they follow |
| [notes_for_writing.md](notes_for_writing.md) | possible articles and venues, negative results, threats to validity, open problems, figures, reproducibility, open questions for Mark |
| [sources/transcript_harvest.md](sources/transcript_harvest.md) | the references recovered from the session transcripts, with dates and excerpts |
| [sources/optimizer_plan_draft_2026-12-02.md](sources/optimizer_plan_draft_2026-12-02.md) | the optimizer plan as Gemini Carbon wrote it, before Claude Fable 5.2's review: a verbatim copy of the 2026-12-02 draft, for comparison with the plan as committed |
| [sources/plan_beliefs.md](sources/plan_beliefs.md) | the optimizer plan read as a list of beliefs, each judged by what was measured: the list behind method.md §14.4's counts |
| [sources/web_lookups.md](sources/web_lookups.md) | every web search and fetch made during the work |
| [sources/verification_continuations_and_js.md](sources/verification_continuations_and_js.md), [sources/verification_techniques_and_software.md](sources/verification_techniques_and_software.md) | the two verification reports behind the bibliography and the related-work comparison, with page and section pointers |

## Provenance tags

Used in [influences.md](influences.md) and [bibliography.md](bibliography.md):

| tag | meaning |
|---|---|
| `adopted` | the technique is in the design |
| `adapted` | in the design, changed; the change is stated |
| `rejected` | weighed for this design and not used; the reason is given |
| `consulted` | read during the work without being adopted or rejected |
| `compared` | an implementation measured against or compared with |
| `recalled` | named during the work from memory, never read then |
| `related-new` | found while writing this dossier; related work, not an influence |

## How it was gathered

- **Documents.** The project's own documents, the main sources:
  - [../compiler_design.md](../compiler_design.md);
  - [../compiler_plan.md](../compiler_plan.md) and [../compiler_plan_completed.md](../compiler_plan_completed.md);
  - [../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md), the phased optimizer plan of
    2026-12-03 and each milestone's outcome;
  - [../compiler_findings.md](../compiler_findings.md), the append-only log of beliefs that turned out
    false;
  - the two step-back assessments;
  - [../r7rs_benchmark_results.md](../r7rs_benchmark_results.md);
  - `CHANGES.md`;
  - the interpreter-era documents.
- **Code.** The code and its comments, read as primary sources, since module headers are edited with
  the code. Where a document and the code disagree, the dossier follows the code and says so.
- **Session transcripts.** Every Claude Code session on the repository, 2026-09-18 to 2026-10-19,
  mined for references, web lookups, decisions and the founding prompt (see
  [sources/transcript_harvest.md](sources/transcript_harvest.md)).
- **Persistent memory.** Claude Code's memory files for the project, especially the running log in
  `memory/compiler-investigation.md`.
- **The web.** Each bibliography entry was verified there for authors, title, venue, year, pages and
  DOI. The prior systems nearest the design were read for the comparison.
- **The update of 2026-12-08** was made from the project's documents and code alone: the optimizer plan,
  findings R169 to R223, the completed log, `CHANGES.md`, the stocktakes and their reports, the engines
  and browsers runs, and the code. Line links into the documents that are rewritten or grow at the top
  were re-pointed to the snapshot.

## Caveats

- **Partial reasoning record.** Only about a quarter of the assistant's reasoning blocks were stored
  with their text, so a reference made only while reasoning may be missing.
- **No transcripts for the interpreter era.** Its record is the repository.
- **Numbers belong to one machine and one date.** Each number in [results.md](results.md) carries
  them. The figures are as of the ninth stocktake (2026-12-07, `d2f8d86`), with 95% intervals as every
  stocktake has had since the fourth; the bake-off was re-run in 20 processes on 2026-11-07; the other
  engines and the browsers were last measured on 2026-11-24 to 11-29, before the optimizer plan. Re-run
  if the code changes before publishing (commands in [notes_for_writing.md](notes_for_writing.md)).
- **The transcript harvest stops at 2026-10-19.** It was not re-run for the update of 2026-12-08, so a
  reference or web lookup made in a session since then is in this dossier only if a document or the
  code records it.
- **Novelty claims are "to our knowledge".** They were checked against the papers listed in
  [related_work.md](related_work.md), not against the whole literature.
- **The project's own documents contain citation errors** that verification found: an AI-assisted
  blog post treated as a paper, two misattributions, and wrong years and venues. They are listed in
  [bibliography.md](bibliography.md). On 2026-11-06 they were corrected where the documents are
  rewritable, and annotated where they are append-only (findings R168). An older copy of a document
  may still carry them, so cite from the bibliography.
