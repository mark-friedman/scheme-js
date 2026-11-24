# Style guide for the drafts

Every draft in this folder follows this guide. They are first drafts, for Mark to rewrite in his own
voice; the guide keeps them from reading as machine-written, so that his edits start from plain,
specific prose.

## Voice, by kind of piece

| piece | person | register |
|---|---|---|
| Papers 1 and 3 | "we", the usual authorial plural | Plain academic. Claims stated once, with their evidence. No salesmanship. |
| Paper 2 (experience report) | "I" for Mark, "the assistant" for Claude | Plain, candid and specific. "We" is ambiguous here; don't use it for Mark and the assistant together. |
| Post 1 (announcement) | "I" | Brisk, factual, friendly. One joke at most. |
| Post 2 (deep dive) | "I" | Explanatory and patient. Generous to prior work. Shows code. |
| Post 3 (process) | "I" | Personal, reflective, honest about failures and unease. |
| Post 4 (V8) | "I" or "we" | A practitioner's notes. Numbers first, mechanisms second, opinions labelled. |

## Habits to avoid

These are the marks readers now associate with machine-written text. Each draft is checked for them
before it is kept.

**Punctuation.**
- No em dashes (—) and no en dashes (–) anywhere. Use a comma, colon, parentheses, a full stop, or
  "to" in ranges ("2.5 to 6.1 times"; a hyphen is acceptable in tables: "2.5-6.1").
- No semicolon chains. One semicolon in a paragraph at most.
- No exclamation marks in papers. One in a post at most.
- No emoji.

**Words and phrases.** Do not use:
delve, tapestry, landscape (except a real one), realm, robust, seamless(ly), leverage (as a verb),
utilize, harness, unlock, foster, elevate, empower, embark, journey, navigate (figuratively), intricate,
nuanced, multifaceted, testament, underscore(s), showcase, boast(s), pivotal, crucial, vital,
paramount, game-changer, cutting-edge, state-of-the-art, ever-evolving, at its core, a deep dive,
"plays a (key) role", "it's worth noting", "it is important to note", "notably", "interestingly",
"in conclusion", "in summary", "to sum up", "ultimately", "moreover", "furthermore", "additionally"
(once per piece at most), "in today's", "when it comes to", "the key takeaway", "stands as",
"serves as" (write "is"), "boils down to", "a myriad of", "a plethora of", "in essence", "simply put".

**Constructions.**
- No "It's not X, it's Y" or "not just X, but Y" contrasts. Say what the thing is.
- No reflexive triplets ("fast, simple and elegant"). Use two items or four when that is the truth.
- No rhetorical question as a section opener, and no "So what does this mean?"
- No sentence that only restates the paragraph before it. No section that ends by summarizing itself.
- No paragraph-ending aphorism or zinger.
- No "Here's the thing", "Let's dive in", "Let's take a look", "buckle up", "spoiler".
- Not every sentence starting with a subordinate clause, and not every paragraph the same length. Vary
  sentence length; short sentences are fine.
- No bold lead-ins on every bullet. In prose pieces, prefer paragraphs to bullet lists. Use a list
  only for real enumerations: contributions, a protocol, steps.
- No signposting stacks ("First, we... Next, we... Finally, we..."). A paper's introduction may give one
  roadmap sentence.
- No hedging piled on hedging ("may potentially suggest"). State the result, then the caveat once.

**Content.**
- **Concrete over abstract.** Name the program, the number, the file, the date.
- **Every number from the dossier,** exactly as recorded, with its conditions where they matter. Never
  round a number into a different claim, and never blend workload classes into one figure.
- **Credit prior work precisely,** as [../novelty.md](../novelty.md) and
  [../related_work.md](../related_work.md) set out. Never claim a single element is new; the
  combination may be claimed "to our knowledge".
- **Citations** from [../bibliography.md](../bibliography.md) only, never from older documents.

## Mechanics

**Papers** are pandoc Markdown:
- YAML front matter: `title`, `author: Mark Friedman`, `affiliation: "[TODO]"`, `abstract`,
  `bibliography: ../references.bib`.
- Citations use keys from [../references.bib](../references.bib), e.g. `[@pettyjohn2005continuations]`
  or `@marshall2009unexceptional`.
- Convert later with `pandoc --citeproc`, or port to acmart LaTeX.
- Internal project references (R-numbers, task numbers, file paths) don't belong in a paper's text.
  Put the source of each number in an HTML comment beside it, e.g. `<!-- R10 -->` or
  `<!-- results.md §4.1 -->`, so Mark can check it and it won't render.

**Posts** are plain Markdown, with ordinary links. External links go to the papers, the repository and
the benchmark report; add the same `<!-- source -->` comments.

**Placeholders.** Anything that needs new work goes in square brackets beginning "TODO":
`[TODO: DevTools screenshot]`, `[TODO: re-run with variance]`, `[TODO: confirm Chrome version]`. Never
invent a value to fill a gap.

**Code** in drafts comes from [../design.md](../design.md)'s excerpts, which were generated by the
compiler. Never write "generated" code by hand.

## Checking a draft

Run this from `docs/research/drafts/`. It should print nothing but the file names with a count of 0.

```bash
for f in *.md; do [ "$f" = STYLE.md ] && continue; printf '%s ' "$f"; grep -c -i -E '—|–|\bdelve|tapestry|\brealm\b|\brobust|seamless|\bleverag|\butiliz|\bharness|\bunlock|\bfoster|\belevate|empower|\bembark|\bjourney|\bnavigat|intricate|nuanced|multifaceted|testament|underscor|showcas|\bboast|pivotal|crucial|\bvital\b|paramount|game.changer|cutting.edge|state.of.the.art|ever.evolving|at its core|deep dive|plays a (key )?role|worth noting|important to note|\bnotably|interestingly|in conclusion|in summary|to sum up|\bultimately|\bmoreover|\bfurthermore|in today|when it comes to|key takeaway|stands as|serves as|boils down|myriad|plethora|in essence|simply put|it.s not just|not just .* but|here.s the thing|let.s dive|buckle up' "$f"; done
```
