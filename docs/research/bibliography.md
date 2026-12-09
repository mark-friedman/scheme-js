# Bibliography

Every reference that came up in the compiler work, or that a paper about it should cite as related
work. Each entry is verified, and tagged with how it was actually used. The BibTeX is in
[references.bib](references.bib), with the same keys. Each entry there carries a `keywords` field
`provenance-<tag>`, and a `note` recording how it was checked.

**How it was verified (2026-11-06).** Every entry was checked against an authoritative source:
publisher pages and DOIs through Crossref and DataCite, workshop proceedings pages, the papers
themselves where a copy was reachable, and project repositories for software. Six papers were read
in full for the comparison in [related_work.md](related_work.md). DBLP, the ACM Digital Library and
Springer block automated access, so their metadata came through Crossref. "Unconfirmed" in an entry's
note means it was not found, not that it is wrong. The two verification reports are kept, with their
page and section pointers:
[sources/verification_continuations_and_js.md](sources/verification_continuations_and_js.md)
(continuations and Scheme→JavaScript systems) and
[sources/verification_techniques_and_software.md](sources/verification_techniques_and_software.md)
(compiler techniques, macros, VMs, benchmarks, specifications and software).

**Verified 2026-12-08.** The optimizer arc of 2026-12-03 to 2026-12-07 (P0.1–P7.2 of
[../new_compiler_optimizer_plan.md](../new_compiler_optimizer_plan.md)) named papers the bibliography
did not have. Searched: that plan in full, findings R169–R223, `CHANGES.md` from 2026-11-07 on,
`docs/compiler_plan.md`, and every line added under `src/`, `scripts/`, `benchmarks/` and `tests/` since
`4f6d37d`, generated tables excluded. Twenty entries were added (two more, `vardoulakis2011pushdown` and `chez-release-notes-v10`, for [novelty.md](novelty.md)), each checked through Crossref for its
DOI and, where a copy was reachable, against the paper: Dybvig's papers through a mirror of his
publications page, since `legacy.cs.indiana.edu` did not resolve (Fixing Letrec 2005 as the author's
preprint, Fixing Letrec (reloaded), TR 484 of Fast and Effective Procedure Inlining, Ashley and Dybvig
1994, Bruggeman et al. 1996, Dybvig and Hieb 1990, Dybvig 1987); Clinger 2006 from schemeworkshop.org;
Flatt et al. 2019 from the Utah PLT site; Siskind's report from Purdue; Baker 1995 from Baker's
archive; Tail Modulo Cons through HAL and arXiv; the SRFIs at srfi.schemers.org; the Chez Scheme
User's Guide (Version 10) online. Page numbers quoted from a preprint are the preprint's. Tags were
set by what each phase did with its reference: built, `adopted` or `adapted`; closed at its gate,
`rejected`, with the finding. On that rule `feeley1987closures` and `flatt2019rebuilding` became
`rejected` and `dybvig1987three` `adopted`; `hoot` keeps `rejected` and has been compared as well since
2026-11-24. The check found items 15–21 below.

**Tags** (see [README.md](README.md)): `adopted`, `adapted`, `rejected`, `consulted`, `compared`,
`recalled`, `related-new`. Only the first five are influences. A `recalled` reference was named during
the work but not read then. A `related-new` reference was found while writing this dossier. Cite either
as related work, never as an influence.

| tag | entries |
|---|---|
| `adopted` | 25 |
| `adapted` | 3 |
| `rejected` | 14 |
| `consulted` | 40 |
| `compared` | 8 |
| `recalled` | 14 |
| `related-new` | 65 |
| **total** | **169** |

## Corrections to how the project cites its sources

Verification found these errors in the project's own documents and code comments, and in this
dossier's first drafts.

**Corrected on 2026-11-06, with Mark's go-ahead:**

- **Rewritten**, being rewritable: `docs/continuation_implementation_techniques.md`,
  `docs/core-interpreter-implementation-citations.md`, `docs/REFERENCES.md`, `docs/README.md`,
  `docs/compiler_design.md` (convention A), and the R7RS path in `CLAUDE.md`.
- **Comments corrected:** `src/core/scheme/macros.scm` and `experiments/stage2a/frontend.js`.
- **Annotated, not rewritten**, in the append-only `docs/compiler_findings.md` and `CHANGES.md`, and in
  the point-in-time `docs/compiler_assessment_2026-10-18.md`. The findings log gained R168, which
  records the five wrong attributions.

**Not changed:**

- **Item 12** asks whether the source-map format the compiler writes still works in current Chrome.
  That is a code question, not a citation.
- **Item 13** concerns what `lift.scm` is called.
- **Items 11 and the rest of 14** concern sources the repository doesn't cite wrongly.
  - The SRFI 121 reference in `src/extras/scheme/bitwise.scm` is correct as it stands, since SRFI 151
    itself defines `make-bitwise-generator` as returning a SRFI 121 generator.

**Corrected on 2026-12-08 (items 15–21):**

- **Rewritten**, being rewritable: `docs/new_compiler_optimizer_plan.md` (§D1, §F3, §5's table, §8)
  and `docs/compiler_design.md`.
- **Comment corrected:** `src/compiler/ir.scm`. Its generated copies, `benchmarks/r7rs/src/sjscompiler.scm`
  (by `npm run build:sjscompiler`) and `src/packaging/compiler_sources.js`, follow when rebuilt.
- **Annotated, not rewritten**, in the append-only `CHANGES.md` (P4.1's entry). The findings log and
  `docs/compiler_plan_completed.md` cite none of these sources wrongly.

The list stands as the record of what was wrong, for anyone reading an older copy or a passage only
annotated.

1. **The "(AI assisted)" PDF is a blog post, not a paper** (`marshall2025method`).
   - `docs/A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted).pdf` is
     an export of Joe Marshall's post on *Abstract Heresies*, 28 October 2025. The post's own opening
     says he explained the method to an AI and had it help write the post. Its second half is
     introduced as an AI-written summary.
   - **Wrong in `docs/continuation_implementation_techniques.md`.** It calls the post "Paper 2", places
     it between 2005 and 2009 in a progression, and says it is "available via lisp.org". All three are
     wrong.
   - **Wrong in `docs/core-interpreter-implementation-citations.md`.** It attributes "Three Sacred
     Registers", "Law 3: The Hop" and "beating heart" to Marshall; they come from the AI-written part.
   - **How to cite.** Cite the 2009 paper for the technique. Cite the post only for the rewind
     protocol, which the 2009 paper doesn't describe, and label it an AI-assisted blog post.
   - **Timing.** The post appeared three and a half weeks before the interpreter's first commit
     (2025-11-21).
2. **Marshall's 2009 paper has a longer published title** (`marshall2009unexceptional`).
   - The proceedings title is "An Unexceptional Implementation of *First-Class* Continuations", ILC
     2009, pp. 36–40. The PDF in `docs/` is a February 2009 preprint with the shorter title.
   - "~3,800 times" (a throw against a return on the CLR) is the preprint's Appendix B ("Ratio =
     3837").
   - The claim in `continuation_implementation_techniques.md` that heap-based implementations were
     "3-4× slower" misreports the paper. The factor of three is Miller and Rozas's, which Marshall
     quotes. Marshall's own tables show Common Larceny 4.7 and 5.7 times slower than his C# interpreter.
   - The same file's table credits "~3800×" to Pettyjohn et al., who report no measurements at all.
3. **Assignment conversion is not in Pettyjohn et al.** Their paper never mentions assignment, boxes or
   `set!`; its pipeline starts at A-normal form. The six steps beginning with "Assignment Conversion"
   are Marshall's (2009 preprint). Finding R14 (`docs/compiler_findings.md:396`) says Pettyjohn. The
   standard sources are Orbit (`kranz1986orbit`, phase 3 of 9) and Dybvig's thesis
   (`dybvig1987three`, §4.5). The thesis gives R14's own reason: a value copied into a continuation or
   closure stops being shared.
4. **The list-based `letrec` is Oleg Kiselyov's, not Al Petrofsky's** (`petrofsky2001letrecsyntax`).
   - The macro that binds through `(let ((temp (list init ...))) …)` is Kiselyov's `letrec^^`, posted on
     21 May 2001 in the comp.lang.scheme thread Petrofsky started. Petrofsky's reply proposed a different
     version.
   - It was credited to Petrofsky in `src/core/scheme/macros.scm:62` (corrected) and
     `docs/compiler_findings.md:1121,1186`. Commit `cb772b5` links the same thread.
   - Pitfall 8.1 *is* Petrofsky's, from Scott G. Miller's `r5rs_pitfall.scm` (`miller-r5rs-pitfalls`).
   - Confidence is medium-high: the sender's address is masked in Google Groups.
5. **Dybvig, Hieb and Bruggeman is 1993** (`dybvig1993syntactic`). The article is *Lisp and Symbolic
   Computation* 5(4):295–326, cover-dated December 1993, as `docs/hygiene.md` says.
   `docs/compiler_findings.md:1081` and the session transcripts say 1992, which is the year of the
   Indiana technical report (`hieb1992syntactic`, authors in the order Hieb, Dybvig, Bruggeman).
6. **"Clinger and Rees (1991)" is not in `docs/hygiene.md`'s reference list**, though
   `docs/compiler_findings.md:1081` says it is. The list holds Clinger alone, "Hygienic Macros Through
   Explicit Renaming" (`clinger1991hygienic`). "Macros That Work" (`clinger1991macros`, POPL 1991) is a
   different paper.
7. **Würthinger et al. 2012 appeared at DLS, co-located with SPLASH** (`wurthinger2012self`). It is in
   the 8th Symposium on Dynamic Languages, pp. 73–82. A correction in an earlier session, from DLS to
   SPLASH, went the wrong way.
8. **The ECOOP 2016 link is to a different version** (`chevalierboisvert2016interprocedural`). The
   assessment links arXiv 1511.02956, a 10-page preprint submitted to CGO 2016. The ECOOP paper is
   LIPIcs 56, 7:1–7:24. Both report 94.3% of type tests removed, so the assessment's "94%" holds.
9. **Thivierge and Feeley have a DOI** (10.1145/2661103.2661108, pp. 47–57) the project doesn't cite.
   Their exact title is "Efficient Compilation of Tail Calls and Continuations to JavaScript".
   - They give 1.1–95.9 times against Scheme2Js and 2.9–6.8 against Spock on V8 (§5.4); §6 rounds these
     to 1.1–96 and 3–7.
   - They attribute the name "Replay-C" to Loitsch 2007, where it does not occur.
10. **The second assessment mischaracterizes Loitsch 2007 and Stopify**
    (`docs/compiler_assessment_2026-10-18.md` §E). Both capture lazily on the native stack, the same
    family as convention B; they are not "every procedure made resumable on every call". Thivierge and
    Feeley is convention A, not this family. See [related_work.md](related_work.md) and
    [considered_and_rejected.md](considered_and_rejected.md) §2.5.
11. **Gambit's DLS 2015 paper is Feeley alone** (`feeley2015multilanguage`). Bélanger and Feeley is the
    ELS 2021 paper on the JavaScript FFI (`belanger2021ffi`). No paper dedicated to the universal
    backend was found.
12. **The source-map scopes format the compiler writes has been superseded**
    (`tc39-scopes-proposal`, `chromedevtools-scopes-codec`).
    - `src/compiler/sourcemap.scm` writes one `scopes` string with tags A–G, `A` marking a source with
      no scopes.
    - The draft of 7 October 2026 splits this into a per-source `scopes` list and a separate `ranges`
      field. DevTools' codec 1.0.0 (28 September 2026) made the same split and removed the empty tag;
      DevTools now ships codec 2.0.0.
    - DevTools commit `d0e4c5a` (10 June 2026) turned scopes on by default and removed the experiment
      flag that `scopes.scm`'s header says is needed.
    - **Resolved 2026-11-07 (task 144).** The compiler now writes the split format, its test strings
      checked against the codec of Chrome 157's DevTools. "On by default" proved to mean decoding: in
      Chrome 157 the Scope pane uses a map's scopes only under the browser feature
      `DevToolsSourceMapScopesInSourcesPanel`, off by default. Chrome 146's DevTools drops a map in the
      new format whole, so the tests are pinned to Chrome 157.
    - **Check current Chrome before a paper claims DevTools shows Scheme's variables in compiled frames.**
13. **Lambda lifting, in name only** (`johnsson1985lambda`). What `src/compiler/lift.scm` builds is
    top-level factories that still make closures, i.e. flat closures. Johnsson 1985 is right for the
    name, but Cardelli 1984 (`cardelli1984compiling`) and Dybvig 1987 §4.4 describe what is built.
14. **Smaller items:**
    - **Waddell and Dybvig 1997 is SAS, not ICFP** (`waddell1997fast`). `docs/new_compiler_optimizer_plan.md`
      cited it as ICFP 1997 (corrected 2026-12-06). It is in *Static Analysis* (SAS '97), LNCS 1302,
      pp. 35–52; an expanded version is Indiana University Computer Science Technical Report 484.
    - **`<fix>`.** Guile's manual doesn't cite Waddell, Sarkar and Dybvig for `<fix>`. Its `fix-letrec`
      pass cites them and Ghuloum and Dybvig's "Fixing Letrec (Reloaded)" (`ghuloum2009fixing`).
    - **Benchmark lineage.** Upstream says "based on the Gabriel and Gambit benchmarks".
    - **The call-with.cc survey** is by Julian Herrera, 29 November 2021. Neither is printed on the
      post; both come from the site's metadata and index.
    - **BiwaScheme.** The stocktake ran 0.7.5; 0.8.3 is current.
    - **`CLAUDE.md`** points to `docs/r7rs-small.pdf`, which doesn't exist. Only the errata-corrected
      PDF does, and `docs/REFERENCES.md` labels its link "HTML".
    - **SRFI 121**, which `bitwise.scm` refers to, was withdrawn in 2019 and superseded by SRFI 158.
    - **Kawa.** No 1998 venue was found for "Kawa: Compiling Scheme to Java". Cite "Kawa – Compiling
      Dynamic Languages to the Java VM", USENIX 1998 FREENIX (`bothner1998kawa`).
    - **WebAssembly.** The project's statements all hold: stack switching is at phase 3, JSPI at phase
      5, and GC and tail calls are in Wasm 3.0. JSPI shipped in Node 25.0.0 per Node's changelog.
15. **Fixing Letrec is in *Higher-Order and Symbolic Computation*, not JFP** (`waddell2005fixing`). It is
    HOSC 18(3–4):299–326, December 2005. No source was found for the "15(4)" the project gave it. Cited
    as JFP at `src/compiler/ir.scm:1690` ("JFP 15(4), 2005"), `docs/new_compiler_optimizer_plan.md:228`
    ("JFP 2005") and `:433` ("JFP 15(4)"), `docs/compiler_design.md:546` ("JFP 2005") and
    `CHANGES.md:19351` ("JFP 2005"). The generated copy at `benchmarks/r7rs/src/sjscompiler.scm:2233`
    carries the comment until it is rebuilt.
16. **P4.1's partition into strongly connected components is Ghuloum and Dybvig's, not Waddell, Sarkar
    and Dybvig's** (`ghuloum2009fixing`, `waddell2005fixing`).
    - The 2005 paper sorts a `letrec`'s bindings into unreferenced, simple, lambda and complex, and binds
      all the lambdas in one `fix` (§2.1, pp. 4–5 of the preprint). It uses a topological sort only to
      prepare one benchmark by hand (`nucleic-sorted`, §4).
    - "Fixing Letrec (reloaded)" (Scheme Workshop 2009, pp. 57–65) partitions the bindings into minimal
      mutually dependent groups by Tarjan's algorithm (§1, §5–6). It was written for R6RS making internal
      definitions `letrec*`, as R7RS's are (5.3.2), which is P4.1's situation.
    - `docs/new_compiler_optimizer_plan.md:433` said the 2005 paper unifies the forms "via Tarjan SCC
      partitioning". `src/compiler/ir.scm:1690`, `docs/compiler_design.md:546` and `CHANGES.md:19351`
      presented P4.1's groups as after the 2005 paper. What P4.1 built, one `letrec` group per component
      of the lambda definitions, is the 2009 paper's partition restricted to lambdas. The 2005 paper is
      still right for the simple and lambda classes, and `ir.scm`'s remark that its simple bindings are
      more than literals is accurate.
17. **Tail Modulo Cons: wrong authors and venue** (`bour2021tmc`).
    `docs/new_compiler_optimizer_plan.md:301` ("Bour, Basile & Scherer, JFP 2021") and `:437` ("Bour,
    Basile & Scherer (2021), JFP 31"). Basile is Basile Clément's given name: the authors are Frédéric
    Bour, Basile Clément and Gabriel Scherer, at JFLA 2021 (arXiv 2102.09823). No JFP version was found.
    The peer-reviewed successor is Allain et al., POPL 2025 (`allain2025tmc`); the one such paper in JFP
    is Leijen and Lorenzen's (`leijen2023trmc`), a different paper.
18. **Bruggeman, Waddell and Dybvig 1996 has no escape-only analysis** (`bruggeman1996oneshot`).
    `docs/new_compiler_optimizer_plan.md:435` cited it for P6.2 as "upward-escape control
    specialization". The paper introduces `call/1cc`, a continuation the programmer chooses to invoke at
    most once, and a segmented stack that avoids copying for it (§2–3). Its §2 notes that a continuation
    used for a nonlocal exit, while control is still within the `call/cc`, could be a pointer into the
    stack, as `setjmp`/`longjmp` is: the observation P6.2 builds on, not a technique. What P6.2 built
    (`src/compiler/escape.scm`) has no verified prior-art citation yet.
19. **Flatt et al. 2019 gives schemify's cross-module optimization one sentence** (`flatt2019rebuilding`).
    `docs/new_compiler_optimizer_plan.md:440` cited "Flatt (2019) ... ICFP 2019 (`schemify` cross-module
    summary extraction and closed-unit specialization)".
    - The paper has eight authors, and is *Proceedings of the ACM on Programming Languages* 3(ICFP),
      article 78.
    - §3 (p. 78:4) says only that cross-module optimization in Racket CS is done by the schemify layer;
      p. 78:5, that Racket CS's own layers are compiled together with whole-program optimization. Neither
      describes how summaries are extracted.
    - A closer, documented precedent for the plan's cross-library summaries (§E2) is Chez Scheme's
      `enable-cross-library-optimization` (`chez-csug-cp0`).
20. **Cheney on the M.T.A. is Baker's, not Appel's** (`baker1995cheney`, `appel1992compiling`).
    `docs/new_compiler_optimizer_plan.md:336` gave the origin of "Full CPS Conversion / Cheney on the
    M.T.A." as "Appel (1992); Chicken; Spock". Baker's paper (1995; a draft circulated in February 1994)
    proposes the technique, credits an unpublished suggestion of Appel's as a related alternative, and
    likens it to SML/NJ's implementation. Appel 1992 is the source for the CPS half of the row. The row's
    "Loses 3x–7x on V8" agrees with Thivierge and Feeley's 2.9–6.8 against Spock (item 9).
21. **The origins of "Whole-Program 0CFA/kCFA Monomorphization" were loose**
    (`docs/new_compiler_optimizer_plan.md:340`). k-CFA, with 0CFA as k = 0, is Shivers 1991
    (`shivers1991cfa`). Wright and Jagannathan's polymorphic splitting (`wright1998polymorphic`) is another
    polyvariant flow analysis, and Stalin (`siskind1999flow`) a whole-program compiler that uses flow
    analysis for closure conversion; neither is monomorphization. The row's conclusion is unaffected.

## Named during the work, without an entry

These came up in the sessions or the documents (see [sources/transcript_harvest.md](sources/transcript_harvest.md))
but have no entry. Each was mentioned in passing, or is a product rather than a publication. Cite one only
by its own documentation, if at all.

| name | why no entry |
|---|---|
| ClojureScript and Dart | named on 2026-09-18 as users of Chrome's custom object formatters, when proposing them for Scheme values. The formatters themselves are implemented in `src/extras/primitives/devtools.js`; cite Chrome's documentation for them |
| Pyodide, Brython, Skulpt | in-browser size yardsticks only ([../compiler_assessment_2026-09-26.md](../compiler_assessment_2026-09-26.md) §E, with its own sources). Skulpt's suspensions have an entry as prior art (`luff2014suspensions`) |
| try.scheme.org, gambscript | sources of size figures in the same table |
| Ribbit, Schism, Scala.js, Emscripten, Cyclone, Gerbil, Sagittarius, STklos, Scheme48 | appeared in search results or in a survey of installed Schemes; never discussed or run |
| SICP's `analyze` | used once to describe the interpreter's analyzer |
| The Self lineage of inline caches; PyPy | named while reasoning about V8; no source consulted ([influences.md](influences.md) §8) |
| Common Lisp's branch cuts | consulted for the complex `asin` and `acos` of a worktree session; not part of the compiler |
| Mark Dickinson's integer square root (Python's `math.isqrt`) | the algorithm behind task 42's fix (R119); cite Python's source if the fix is described |
| FNV-1a | the hash behind prebuilt tables' source fingerprints (`src/compiler/prebuilt.js`); a standard algorithm |
| Racket's `call/ec`; Common Lisp's `block` and `return-from` | the language-level precedents for P6.2's escape-only `call/cc` (`src/compiler/escape.scm`). No paper on recognizing escape-only continuations at compile time was verified on 2026-12-08; cite their manuals if at all |
| Stalin | named in the optimizer plan's §5; never run. Its paper has an entry (`siskind1999flow`), the compiler none |
| Baker's sharing CONS, Tarjan's union-find, Clinger's copyright | in comments the plain-JavaScript benchmark programs inherit from their originals (`benchmarks/r7rs/plain_js/sboyer.js:562`, `maze.js:81`, `parsing.js:5`); not the project's citations |

## The entries

### Continuations on hosts that hide the stack

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `pettyjohn2005continuations` | Greg Pettyjohn et al. *Continuations from Generalized Stack Inspection*. Proceedings of the Tenth ACM SIGPLAN International Conference on Functional Programming (ICFP '05). 2005. | `adapted` | convention B; `src/compiler/emit.scm:30`; interpreter era; R10–R14 | [doi:10.1145/1086365.1086393](https://doi.org/10.1145/1086365.1086393) |
| `marshall2009unexceptional` | Joseph Marshall. *An Unexceptional Implementation of First-Class Continuations*. Proceedings of the 2009 International Lisp Conference (ILC 2009). 2009. | `adopted` | the returned sentinel; the separate re-entry method (R12); assignment conversion as step 1 (R14) | [link](https://research.google/pubs/an-unexceptional-implementation-of-first-class-continuations/) |
| `marshall2025method` | Joe Marshall. *A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted)*. Blog post, Abstract Heresies. 2025. | `adopted` | interpreter era (the register machine and trampoline); `docs/core-interpreter-implementation-citations.md`. A 2025 AI-assisted blog post | [link](https://funcall.blogspot.com/2025/10/a-method-for-implementing-first-class.html) |
| `loitsch2007exceptional` | Florian Loitsch. *Exceptional Continuations in JavaScript*. Proceedings of the 2007 Workshop on Scheme and Functional Programming (Scheme 2007). 2007. | `consulted` | assessment 2026-10-18 §E; prior art for the sentinel (fn. 3) and the twin (§4.3) | [link](https://www.schemeworkshop.org/2007/procPaper4.pdf) |
| `thivierge2012efficient` | Eric Thivierge and Marc Feeley. *Efficient Compilation of Tail Calls and Continuations to JavaScript*. Proceedings of the 2012 Annual Workshop on Scheme and Functional Programming (Scheme '12). 2012. | `rejected` | convention A (bake-off, R10–R11); the first benchmark set; R1; read 2026-09-18 and 2026-10-09 | [doi:10.1145/2661103.2661108](https://doi.org/10.1145/2661103.2661108) |
| `baxter2018stopify` | Samuel Baxter et al. *Putting in All the Stops: Execution Control for JavaScript*. Proceedings of the 39th ACM SIGPLAN Conference on Programming Language Design and Implementation (PLDI '18). 2018. | `consulted` | `docs/debugger_research.md`; assessment 2026-10-18 §E; the closest prior system | [doi:10.1145/3192366.3192370](https://doi.org/10.1145/3192366.3192370) |

### Scheme→JavaScript and other compile-to-the-web systems

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `loitsch2007hop` | Florian Loitsch and Manuel Serrano. *Hop Client-Side Compilation*. Trends in Functional Programming, Volume 8 (selected papers of TFP 2007, New York, April 2–4, 2007). 2008. | `recalled` | "Scheme2JS" in the first answer, 2026-09-18 | — |
| `loitsch2009thesis` | Florian Loitsch. *Scheme to JavaScript Compilation*. Université de Nice – Sophia Antipolis. 2009. | `related-new` | probable source of the name "Replay-C" | — |
| `feeley2015multilanguage` | Marc Feeley. *Compiling for Multi-Language Task Migration*. Proceedings of the 11th Symposium on Dynamic Languages (DLS 2015). 2015. | `related-new` | Gambit's universal backend | [doi:10.1145/2816707.2816713](https://doi.org/10.1145/2816707.2816713) |
| `belanger2021ffi` | Marc-André Bélanger and Marc Feeley. *A Scheme Foreign Function Interface to JavaScript Based on an Infix Extension*. Proceedings of the 14th European Lisp Symposium (ELS '21). 2021. | `related-new` | Gambit's JavaScript FFI | [doi:10.5281/zenodo.4711425](https://doi.org/10.5281/zenodo.4711425) |
| `yoo2013whalesong` | Danny Yoo and Shriram Krishnamurthi. *Whalesong: Running Racket in the Browser*. Proceedings of the 9th Symposium on Dynamic Languages (DLS '13). 2013. | `recalled` | self-hosting argument, 2026-09-19 | [doi:10.1145/2508168.2508172](https://doi.org/10.1145/2508168.2508172) |
| `winkelmann_spock` | Felix L. Winkelmann. *Spock: a compiler and runtime system for translating most of R5RS Scheme into JavaScript*. CHICKEN Scheme egg, documentation. 2011. | `recalled` | the CPS option, via Thivierge and Feeley | [link](http://wiki.call-cc.org/eggref/5/spock) |
| `baker1995cheney` | Henry G. Baker. *CONS Should Not CONS Its Arguments, Part II: Cheney on the M.T.A.*. ACM SIGPLAN Notices. 1995. | `related-new` | Spock's strategy; the origin of Cheney on the M.T.A., which the optimizer plan's §5 gave to Appel (item 20) | [doi:10.1145/214448.214454](https://doi.org/10.1145/214448.214454) |
| `hoot` | Spritely Institute. *Guile Hoot: a Scheme to WebAssembly compiler backend for Guile*. Software and manual, version 0.10.0. 2026. | `rejected` | the WebAssembly route (assessments 2026-09-26 §4.1, 2026-10-18 §D); size comparison; compared as well, a stocktake column since 2026-11-24 | [link](https://spritely.institute/news/hoot-0-10-0-released.html) |
| `wingo2021tailify` | Andy Wingo. *Add tailify pass*. Commit to GNU Guile (branch wip-tailify), announced on guile-commits. 2021. | `related-new` | Hoot's continuation strategy | [link](https://lists.gnu.org/archive/html/guile-commits/2021-10/msg00010.html) |
| `vouillon2014jsoo` | Jér^ome Vouillon and Vincent Balat. *From Bytecode to JavaScript: the Js_of_ocaml Compiler*. Software: Practice and Experience. 2014. | `related-new` | related work: direct style with source maps | [doi:10.1002/spe.2187](https://doi.org/10.1002/spe.2187) |
| `jsoo_effects` | Ocsigen / js_of_ocaml developers. *Effect handlers (js_of_ocaml 6.4.1 manual)*. Software documentation. 2026. | `consulted` | assessment 2026-10-18 §D and *Sources* | [link](https://ocaml.org/p/js_of_ocaml/6.4.1/doc/effects.html) |
| `herrera2021state` | Julian Herrera. *State of Scheme to Javascript*. Blog post, call-with.cc. 2021. | `consulted` | read 2026-09-18 (`sources/web_lookups.md` §1) | [link](https://www.call-with.cc/post/state-of-scheme-to-javascript) |
| `racketscript` | Vishesh Yadav and Stephen Chang. *RacketScript: a Racket to JavaScript compiler*. Software. 2026. | `related-new` | appeared only in the day-one survey's results | [link](https://github.com/racketscript/racketscript) |

### Compiler techniques

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `waddell2005fixing` | Oscar Waddell, Dipanwita Sarkar and R. Kent Dybvig. *Fixing Letrec: A Faithful Yet Efficient Implementation of Scheme's Recursive Binding Construct*. Higher-Order and Symbolic Computation. 2005. | `adopted` | `letrec` as a core form; `src/core/scheme/macros.scm:80`, `expander.scm:999`; findings around line 1192; P4.1's simple and lambda classes, `src/compiler/ir.scm:1690` (items 15, 16) | [doi:10.1007/s10990-005-4878-3](https://doi.org/10.1007/s10990-005-4878-3) |
| `waddell1997fast` | Oscar Waddell and R. Kent Dybvig. *Fast and Effective Procedure Inlining*. Static Analysis, 4th International Symposium (SAS '97), LNCS 1302, pp. 35–52. 1997. | `recalled` | the name of `src/compiler/cp0.scm`, after Chez Scheme's pass (P5.1, 2026-12-06), which rewrites library procedures only | [doi:10.1007/BFb0032732](https://doi.org/10.1007/BFb0032732) |
| `ghuloum2009fixing` | Abdulaziz Ghuloum and R. Kent Dybvig. *Fixing Letrec (reloaded)*. Proceedings of the 2009 Workshop on Scheme and Functional Programming. 2009. | `related-new` | cited by Guile's `fix-letrec` pass; its partition into strongly connected components is what P4.1 built for lambdas, without having read it; cited at `src/compiler/ir.scm:1692` since 2026-12-08 (item 16) | [link](https://legacy.cs.indiana.edu/~dyb/pubs/letrec-reloaded-abstract.html) |
| `guile-tree-il-fix` | . *GNU Guile Reference Manual: Tree-IL (the texttt<fix> node)*. | `recalled` | "Guile's `<fix>` node", 2026-09-19 | [link](https://www.gnu.org/software/guile/manual/html_node/Tree_002dIL.html) |
| `adams2008efficient` | Michael D. Adams and R. Kent Dybvig. *Efficient Nondestructive Equality Checking for Trees and Graphs*. Proceedings of the 13th ACM SIGPLAN International Conference on Functional Programming (ICFP '08). 2008. | `adopted` | `equal?`, `src/core/scheme/equality.scm:6`; the printer; task 117 | [doi:10.1145/1411204.1411230](https://doi.org/10.1145/1411204.1411230) |
| `johnsson1985lambda` | Thomas Johnsson. *Lambda Lifting: Transforming Programs to Recursive Equations*. Functional Programming Languages and Computer Architecture (FPCA 1985). 1985. | `related-new` | the name "lambda lifting"; what `lift.scm` builds is flat closures from factories | [doi:10.1007/3-540-15975-4_37](https://doi.org/10.1007/3-540-15975-4_37) |
| `cardelli1984compiling` | Luca Cardelli. *Compiling a Functional Language*. Proceedings of the 1984 ACM Symposium on LISP and Functional Programming (LFP '84). 1984. | `related-new` | flat closures, closer to what `lift.scm` builds | [doi:10.1145/800055.802037](https://doi.org/10.1145/800055.802037) |
| `flanagan1993essence` | Cormac Flanagan et al. *The Essence of Compiling with Continuations*. Proceedings of the ACM SIGPLAN 1993 Conference on Programming Language Design and Implementation (PLDI '93). 1993. | `rejected` | ANF, from the original Stage 2b plan; walked back by R16 | [doi:10.1145/155090.155113](https://doi.org/10.1145/155090.155113) |
| `kranz1986orbit` | David Kranz et al. *ORBIT: An Optimizing Compiler for Scheme*. Proceedings of the 1986 SIGPLAN Symposium on Compiler Construction. 1986. | `related-new` | assignment conversion (phase 3 of 9); the standard source | [doi:10.1145/12276.13333](https://doi.org/10.1145/12276.13333) |
| `dybvig1987three` | R. Kent Dybvig. *Three Implementation Models for Scheme*. University of North Carolina at Chapel Hill. 1987. | `adopted` | P7.2's locals in slots, a reference compiled to a depth and a slot (§3.5), named by the optimizer plan's §G2 (`src/core/interpreter/environment.js`, which does not cite it); assignment conversion (§4.5) and flat closures (§4.4); gives R14's own reason | [link](https://techreports.cs.unc.edu/papers/87-011.pdf) |
| `petrofsky2001letrecsyntax` | Al Petrofsky and Oleg Kiselyov. *Implementing letrec-syntax using only let-syntax and syntax-rules*. Usenet thread, comp.lang.scheme. 2001. | `rejected` | the list-based `letrec` once in `macros.scm` (by Kiselyov in this thread, credited to Petrofsky in the code); removed | [link](https://groups.google.com/g/comp.lang.scheme/c/FB1HgUx5d2s) |
| `miller-r5rs-pitfalls` | Scott G. Miller. *r5rs_pitfall.scm: R5RS Pitfalls Test Suite*. SISC project. | `adopted` | `tests/core/scheme/r7rs-pitfalls.scm`; pitfall 8.1 (Petrofsky) | [link](https://www.sisc-scheme.org/r5rs_pitfall.php) |
| `scheme-surveys-petrofsky-let` | . *Petrofsky let*. Scheme Surveys. | `consulted` | source of a pitfall; see the entry's note | [link](https://docs.scheme.org/surveys/petrofsky-let/) |
| `reynolds1972definitional` | John C. Reynolds. *Definitional Interpreters for Higher-Order Programming Languages*. Proceedings of the ACM Annual Conference (ACM '72). 1972. | `recalled` | defunctionalization, `docs/continuation_implementation_techniques.md` | [doi:10.1145/800194.805852](https://doi.org/10.1145/800194.805852) |
| `reynolds1998definitional` | John C. Reynolds. *Definitional Interpreters for Higher-Order Programming Languages*. Higher-Order and Symbolic Computation. 1998. | `recalled` | the HOSC reprint of the above | [doi:10.1023/A:1010027404223](https://doi.org/10.1023/A:1010027404223) |
| `tarjan1972depth` | Robert Tarjan. *Depth-First Search and Linear Graph Algorithms*. SIAM Journal on Computing 1(2):146–160. 1972. | `adopted` | P4.1's `strongly-connected-components`, `src/compiler/ir.scm:2023` (cited there) | [doi:10.1137/0201010](https://doi.org/10.1137/0201010) |
| `ashley1994efficient` | J. Michael Ashley and R. Kent Dybvig. *An Efficient Implementation of Multiple Return Values in Scheme*. Proceedings of the 1994 ACM Conference on LISP and Functional Programming (LFP '94), pp. 140–149. 1994. | `adapted` | P4.2: `call-with-values` of lambdas run in place (§3.1), `src/compiler/ir.scm:1081-1150`, uncited there; its value registers (§3.2–3.3) not built (`CHANGES.md:19583`) | [doi:10.1145/182409.156784](https://doi.org/10.1145/182409.156784) |
| `clinger2006rapid` | William D. Clinger. *Rapid Case Dispatch in Scheme*. Proceedings of the 2006 Scheme and Functional Programming Workshop, pp. 63–68. 2006. | `adapted` | P2.4's case dispatch, `src/compiler/emit.scm:1774`, uncited there: a `switch` on a code point or integer, and for many symbols a map to a clause index, then a `switch` | [link](https://www.schemeworkshop.org/2006/07-clinger.pdf) |
| `fluet2001contification` | Matthew Fluet and Stephen Weeks. *Contification Using Dominators*. Proceedings of the Sixth ACM SIGPLAN International Conference on Functional Programming (ICFP '01), pp. 2–13. 2001. | `rejected` | P6.1, closed at its gate (R216) | [doi:10.1145/507635.507639](https://doi.org/10.1145/507635.507639) |
| `maranget2008compiling` | Luc Maranget. *Compiling Pattern Matching to Good Decision Trees*. Proceedings of the 2008 ACM SIGPLAN Workshop on ML (ML '08), pp. 35–46. 2008. | `rejected` | P4.4's decision trees for `match`, measured by hand and not built (R209) | [doi:10.1145/1411304.1411311](https://doi.org/10.1145/1411304.1411311) |
| `bour2021tmc` | Frédéric Bour, Basile Clément and Gabriel Scherer. *Tail Modulo Cons*. JFLA 2021 – Journées Francophones des Langages Applicatifs. 2021. | `rejected` | P6.3, closed at its gate (R220); task 185's tail-filling `map`, not kept (R223); item 17 | [link](https://inria.hal.science/hal-03146495) |
| `allain2025tmc` | Clément Allain, Frédéric Bour, Basile Clément, François Pottier and Gabriel Scherer. *Tail Modulo Cons, OCaml, and Relational Separation Logic*. Proceedings of the ACM on Programming Languages 9(POPL):2337–2363. 2025. | `related-new` | the peer-reviewed successor of the above | [doi:10.1145/3704915](https://doi.org/10.1145/3704915) |
| `leijen2023trmc` | Daan Leijen and Anton Lorenzen. *Tail Recursion Modulo Context: An Equational Approach*. Proceedings of the ACM on Programming Languages 7(POPL):1152–1181. 2023. | `related-new` | the same transformation for any context; its extended version is the JFP paper on the subject (item 17) | [doi:10.1145/3571233](https://doi.org/10.1145/3571233) |
| `appel1992compiling` | Andrew W. Appel. *Compiling with Continuations*. Cambridge University Press. 1992. | `recalled` | the optimizer plan's §5, as the origin of "Full CPS Conversion / Cheney on the M.T.A."; right for CPS only (item 20) | [doi:10.1017/CBO9780511609619](https://doi.org/10.1017/CBO9780511609619) |
| `wright1998polymorphic` | Andrew K. Wright and Suresh Jagannathan. *Polymorphic Splitting: An Effective Polyvariant Flow Analysis*. ACM Transactions on Programming Languages and Systems 20(1):166–207. 1998. | `recalled` | the optimizer plan's §5, row "Whole-Program 0CFA/kCFA Monomorphization" (item 21) | [doi:10.1145/271510.271523](https://doi.org/10.1145/271510.271523) |
| `siskind1999flow` | Jeffrey Mark Siskind. *Flow-Directed Lightweight Closure Conversion*. NEC Research Institute, Technical Report 99-190R. 1999. | `recalled` | "Stalin" in the same row (item 21) | [link](https://engineering.purdue.edu/~qobi/papers/fdlcc.pdf) |
| `shivers1991cfa` | Olin Shivers. *Control-Flow Analysis of Higher-Order Languages, or Taming Lambda*. Carnegie Mellon University (PhD thesis, CMU-CS-91-145). 1991. | `related-new` | the origin of 0CFA/k-CFA, which the same row names (item 21) | [link](https://khoury.northeastern.edu/~shivers/papers/diss.pdf) |
| `vardoulakis2011pushdown` | Dimitrios Vardoulakis and Olin Shivers. *Pushdown Flow Analysis of First-Class Control*. Proceedings of the 16th ACM SIGPLAN International Conference on Functional Programming (ICFP '11), pp. 69–80. 2011. | `related-new` | the nearest prior work for P6.2's escape regions ([novelty.md](novelty.md) §11): its §2.2 names not copying the stack for a continuation that does not escape upward as an application, without a compiler that does it | [doi:10.1145/2034773.2034785](https://doi.org/10.1145/2034773.2034785) |
| `dybvig1990variable` | R. Kent Dybvig and Robert Hieb. *A New Approach to Procedures with Variable Arity*. Lisp and Symbolic Computation 3(3):229–244. 1990. | `related-new` | the ancestor of `case-lambda` (its form is written `lambda*`); beside P4.3's compiled `case-lambda`, measured and not built (R207) | [doi:10.1007/BF01806099](https://doi.org/10.1007/BF01806099) |

### Macros, hygiene and macro debugging

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `kohlbecker1986hygienic` | Eugene E. Kohlbecker et al. *Hygienic Macro Expansion*. Proceedings of the 1986 ACM Conference on LISP and Functional Programming (LFP '86). 1986. | `consulted` | `docs/hygiene.md`; findings around line 1081 (2026-09-19) | [doi:10.1145/319838.319859](https://doi.org/10.1145/319838.319859) |
| `clinger1991macros` | William D. Clinger and Jonathan Rees. *Macros That Work*. Conference Record of the 18th Annual ACM Symposium on Principles of Programming Languages (POPL '91). 1991. | `consulted` | findings around line 1081 (2026-09-19) | [doi:10.1145/99583.99607](https://doi.org/10.1145/99583.99607) |
| `clinger1991hygienic` | William D. Clinger. *Hygienic Macros Through Explicit Renaming*. ACM SIGPLAN Lisp Pointers. 1991. | `adopted` | `er-macro-transformer`: `src/core/scheme/explicit_renaming.scm:3` | [doi:10.1145/1317265.1317269](https://doi.org/10.1145/1317265.1317269) |
| `dybvig1993syntactic` | R. Kent Dybvig, Robert Hieb and Carl Bruggeman. *Syntactic Abstraction in Scheme*. Lisp and Symbolic Computation. 1993. | `adopted` | marks: `syntax_object.js:4`, `syntax_rules.scm:7`; `docs/hygiene.md` | [doi:10.1007/BF01806308](https://doi.org/10.1007/BF01806308) |
| `hieb1992syntactic` | Robert Hieb, R. Kent Dybvig and Carl Bruggeman. *Syntactic Abstraction in Scheme*. Indiana University Computer Science Department. 1992. | `related-new` | the 1992 technical report version of the above | [link](https://scholarworks.iu.edu/dspace/items/d5457450-8b23-43d8-94aa-5d239650fb02) |
| `flatt2016binding` | Matthew Flatt. *Binding as Sets of Scopes*. Proceedings of the 43rd Annual ACM SIGPLAN-SIGACT Symposium on Principles of Programming Languages (POPL '16). 2016. | `adopted` | scope sets and subset resolution; `docs/hygiene.md` | [doi:10.1145/2837614.2837620](https://doi.org/10.1145/2837614.2837620) |
| `culpepper2007debugging` | Ryan Culpepper and Matthias Felleisen. *Debugging Macros*. Proceedings of the 6th International Conference on Generative Programming and Component Engineering (GPCE '07). 2007. | `related-new` | the macro stepper's paper | [doi:10.1145/1289971.1289994](https://doi.org/10.1145/1289971.1289994) |
| `culpepper2010debugging` | Ryan Culpepper and Matthias Felleisen. *Debugging Hygienic Macros*. Science of Computer Programming. 2010. | `related-new` | the journal version | [doi:10.1016/j.scico.2009.06.001](https://doi.org/10.1016/j.scico.2009.06.001) |
| `racket-macro-debugger` | Ryan Culpepper. *Macro Debugger: Inspecting Macro Expansion*. | `consulted` | read 2026-10-08 (`sources/web_lookups.md` §5); findings around line 3947 | [link](https://docs.racket-lang.org/macro-debugger/) |
| `culpepper2006macrostepper` | Ryan Culpepper. *The Macro Stepper*. User manual for the DrScheme macro stepper. 2006. | `consulted` | read 2026-10-08 | [link](https://www.ccs.neu.edu/home/ryanc/macro-stepper/macro-stepper.html) |
| `isaac2026guilemacros` | Arun Isaac. *Expanding Guile macros one step at a time*. Blog post, systemreboot.net. 2026. | `consulted` | read 2026-10-08 | [link](https://systemreboot.net/post/expanding-guile-macros-one-step-at-a-time) |

### Dynamic-language VMs and the JavaScript engine

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `chevalierboisvert2015simple` | Maxime Chevalier-Boisvert and Marc Feeley. *Simple and Effective Type Check Removal through Lazy Basic Block Versioning*. 29th European Conference on Object-Oriented Programming (ECOOP 2015). 2015. | `rejected` | assessment 2026-10-18 §C | [doi:10.4230/LIPIcs.ECOOP.2015.101](https://doi.org/10.4230/LIPIcs.ECOOP.2015.101) |
| `chevalierboisvert2016interprocedural` | Maxime Chevalier-Boisvert and Marc Feeley. *Interprocedural Type Specialization of JavaScript Programs Without Type Analysis*. 30th European Conference on Object-Oriented Programming (ECOOP 2016). 2016. | `rejected` | assessment 2026-10-18 §C (cited there by its arXiv preprint) | [doi:10.4230/LIPIcs.ECOOP.2016.7](https://doi.org/10.4230/LIPIcs.ECOOP.2016.7) |
| `chevalierboisvert2015arxiv` | Maxime Chevalier-Boisvert and Marc Feeley. *Interprocedural Type Specialization of JavaScript Programs Without Type Analysis*. 2015. | `consulted` | the preprint the assessment links | [link](https://arxiv.org/abs/1511.02956) |
| `saleil2014code` | Baptiste Saleil and Marc Feeley. *Code Versioning and Extremely Lazy Compilation of Scheme*. Proceedings of the 2014 Scheme and Functional Programming Workshop. 2014. | `rejected` | assessment 2026-10-18 §C | [link](https://www.schemeworkshop.org/2014/papers/Saleil2014.pdf) |
| `saleil2015type` | Baptiste Saleil and Marc Feeley. *Type Check Removal Using Lazy Interprocedural Code Versioning*. Proceedings of the 2015 Scheme and Functional Programming Workshop. 2015. | `rejected` | assessment 2026-10-18 §C and *Sources* | [link](https://www.schemeworkshop.org/2015/sfpw4-2015-saleil-feeley.pdf) |
| `saleil2017interprocedural` | Baptiste Saleil and Marc Feeley. *Interprocedural Specialization of Higher-Order Dynamic Languages Without Static Analysis*. 31st European Conference on Object-Oriented Programming (ECOOP 2017). 2017. | `related-new` | the peer-reviewed version of the above | [doi:10.4230/LIPIcs.ECOOP.2017.23](https://doi.org/10.4230/LIPIcs.ECOOP.2017.23) |
| `melancon2024static` | Olivier Melanccon, Marc Feeley and Manuel Serrano. *Static Basic Block Versioning*. 38th European Conference on Object-Oriented Programming (ECOOP 2024). 2024. | `rejected` | assessment 2026-10-18 §C | [doi:10.4230/LIPIcs.ECOOP.2024.28](https://doi.org/10.4230/LIPIcs.ECOOP.2024.28) |
| `feeley1987closures` | Marc Feeley and Guy Lapalme. *Using Closures for Code Generation*. Computer Languages 12(1):47–66. 1987. | `rejected` | assessment 2026-10-18 §F; task 125, deferred; P7.2's closure-threaded interpreter, not built: after P7.2's three steps a profile showed the trampoline's dispatch, which closures would keep (optimizer plan §6, P7.2) | [doi:10.1016/0096-0551(87)90012-9](https://doi.org/10.1016/0096-0551(87)90012-9) |
| `wurthinger2012self` | Thomas Würthinger et al. *Self-Optimizing AST Interpreters*. Proceedings of the 8th Symposium on Dynamic Languages (DLS '12). 2012. | `consulted` | assessment 2026-10-18 §F; task 125, deferred | [doi:10.1145/2384577.2384587](https://doi.org/10.1145/2384577.2384587) |
| `humer2014dsl` | Christian Humer et al. *A Domain-Specific Language for Building Self-Optimizing AST Interpreters*. Proceedings of the 2014 International Conference on Generative Programming: Concepts and Experiences (GPCE '14). 2014. | `consulted` | the source the assessment used for the above | [doi:10.1145/2658761.2658776](https://doi.org/10.1145/2658761.2658776) |
| `v8-cl-2680313002` | jarin@chromium.org. *Count closures using the feedback vector cell map, specialize if count==1*. V8 code review 2680313002; V8 commit 36ed494784706c3c573c7d5fdd61d93a33dcb91a, commit position 43108 on master. 2017. | `consulted` | function context specialization; task 137, R163 | [link](https://codereview.chromium.org/2680313002) |
| `v8-2017-ignition-turbofan` | The V8 team. *Launching Ignition and TurboFan*. V8 blog. 2017. | `related-new` | V8's tiers, for a paper's background | [link](https://v8.dev/blog/launching-ignition-and-turbofan) |
| `swirski2021sparkplug` | Leszek Swirski. *Sparkplug –- a non-optimizing JavaScript compiler*. V8 blog. 2021. | `related-new` | the same | [link](https://v8.dev/blog/sparkplug) |
| `verwaest2023maglev` | Toon Verwaest et al. *Maglev – V8's Fastest Optimizing JIT*. V8 blog. 2023. | `related-new` | the same | [link](https://v8.dev/blog/maglev) |
| `mercadier2025sea` | Darius Mercadier. *Land ahoy: leaving the Sea of Nodes*. V8 blog. 2025. | `related-new` | the same | [link](https://v8.dev/blog/leaving-the-sea-of-nodes) |
| `swirski2019codecaching` | Leszek Swirski. *Code caching for JavaScript developers*. V8 blog. 2019. | `related-new` | V8's code cache, for start-up | [link](https://v8.dev/blog/code-caching-for-devs) |
| `nodejs2022v1880` | Ruy Adorno. *Node v18.8.0 (Current)*. Node.js release blog. 2022. | `consulted` | assessment 2026-10-18 §G (start-up snapshots, not adopted) | [link](https://nodejs.org/en/blog/release/v18.8.0) |
| `nodejs-cli-snapshot` | . *Node.js Command-line API: texttt–build-snapshot, texttt–build-snapshot-config, texttt–snapshot-blob*. | `consulted` | the same | [link](https://nodejs.org/api/cli.html) |
| `holzle1992debugging` | Urs Hölzle, Craig Chambers and David Ungar. *Debugging Optimized Code with Dynamic Deoptimization*. Proceedings of the ACM SIGPLAN 1992 Conference on Programming Language Design and Implementation (PLDI '92). 1992. | `related-new` | deoptimization for debugging, beside running a debugged procedure as its closure | [doi:10.1145/143095.143114](https://doi.org/10.1145/143095.143114) |

### Benchmarks

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `gabriel1985performance` | Richard P. Gabriel. *Performance and Evaluation of Lisp Systems*. MIT Press. 1985. | `consulted` | the suite's lineage | [doi:10.7551/mitpress/5298.001.0001](https://doi.org/10.7551/mitpress/5298.001.0001) |
| `ecraven-r7rs-benchmarks` | ecraven. *r7rs-benchmarks: Benchmarks for various Scheme implementations*. GitHub repository. | `adopted` | `benchmarks/r7rs/`, pinned at `85f6acdc`; R20, R22, R25 | [link](https://github.com/ecraven/r7rs-benchmarks) |
| `larceny` | William D. Clinger and others. *The Larceny Project*. Software. | `consulted` | the suite's lineage | [link](https://larcenists.github.io/) |
| `clinger1994lambda` | William D. Clinger and Lars Thomas Hansen. *Lambda, the Ultimate Label, or a Simple Optimizing Compiler for Scheme*. Proceedings of the 1994 ACM Conference on LISP and Functional Programming (LFP '94). 1994. | `related-new` | Larceny's implementation paper | [doi:10.1145/182409.156786](https://doi.org/10.1145/182409.156786) |
| `fleming1986lie` | Philip J. Fleming and John J. Wallace. *How Not to Lie with Statistics: The Correct Way to Summarize Benchmark Results*. Communications of the ACM 29(3):218–221. 1986. | `recalled` | why the stocktakes summarize per-program ratios by their geometric mean, 2026-12-08 | [doi:10.1145/5666.5673](https://doi.org/10.1145/5666.5673) |
| `smith1988single` | James E. Smith. *Characterizing Computer Performance with a Single Number*. Communications of the ACM 31(10):1202–1206. 1988. | `recalled` | the case for total time over a geometric mean, 2026-12-08 | [doi:10.1145/63039.63043](https://doi.org/10.1145/63039.63043) |

### Implementations measured or compared against

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `gambit` | Marc Feeley. *Gambit Scheme*. Software. 2026. | `compared` | stocktake columns `gsi`, `gsc`, `gsc -target js`; closed-unit precedent (`block`) | [link](https://github.com/gambit/gambit) |
| `biwascheme` | Yutaka Hara. *BiwaScheme: a Scheme interpreter written in JavaScript*. Software, version 0.8.3. 2025. | `compared` | stocktake column (0.7.5); size comparison | [link](https://github.com/biwascheme/biwascheme) |
| `lips` | Jakub T. Jankiewicz. *LIPS: Scheme based powerful Lisp interpreter in JavaScript*. Software, version 1.0.0-beta.23.1. 2026. | `compared` | stocktake column (1.0.0-beta.23.1) | [link](https://github.com/jcubic/lips) |
| `feeley1990parallel` | Marc Feeley and James S. Miller. *A Parallel Virtual Machine for Efficient Scheme Compilation*. Proceedings of the 1990 ACM Conference on LISP and Functional Programming (LFP '90). 1990. | `related-new` | Gambit's canonical paper; its machine is the PVM, the GVM's predecessor | [doi:10.1145/91556.91606](https://doi.org/10.1145/91556.91606) |
| `chezscheme` | R. Kent Dybvig and others. *Chez Scheme*. Software, version 10.4.1 used. | `compared` | stocktake columns (Chez and Petite, 10.4.1); closed-unit precedent | [link](https://cisco.github.io/ChezScheme/) |
| `chez-csug-cp0` | R. Kent Dybvig. *Chez Scheme Version 10 User's Guide, Section 12.6: Compiler Controls*. Cisco Systems. | `related-new` | `cp0`'s controls; `enable-cross-library-optimization`, the closer precedent for the optimizer plan's cross-library summaries (§E2; item 19) | [link](https://cisco.github.io/ChezScheme/csug/system.html) |
| `chez-release-notes-v10` | Cisco Systems. *Chez Scheme Version 10.0 Release Notes, Section 2.4: Compiler improvements (10.0.0)*. 2024. | `related-new` | Chez's local unboxing of floating-point operations, prior art for raw doubles ([novelty.md](novelty.md) §14); the stable copy of the 9.9.9 notes' §2.3 | [link](https://cisco.github.io/ChezScheme/release_notes/v10.0/release_notes.html) |
| `dybvig2006development` | R. Kent Dybvig. *The Development of Chez Scheme*. Proceedings of the 11th ACM SIGPLAN International Conference on Functional Programming (ICFP '06). 2006. | `related-new` | Chez Scheme's canonical paper | [doi:10.1145/1159803.1159805](https://doi.org/10.1145/1159803.1159805) |
| `racket` | PLT. *Racket*. Software, version 8.6 [cs] used. | `compared` | stocktake columns (Racket CS 8.6, three modes); closed-unit precedent | [link](https://racket-lang.org/) |
| `flatt2019rebuilding` | Matthew Flatt et al. *Rebuilding Racket on Chez Scheme (Experience Report)*. Proceedings of the ACM on Programming Languages 3(ICFP), article 78. 2019. | `rejected` | Racket CS's canonical paper; the optimizer plan's reference for P5.2's cross-library summaries, not built (R214; item 19) | [doi:10.1145/3341642](https://doi.org/10.1145/3341642) |
| `chibi` | Alex Shinn. *Chibi-Scheme*. Software, version 0.12.0 ``magnesium'' used. | `compared` | stocktake column (0.12.0); its R7RS tests in `npm test`; macro-phase precedent | [link](https://github.com/ashinn/chibi-scheme) |
| `guile` | GNU Project. *GNU Guile*. Software, version 3.0.11 used. | `compared` | stocktake column (3.0.11); macro-phase precedent; declarative modules | [link](https://www.gnu.org/software/guile/) |
| `kawa` | Per Bothner. *Kawa*. Software, version 3.1.1 used (on OpenJDK 26.0.1). | `compared` | stocktake column (3.1.1, `--full-tailcalls`) | [link](https://www.gnu.org/software/kawa/) |
| `bothner1998kawa` | Per Bothner. *Kawa: Compiling Dynamic Languages to the Java VM*. Proceedings of the USENIX 1998 Annual Technical Conference, FREENIX Track. 1998. | `related-new` | Kawa's canonical paper | [link](https://static.usenix.org/publications/library/proceedings/usenix98/freenix/bothner.pdf) |
| `chicken` | The CHICKEN Team. *CHICKEN Scheme*. Software; not run by Scheme-JS. | `recalled` | never run; Spock's host | [link](https://call-cc.org/) |
| `gauche` | Shiro Kawai. *Gauche*. Software; not run by Scheme-JS. | `recalled` | macro-phase precedent only; never run | [link](https://practical-scheme.net/gauche/) |

### Standards and specifications

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `rossberg2025wasm3` | Andreas Rossberg. *Wasm 3.0 Completed*. WebAssembly.org news. 2025. | `consulted` | the WebAssembly decision | [link](https://webassembly.org/news/2025-09-17-wasm-3.0/) |
| `wasm_stackswitching` | WebAssembly Community Group. *Stack Switching proposal for WebAssembly*. Proposal repository (champions Francis McCabe and Sam Lindley). 2026. | `consulted` | the WebAssembly decision; revisit condition | [link](https://github.com/WebAssembly/stack-switching) |
| `wasm_jspi` | WebAssembly Community Group. *JavaScript Promise Integration (JSPI) proposal*. Proposal repository (champion Francis McCabe). 2026. | `consulted` | assessment 2026-10-18 §D | [link](https://github.com/WebAssembly/js-promise-integration) |
| `wasm_gc` | WebAssembly Community Group. *Garbage Collection proposal for WebAssembly*. Proposal repository (champion Andreas Rossberg); finished, in Wasm 3.0. 2024. | `consulted` | the WebAssembly decision | [link](https://github.com/WebAssembly/gc) |
| `wasm_tailcall` | WebAssembly Community Group. *Tail Call proposal for WebAssembly*. Proposal repository (champion Andreas Rossberg); finished, in Wasm 3.0. 2024. | `consulted` | the WebAssembly decision | [link](https://github.com/WebAssembly/tail-call) |
| `r7rs` | . *Revised$^7$ Report on the Algorithmic Language Scheme*. Scheme Working Group 1. 2013. | `adopted` | normative throughout | [link](https://small.r7rs.org/attachment/r7rs.pdf) |
| `r7rs-errata-corrected` | . *Revised$^7$ Report on the Algorithmic Language Scheme (errata corrected)*. Unofficial errata-corrected edition. 2021. | `adopted` | `docs/r7rs-small errata-corrected.pdf` | [link](https://standards.scheme.org/unofficial/errata-corrected-r7rs.pdf) |
| `ecma426` | Ecma International. *ECMA-426: Source map format specification*. Ecma International, TC39-TG4. 2024. | `adopted` | `src/compiler/sourcemap.scm` | [link](https://ecma-international.org/publications-and-standards/standards/ecma-426/) |
| `tc39-scopes-proposal` | Holger Benl and Simon Zünd. *Proposal for adding information about scopes and their bindings to source maps*. TC39-TG4 proposal, stage 3. | `adopted` | `src/compiler/sourcemap.scm:237`, `scopes.scm:4`; the format written has since changed (see the entry) | [link](https://github.com/tc39/ecma426/blob/main/proposals/scopes.md) |
| `chromedevtools-scopes-codec` | Chrome DevTools. *source-map-scopes-codec*. GitHub repository. | `consulted` | read 2026-10-08 | [link](https://github.com/ChromeDevTools/source-map-scopes-codec) |
| `saboff2016ptc` | Michael Saboff (with Saam Barati). *ECMAScript 6 Proper Tail Calls in WebKit*. WebKit blog. 2016. | `related-new` | the source for JavaScriptCore having ES2015 proper tail calls (paper 1 §2, post 2) | [link](https://webkit.org/blog/6240/ecmascript-6-proper-tail-calls-in-webkit/) |
| `v8team2016modern` | The V8 team. *ES2015, ES2016, and beyond*. V8 blog. 2016. | `related-new` | V8 implemented proper tail calls and did not ship them, for the debugger's sake | [link](https://v8.dev/blog/modern-javascript) |
| `tc39_ptcsyntax` | Brian Terlson and Eric Faust. *Updates to Tail Calls to include an explicit syntactic opt-in*. TC39 proposal, inactive (abandoned). 2016. | `related-new` | why the other engines stopped: the proposed opt-in was abandoned | [link](https://github.com/tc39/proposal-ptc-syntax) |
| `compattable_es6` | Juriy Zaytsev, Leon Arnott and Denis Pushkarev. *ECMAScript 6 compatibility table*. Web page, read 2026-12-08. | `related-new` | the current status by engine: Safari and iOS pass, Chrome, Edge, Firefox, Node and Deno do not | [link](https://compat-table.github.io/compat-table/es6/) |

### SRFIs

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `srfi1` | Olin Shivers. *SRFI 1: List Library*. Scheme Requests for Implementation. 1999. | `adopted` | implemented in full | [link](https://srfi.schemers.org/srfi-1/srfi-1.html) |
| `srfi2` | Oleg Kiselyov. *SRFI 2: AND-LET\*: an AND with local bindings, a guarded LET\* special form*. Scheme Requests for Implementation. 1999. | `adopted` | implemented, `src/extras/scheme/2.sld` (2026-12-03); `and-let*` in the project's Scheme | [link](https://srfi.schemers.org/srfi-2/srfi-2.html) |
| `srfi13` | Olin Shivers. *SRFI 13: String Libraries*. Scheme Requests for Implementation. 2000. | `consulted` | corpus (decline studies) | [link](https://srfi.schemers.org/srfi-13/srfi-13.html) |
| `srfi14` | Olin Shivers. *SRFI 14: Character-set Library*. Scheme Requests for Implementation. 2000. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-14/srfi-14.html) |
| `srfi22` | Martin Gasbichler and Michael Sperber. *SRFI 22: Running Scheme Scripts on Unix*. Scheme Requests for Implementation. 2002. | `consulted` | referred to in the source | [link](https://srfi.schemers.org/srfi-22/srfi-22.html) |
| `srfi26` | Sebastian Egner. *SRFI 26: Notation for Specializing Parameters without Currying*. Scheme Requests for Implementation. 2002. | `adopted` | implemented, `src/extras/scheme/26.sld` (2026-12-03); `cut` and `cute` in the project's Scheme | [link](https://srfi.schemers.org/srfi-26/srfi-26.html) |
| `srfi35` | Richard Kelsey and Michael Sperber. *SRFI 35: Conditions*. Scheme Requests for Implementation. 2002. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-35/srfi-35.html) |
| `srfi39` | Marc Feeley. *SRFI 39: Parameter objects*. Scheme Requests for Implementation. 2003. | `consulted` | referred to in the source | [link](https://srfi.schemers.org/srfi-39/srfi-39.html) |
| `srfi41` | Philip L. Bewig. *SRFI 41: Streams*. Scheme Requests for Implementation. 2008. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-41/srfi-41.html) |
| `srfi45` | André van Tonder. *SRFI 45: Primitives for Expressing Iterative Lazy Algorithms*. Scheme Requests for Implementation. 2004. | `adopted` | P1.3: `delay-force` in bounded space, `src/core/scheme/lazy.scm:3,40` | [link](https://srfi.schemers.org/srfi-45/srfi-45.html) |
| `srfi48` | Ken Dickey. *SRFI 48: Intermediate Format Strings*. Scheme Requests for Implementation. 2004. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-48/srfi-48.html) |
| `srfi60` | Aubrey Jaffer. *SRFI 60: Integers as Bits*. Scheme Requests for Implementation. 2005. | `consulted` | other Schemes' glue for the `sjscompiler` benchmark, `benchmarks/r7rs/sjscompiler/make.scm:542` | [link](https://srfi.schemers.org/srfi-60/srfi-60.html) |
| `srfi64` | Per Bothner. *SRFI 64: A Scheme API for test suites*. Scheme Requests for Implementation. 2006. | `consulted` | corpus test framework | [link](https://srfi.schemers.org/srfi-64/srfi-64.html) |
| `srfi69` | Panu Kalliokoski. *SRFI 69: Basic hash tables*. Scheme Requests for Implementation. 2005. | `consulted` | referred to in the source | [link](https://srfi.schemers.org/srfi-69/srfi-69.html) |
| `srfi113` | John Cowan. *SRFI 113: Sets and bags*. Scheme Requests for Implementation. 2014. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-113/srfi-113.html) |
| `srfi121` | Shiro Kawai, John Cowan and Thomas Gilray. *SRFI 121: Generators*. Scheme Requests for Implementation. 2019. | `consulted` | referred to in `bitwise.scm`; withdrawn, superseded by SRFI 158 | [link](https://srfi.schemers.org/srfi-121/srfi-121.html) |
| `srfi125` | John Cowan and Will Clinger. *SRFI 125: Intermediate hash tables*. Scheme Requests for Implementation. 2016. | `adopted` | implemented in full (task 15) | [link](https://srfi.schemers.org/srfi-125/srfi-125.html) |
| `srfi128` | John Cowan. *SRFI 128: Comparators (reduced)*. Scheme Requests for Implementation. 2016. | `adopted` | implemented in full (task 15) | [link](https://srfi.schemers.org/srfi-128/srfi-128.html) |
| `srfi130` | John Cowan. *SRFI 130: Cursor-based string library*. Scheme Requests for Implementation. 2016. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-130/srfi-130.html) |
| `srfi133` | John Cowan. *SRFI 133: Vector Library (R7RS-compatible)*. Scheme Requests for Implementation. 2016. | `adopted` | implemented, `src/extras/scheme/133.sld` (2026-12-03); `vector-fold` rewritten by `src/compiler/cp0.scm` | [link](https://srfi.schemers.org/srfi-133/srfi-133.html) |
| `srfi135` | William D. Clinger. *SRFI 135: Immutable Texts*. Scheme Requests for Implementation. 2016. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-135/srfi-135.html) |
| `srfi146` | Arthur A. Gleckler and Marc Nieper-Wißkirchen. *SRFI 146: Mappings*. Scheme Requests for Implementation. 2018. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-146/srfi-146.html) |
| `srfi151` | John Cowan. *SRFI 151: Bitwise Operations*. Scheme Requests for Implementation. 2017. | `adopted` | implemented in full; the compiler's liveness (task 80) | [link](https://srfi.schemers.org/srfi-151/srfi-151.html) |
| `srfi152` | John Cowan. *SRFI 152: String Library (reduced)*. Scheme Requests for Implementation. 2017. | `adopted` | implemented in full | [link](https://srfi.schemers.org/srfi-152/srfi-152.html) |
| `srfi158` | Shiro Kawai, John Cowan and Thomas Gilray. *SRFI 158: Generators and Accumulators*. Scheme Requests for Implementation. 2017. | `consulted` | corpus | [link](https://srfi.schemers.org/srfi-158/srfi-158.html) |
| `srfi241` | Marc Nieper-Wißkirchen. *SRFI 241: Match — Simple Pattern-Matching Syntax to Express Catamorphisms on Scheme Data*. Scheme Requests for Implementation. 2023. | `adopted` | implemented, `src/extras/scheme/241.sld` and `match.scm` (2026-12-03); P4.4's clause chain (R209) | [link](https://srfi.schemers.org/srfi-241/srfi-241.html) |

### Prior art for convention B, found while writing

| key | reference | tag | used for | link |
|---|---|---|---|---|
| `jsoo_tailcall` | Ocsigen / js_of_ocaml developers. *Tail calls (js_of_ocaml 6.4.1 manual)*. Software documentation. 2026. | `related-new` | bounded direct tail calls (`tc_depth`) | [link](https://ocaml.org/p/js_of_ocaml/6.4.1/tailcall.html) |
| `sekiguchi2001portable` | Tatsurou Sekiguchi, Takahiro Sakamoto and Akinori Yonezawa. *Portable Implementation of Continuation Operators in Imperative Languages by Exception Handling*. Advances in Exception Handling Techniques. 2001. | `related-new` | lazy native-stack capture by exceptions | [doi:10.1007/3-540-45407-1_14](https://doi.org/10.1007/3-540-45407-1_14) |
| `tao2001portable` | Wei Tao. *A Portable Mechanism for Thread Persistence and Migration*. University of Utah. 2001. | `related-new` | "shutdown" and "restart" versions | — |
| `schinz2001tail` | Michel Schinz and Martin Odersky. *Tail Call Elimination on the Java Virtual Machine*. Electronic Notes in Theoretical Computer Science. 2001. | `related-new` | bounded direct tail calls | [doi:10.1016/S1571-0661(05)80459-1](https://doi.org/10.1016/S1571-0661(05)80459-1) |
| `clinger1999strategies` | William D. Clinger, Anne H. Hartheimer and Eric M. Ost. *Implementation Strategies for First-Class Continuations*. Higher-Order and Symbolic Computation. 1999. | `related-new` | stack/heap strategies; Gambit-JS's capture | [doi:10.1023/A:1010016816429](https://doi.org/10.1023/A:1010016816429) |
| `hieb1990representing` | Robert Hieb, R. Kent Dybvig and Carl Bruggeman. *Representing Control in the Presence of First-Class Continuations*. Proceedings of the ACM SIGPLAN 1990 Conference on Programming Language Design and Implementation (PLDI '90). 1990. | `related-new` | segmented stacks, one-shot vs multi-shot | [doi:10.1145/93548.93554](https://doi.org/10.1145/93548.93554) |
| `bruggeman1996oneshot` | Carl Bruggeman, Oscar Waddell and R. Kent Dybvig. *Representing Control in the Presence of One-Shot Continuations*. Proceedings of the ACM SIGPLAN 1996 Conference on Programming Language Design and Implementation (PLDI '96). 1996. | `related-new` | one-shot continuations; cited by the optimizer plan for P6.2's escape-only `call/cc`, which it does not describe (item 18) | [doi:10.1145/249069.231395](https://doi.org/10.1145/249069.231395) |
| `flatt2020marks` | Matthew Flatt and R. Kent Dybvig. *Compiler and Runtime Support for Continuation Marks*. Proceedings of the 41st ACM SIGPLAN Conference on Programming Language Design and Implementation (PLDI '20). 2020. | `related-new` | continuation marks in Racket CS | [doi:10.1145/3385412.3385981](https://doi.org/10.1145/3385412.3385981) |
| `srinivasan2008kilim` | Sriram Srinivasan and Alan Mycroft. *Kilim: Isolation-Typed Actors for Java*. ECOOP 2008 – Object-Oriented Programming. 2008. | `related-new` | a flag tested after each call (JVM) | [doi:10.1007/978-3-540-70592-5_6](https://doi.org/10.1007/978-3-540-70592-5_6) |
| `stadler2009lazy` | Lukas Stadler et al. *Lazy Continuations for Java Virtual Machines*. Proceedings of the 7th International Conference on Principles and Practice of Programming in Java (PPPJ '09). 2009. | `related-new` | lazy continuations on the JVM | [doi:10.1145/1596655.1596679](https://doi.org/10.1145/1596655.1596679) |
| `elizarov2021kotlin` | Roman Elizarov et al. *Kotlin Coroutines: Design and Implementation*. Proceedings of the 2021 ACM SIGPLAN International Symposium on New Ideas, New Paradigms, and Reflections on Programming and Software (Onward! '21). 2021. | `related-new` | a sentinel returned through every frame; one-shot | [doi:10.1145/3486607.3486751](https://doi.org/10.1145/3486607.3486751) |
| `kotlin_keep_coroutines` | JetBrains. *KEEP: Coroutines (design document)*. Kotlin Evolution and Enhancement Process. 2026. | `related-new` | the same, design document | [link](https://github.com/Kotlin/KEEP/blob/master/proposals/coroutines.md) |
| `xie2021evidence` | Ningning Xie and Daan Leijen. *Generalized Evidence Passing for Effect Handlers: Efficient Compilation of Effect Handlers to C*. Proceedings of the ACM on Programming Languages. 2021. | `related-new` | a yielding flag bubbled through returns | [doi:10.1145/3473576](https://doi.org/10.1145/3473576) |
| `zakai2019asyncify` | Alon Zakai. *Pause and Resume WebAssembly with Binaryen's Asyncify*. Blog post. 2019. | `related-new` | Wasm instrumentation with a global state | [link](https://kripken.github.io/blog/wasm/2019/07/16/asyncify.html) |
| `luff2014suspensions` | Meredydd Luff. *Notes on Suspensions (Skulpt)*. Design document in the Skulpt repository, doc/suspensions.txt. 2014. | `related-new` | Skulpt: a Suspension returned through every frame | [link](https://github.com/skulpt/skulpt/blob/master/doc/suspensions.txt) |
| `pyret_running` | Pyret developers. *Running Code (Safely) – Pyret documentation, section 5.3*. Software documentation. 2026. | `related-new` | deep-stack migration on JavaScript | [link](https://pyret.org/docs/latest/s_running.html) |
| `vilk2014doppio` | John Vilk and Emery D. Berger. *Doppio: Breaking the Browser Language Barrier*. Proceedings of the 35th ACM SIGPLAN Conference on Programming Language Design and Implementation (PLDI '14). 2014. | `related-new` | a JVM in JavaScript with its own stack | [doi:10.1145/2594291.2594293](https://doi.org/10.1145/2594291.2594293) |
| `bierman2012pause` | Gavin Bierman et al. *Pause 'n' Play: Formalizing Asynchronous C#*. ECOOP 2012 – Object-Oriented Programming. 2012. | `related-new` | pausing JavaScript | [doi:10.1007/978-3-642-31057-7_12](https://doi.org/10.1007/978-3-642-31057-7_12) |
| `long_unwinder` | James Long. *unwinder: An implementation of continuations in JavaScript*. Software. 2016. | `related-new` | see the entry's note | [link](https://github.com/jlongster/unwinder) |

### Added 2026-11-07: model papers and posts for the drafts

All `related-new`. Their data comes from the exemplar study of 2026-11-06, which read each in full; the
entries' notes mark what is unconfirmed.

| key | reference |
|---|---|
| `barrett2017warmup` | Barrett, Bolz-Tereick, Killick, Mount and Tratt. *Virtual Machine Warmup Blows Hot and Cold*. OOPSLA 2017 (arXiv 1602.00602) |
| `marr2016fastyet` | Marr, Daloze and Mössenböck. *Cross-Language Compiler Benchmarking: Are We Fast Yet?* DLS 2016 |
| `serrano2025wasm` | Serrano and Findler. *A Snapshot of the Performance of Wasm Backends for Managed Languages*. MPLR 2025, [doi:10.1145/3759426.3760983](https://doi.org/10.1145/3759426.3760983) |
| `poirier2025falselead` | Poirier, Rohou and Serrano. *An Attempt to Catch Up with JIT Compilers: The False Lead of Optimizing Inline Caches*. Programming 10(1):6, 2025 |
| `paraskevopoulou2026proofs` | Paraskevopoulou. *Machine-Generated, Machine-Checked Proofs for a Verified Compiler (Experience Report)*. PACMPL 2026, [doi:10.1145/3828700](https://doi.org/10.1145/3828700) |
| `nikolov2025migrations` | Nikolov et al. *How is Google Using AI for Internal Code Migrations?* ICSE-SEIP 2025 (arXiv 2501.06972) |
| `carlini2026ccompiler` | Carlini. *Building a C Compiler with a Team of Parallel Claudes*. Anthropic, 2026, [link](https://www.anthropic.com/engineering/building-c-compiler) |
| `hashimoto2025ghostty` | Hashimoto. *Vibing a Non-Trivial Ghostty Feature*. 2025, [link](https://mitchellh.com/writing/non-trivial-vibing) |
| `egorov2018rust` | Egorov. *Maybe You Don't Need Rust and WASM to Speed Up Your JS*. 2018, [link](https://mrale.ph/blog/2018/02/03/maybe-you-dont-need-rust-to-speed-up-your-js.html) |
| `nystrom2015color` | Nystrom. *What Color is Your Function?* 2015, [link](https://journal.stuffwithstuff.com/2015/02/01/what-color-is-your-function/) |
