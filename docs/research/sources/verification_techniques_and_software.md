> Verification report for [../bibliography.md](../bibliography.md): compiler techniques, macros, VMs, benchmarks, specifications and software. Written on 2026-11-06 by a
> verification agent; its keys are those of [../references.bib](../references.bib), except that the
> dossier's references.bib keeps one entry per key where the two reports overlap. Its own references to
> "the dossier" mean the first drafts, since corrected.

# Reference verification, v2: compiler techniques, macros, VMs, benchmarks, specifications, software

Verified 2026-11-06. BibTeX for every row is in `v2.bib`, next to this file. Sources were Crossref
(ACM, Springer and Elsevier DOIs), DataCite (Dagstuhl DOIs), the papers themselves where a copy
was reachable (3imp, Orbit, Saleil 2014/2015, Kawa 1998, R7RS, Pettyjohn et al., Marshall), GitHub,
and authors' and publishers' pages. ACM DL, Springer and DBLP block automated fetches, so their
metadata came through Crossref. "Unconfirmed" means I did not find it, not that it is wrong.

Keys reuse the dossier's (`docs/research/influences.md`) except `dybvig1992syntactic`, renamed
`dybvig1993syntactic` (see item 11).

## Mismatches that matter, in order

1. **Petrofsky's list-based `letrec` is Oleg Kiselyov's, not Petrofsky's** (item 6). The
   `(let ((temp (list init ...))) ... (set! var (car temp)) (set! temp (cdr temp)) ...)` macro is
   `letrec^^`, posted by oleg@pobox.com (Oleg Kiselyov) on 21 May 2001. It appeared in the
   comp.lang.scheme thread that Al Petrofsky started, and Petrofsky's reply proposed a different
   version. The project credits Petrofsky in `src/core/scheme/macros.scm:62`,
   `docs/compiler_findings.md:1121,1186`, the dossier, and commit `cb772b5`, which links that same
   thread. Pitfall 8.1 is correctly credited to Petrofsky.
2. **Assignment conversion as "step 1" belongs to Marshall, not Pettyjohn et al.** (item 5). The
   full text of `docs/Continuations from Generalized Stack Inspection.pdf` never mentions
   assignment, boxes or `set!`. Its pipeline starts at ANF. The six-step list with "Assignment
   Conversion" first is in Marshall's *An Unexceptional Implementation of Continuations* (copy in
   `docs/`). R14 (`compiler_findings.md:396`) and the dossier's §3 table both say Pettyjohn. The
   standard sources are Orbit (Kranz et al. 1986, phase 3 of 9) and Dybvig's 1987 thesis §4.5. The
   thesis gives R14's own reason: a value copied into a continuation or closure stops being shared.
3. **Würthinger et al. 2012 appeared at DLS, not SPLASH** (item 19). It is in *Proceedings of the
   8th Symposium on Dynamic Languages* (DLS '12), co-located with SPLASH 2012 in Tucson. The
   earlier correction from DLS to SPLASH went the wrong way. Cite "DLS 2012 (at SPLASH 2012)".
4. **The ECOOP 2016 citation links to a different paper** (item 15). arXiv 1511.02956 is a
   10-page preprint that its comments say was submitted to CGO 2016. The ECOOP 2016 paper is LIPIcs
   56, 7:1–7:24, doi:10.4230/LIPIcs.ECOOP.2016.7. Both report 94.3% of type tests removed, so the
   assessment's "94%" holds.
5. **Dybvig, Hieb and Bruggeman is 1993, not 1992** (item 11). The article is *LASC* 5(4):295–326,
   cover-dated December 1993, and `hygiene.md` is right. `compiler_findings.md:1081` and the
   dossier (key `dybvig1992syntactic`, text "Dybvig et al. 1992") give the year of the Indiana
   technical report, TR355 (July 1992), whose author order is Hieb, Dybvig, Bruggeman.
6. **"Clinger and Rees (1991)" is not in `hygiene.md`'s reference list** (item 9).
   `compiler_findings.md:1081` says every system in that list completes resolution during
   expansion, and names Clinger and Rees. The list actually holds Clinger's *Hygienic Macros
   Through Explicit Renaming* (Lisp Pointers, sole author). *Macros That Work* (Clinger and Rees,
   POPL '91) is a different 1991 paper and is cited nowhere else. ACM's metadata for *Macros That
   Work* also drops Rees.
7. **The source-map scopes encoding has moved on since the project implemented it** (item 26).
   `sourcemap.scm` writes one `scopes` string with tags `A`–`G` (`A` for a source with none).
   - The proposal's draft spec (7 October 2026) splits this into a per-source `scopes` list
     (`null` for none) and a separate `ranges` field.
   - DevTools' codec v1.0.0 (28 September 2026) made the same split and removed the EMPTY tag.
     DevTools vendored codec 2.0.0 on 13 October 2026.
   - On 10 June 2026 DevTools enabled scopes by default and deleted the `use-source-map-scopes`
     experiment that `scopes.scm`'s header says is needed.
   - The project's format matched DevTools 146 (codec 0.7), but likely not a current Chrome.
     Check before a paper says DevTools shows the variables.
   - *Annotation, 2026-11-07:* checked, and fixed by task 144 (bibliography.md, correction 12). In
     Chrome 157 the Scope pane reads scopes only with the feature
     `DevToolsSourceMapScopesInSourcesPanel` on, which is off by default.
8. **The project's "lambda lifting" is not Johnsson's technique** (item 3). `lift.scm` hoists each
   nested lambda to a top-level *factory* over its free variables, and the factory still makes a
   closure. Johnsson's lambda lifting passes free variables as extra arguments at every call, so
   no closure remains. Johnsson is fine for the name. For what is actually built, flat closures
   (Cardelli 1984; Dybvig 1987 §4.4, "display closures") with boxed assigned variables (§4.5) fit
   better.
9. **Smaller items:**
   - The dossier quotes upstream as "based on the Gabriel benchmarks". It says "based on the
     Gabriel and Gambit benchmarks".
   - `CLAUDE.md` points at `docs/r7rs-small.pdf`, which does not exist. Only
     `docs/r7rs-small errata-corrected.pdf` does.
   - `docs/REFERENCES.md` labels the errata-corrected *PDF* link "HTML".
   - `bitwise.scm` cites SRFI 121, which was withdrawn in 2019 and superseded by SRFI 158. SRFI
     151's own text uses SRFI 121's sense, so this is defensible.

---

## 1. Compiler techniques

| Key | Verified citation | URL / DOI | Summary | Mismatch with the project | Conf. |
|---|---|---|---|---|---|
| `waddell2005fixing` | Oscar Waddell, Dipanwita Sarkar, R. Kent Dybvig. "Fixing Letrec: A Faithful Yet Efficient Implementation of Scheme's Recursive Binding Construct." *Higher-Order and Symbolic Computation* (HOSC) 18(3–4):299–326, Dec 2005. | doi:10.1007/s10990-005-4878-3 | Classifies `letrec` bindings (unreferenced, simple, lambda, complex) so that lambda bindings become a `fix` of directly callable procedures and only complex ones need assignment. It also detects invalid references cheaply. | None in `macros.scm:80`, `expander.scm:936` or `compiler_findings.md:1192` (all give 2005). Consider also citing the follow-up `ghuloum2009fixing`, "Fixing Letrec (reloaded)", Scheme Workshop 2009, pp. 57–65. Guile's pass cites both papers. | High |
| `guile-tree-il-fix` | GNU Guile Reference Manual, §Tree-IL: `<fix> src names gensyms vals body`. | https://www.gnu.org/software/guile/manual/html_node/Tree_002dIL.html; source `doc/ref/compiler.texi` | The manual describes `<fix>` as a `letrec` whose values are all lambdas that are never assigned, an optimization of `letrec` (and `let`). It does not cite a paper. The pass that produces it, `module/language/tree-il/fix-letrec.scm`, cites Waddell–Sarkar–Dybvig and Ghuloum–Dybvig. | "Guile's `<fix>` node is that analysis" is slightly loose. `<fix>` is the *result* node; the analysis is the `fix-letrec` pass, which follows both papers. | High |
| `adams2008efficient` | Michael D. Adams, R. Kent Dybvig. "Efficient Nondestructive Equality Checking for Trees and Graphs." *ICFP '08*, Victoria, BC, pp. 179–188, Sept 2008 (also SIGPLAN Notices 43(9)). | doi:10.1145/1411204.1411230 | `equal?` that terminates on cyclic data without mutating it. It compares as trees within a budget, then interleaves tree and union-find graph comparison, keeping the common acyclic case fast. | None (`equality.scm:6`, `printer.scm:55` say "ICFP 2008"). | High |
| `johnsson1985lambda` | Thomas Johnsson. "Lambda Lifting: Transforming Programs to Recursive Equations." In J.-P. Jouannaud (ed.), *Functional Programming Languages and Computer Architecture* (FPCA 1985), Nancy, Sept 1985, LNCS 201, pp. 190–203, Springer. | doi:10.1007/3-540-15975-4_37 | Removes free variables from local functions by adding them as parameters and passing them at every call, then floats the functions to top level as recursive equations. | Not cited in the code. It is canonical for the term, but see top mismatch 8: `lift.scm` builds factories that still close over values (flat closures), so `cardelli1984compiling` and `dybvig1987three` §4.4 describe the mechanism better. | High (bib); Medium (fit) |
| `flanagan1993essence` | Cormac Flanagan, Amr Sabry, Bruce F. Duba, Matthias Felleisen. "The Essence of Compiling with Continuations." *PLDI '93*, pp. 237–247, June 1993 (SIGPLAN Notices 28(6); reprinted SIGPLAN Notices 39(4):502–514, 2004). | doi:10.1145/155090.155113 | Shows that the useful parts of a CPS compiler come from a direct-style normalization, A-normal form, without the CPS transform. | The project never cites it by name. R16 quotes the plan's "ANF or CPS over a control-flow graph". Pettyjohn et al. cite it as their [8]. Correct as "considered and rejected". | High |
| `kranz1986orbit` | David Kranz, Richard Kelsey, Jonathan Rees, Paul Hudak, James Philbin, Norman Adams. "ORBIT: An Optimizing Compiler for Scheme." *Proc. 1986 SIGPLAN Symposium on Compiler Construction*, pp. 219–233 (SIGPLAN Notices 21(7), July 1986). | doi:10.1145/12276.13333 | Optimizing T/Scheme compiler: alpha, CPS, then **assignment conversion** (assigned variables put in cells), optimization, closure analysis, code generation. Assignment conversion makes every variable immutable, which simplifies substitution. | Not cited. It is the standard source for assignment conversion (item 5). ACM metadata lists Adams first; the paper's header lists Kranz first. Conference location unconfirmed. | High |
| `dybvig1987three` | R. Kent Dybvig. *Three Implementation Models for Scheme.* PhD dissertation, Univ. of North Carolina at Chapel Hill, 1987 (UNC TR87-011). | https://techreports.cs.unc.edu/papers/87-011.pdf | Heap-, stack- and string-based models. §4.4 builds display (flat) closures. §4.5 boxes exactly the assigned variables, because copies of a variable in stack frames, continuations and closures would otherwise stop sharing its value. It credits Orbit [Kra86] with doing the same as a preprocessor. | Not cited. It is the closest source to R14's reasoning (the `threads` bug). Recommend citing it with Orbit for assignment conversion. | High |
| *(Marshall)* | Joe Marshall, *An Unexceptional Implementation of Continuations* (copy in `docs/`; key `marshall2009unexceptional`, left to the continuations reviewer). | — | Lists six steps for making methods re-entrant; step 1 is assignment conversion. | R14 says "Pettyjohn et al. list this as step 1 … and Marshall keeps it". The list is Marshall's; Pettyjohn et al. (ICFP 2005) have no assignment step. | High |
| `cardelli1984compiling` | Luca Cardelli. "Compiling a Functional Language." *LFP '84*, pp. 208–217. | doi:10.1145/800055.802037 | Flat closures for ML: a closure copies the values of its free variables. | Not cited. Suggested for what `lift.scm` does. | High |
| `petrofsky2001letrecsyntax` | comp.lang.scheme thread "Implementing letrec-syntax using only let-syntax and syntax-rules", started by Al Petrofsky, 15 May 2001. The list-based `letrec^^` was posted by oleg@pobox.com (Oleg Kiselyov), 21 May 2001. | https://groups.google.com/g/comp.lang.scheme/c/FB1HgUx5d2s | A portable `syntax-rules` `letrec` that evaluates every init into one list before assigning, so re-entering an init's continuation does not see half-assigned variables. Petrofsky replied with an alternative using fewer `set!`s. | **Misattribution** (top mismatch 1): `macros.scm:62`, `compiler_findings.md:1121,1186` and the dossier say "Al Petrofsky's list-based method". Suggested wording: "the list-based `letrec` (Kiselyov's `letrec^^`, in Petrofsky's 2001 comp.lang.scheme thread)". | Medium-high (from the Google Groups rendering; the sender address is masked as "ol…@pobox.com") |
| `miller-r5rs-pitfalls` | Scott G. Miller, `r5rs_pitfall.scm`, the R5RS pitfalls suite (SISC). Test 8.1 `(let - ((n (- 1))) n)` ⇒ −1 is credited to Al Petrofsky, thread "R5RS Implementors Pitfalls", message `871zemtmd4.fsf@app.dial.idiom.com` (post date unconfirmed). | https://www.sisc-scheme.org/r5rs_pitfall.php; archived file http://web.archive.org/web/20070223001933/http://sisc.sourceforge.net:80/r5rs_pitfall.scm | Edge cases of R5RS collected from comp.lang.scheme. 8.1 checks that a named `let`'s inits are outside the loop name's scope. | `expander.scm:915` and `compiler_findings.md:1210` correctly credit 8.1 to Petrofsky. No external "R7RS version" exists: `tests/core/scheme/r7rs-pitfalls.scm` is the project's own conversion, which its header says. Its section numbering matches the original. Also surveyed as "Petrofsky let" at https://docs.scheme.org/surveys/petrofsky-let/. | High |
| `reynolds1972definitional` / `reynolds1998definitional` | John C. Reynolds. "Definitional Interpreters for Higher-Order Programming Languages." *Proc. ACM Annual Conference (ACM '72)*, vol. 2, Boston, pp. 717–740, Aug 1972. Reprinted *HOSC* 11(4):363–397, Dec 1998. | doi:10.1145/800194.805852; doi:10.1023/A:1010027404223 | Classifies interpreters by whether they depend on the defined language's higher-order features and evaluation order. It introduces **defunctionalization** (replacing functional values with data and an apply function) and CPS for definitional interpreters. | `continuation_implementation_techniques.md` uses "defunctionalization" (lines 24, 84, 97) but never names Reynolds. Pettyjohn et al. cite the 1972 version as their [27]. Cite 1972, and add the 1998 reprint for accessibility. | High |

## 2. Macros and hygiene

| Key | Verified citation | URL / DOI | Summary | Mismatch with the project | Conf. |
|---|---|---|---|---|---|
| `kohlbecker1986hygienic` | Eugene E. Kohlbecker, Daniel P. Friedman, Matthias Felleisen, Bruce F. Duba. "Hygienic Macro Expansion." *LFP '86*, Cambridge, MA, pp. 151–161, 1986. | doi:10.1145/319838.319859 | Defines hygiene and the KFFD algorithm, which time-stamps identifiers introduced by expansion so that they cannot capture user variables. | None (`hygiene.md` "LFP 1986"). | High |
| `clinger1991macros` | William D. Clinger, Jonathan Rees. "Macros That Work." *POPL '91*, Orlando, FL, pp. 155–162, Jan 1991. | doi:10.1145/99583.99607 (preprint: U. Oregon CIS-TR-90-17) | A linear-time hygienic expander (renaming with an environment) that also keeps referential transparency for a macro's free identifiers. It is the basis of `syntax-rules`. | `compiler_findings.md:1081` places "Clinger and Rees (1991)" in `hygiene.md`'s reference list; that list has `clinger1991hygienic` instead (top mismatch 6). ACM metadata omits Rees. | High |
| `clinger1991hygienic` | William D. Clinger. "Hygienic Macros Through Explicit Renaming." *ACM SIGPLAN Lisp Pointers* IV(4):25–28, Oct–Dec 1991. | doi:10.1145/1317265.1317269 | Low-level procedural macros that use `rename` and `compare` to stay hygienic. | None (`hygiene.md:276`, `explicit_renaming.scm`). | High |
| `dybvig1993syntactic` (+ `hieb1992syntactic`) | R. Kent Dybvig, Robert Hieb, Carl Bruggeman. "Syntactic Abstraction in Scheme." *Lisp and Symbolic Computation* 5(4):295–326, Dec 1993. The earlier TR: Hieb, Dybvig, Bruggeman, Indiana Univ. CS TR355, July 1992. | doi:10.1007/BF01806308; author PDF https://legacy.cs.indiana.edu/~dyb/pubs/LaSC-5-4-pp295-326.pdf | `syntax-case`: hygienic, referentially transparent macros by marks and substitutions on syntax objects, keeping source correlation. | `hygiene.md` (1993) is right. `compiler_findings.md:1081` and the dossier key and text (1992) are wrong for the article (top mismatch 5). | High |
| `flatt2016binding` | Matthew Flatt. "Binding as Sets of Scopes." *POPL '16*, St. Petersburg, FL, pp. 705–717, Jan 2016 (SIGPLAN Notices 51(1)). | doi:10.1145/2837614.2837620 | An identifier carries a set of scopes. A reference resolves to the binding whose scope set is the largest subset of the reference's. This replaces marks and renames and is Racket's expander model. | None. | High |
| `culpepper2007debugging` | Ryan Culpepper, Matthias Felleisen. "Debugging Macros." *GPCE '07*, pp. 135–144, Oct 2007. | doi:10.1145/1289971.1289994 | The macro stepper: shows expansion as steps of a reduction semantics, with *macro hiding* to stay at the abstraction level of the user's macros. | The project names "Racket's macro stepper" (`compiler_findings.md:3947`) without a paper. Cite this, or the journal version. | High |
| `culpepper2010debugging` | Ryan Culpepper, Matthias Felleisen. "Debugging Hygienic Macros." *Science of Computer Programming* 75(7):496–515, July 2010. | doi:10.1016/j.scico.2009.06.001 | Journal version of the stepper work, with the formal model of expansion and hiding. | — | High |
| `racket-macro-debugger` | Ryan Culpepper. *Macro Debugger: Inspecting Macro Expansion* (Racket 9.3 docs). | https://docs.racket-lang.org/macro-debugger/ | Manual for the stepper and its library API. It does not cite the papers. | URL valid. | High |
| `culpepper2006macrostepper` | Ryan Culpepper. *The Macro Stepper* (DrScheme manual), dated 20 Nov 2006. | https://www.ccs.neu.edu/home/ryanc/macro-stepper/macro-stepper.html | The original user manual for the stepper in DrScheme, before the GPCE paper. | URL valid. It describes DrScheme, not current Racket. | High |
| `isaac2026guilemacros` | Arun Isaac. "Expanding Guile macros one step at a time." systemreboot.net, dated 24 June 2026. | https://systemreboot.net/post/expanding-guile-macros-one-step-at-a-time | A small helper that expands a Guile macro use by one level, where `macroexpand` expands fully. | URL valid. A blog post, not a reference work. | High (URL); Medium (date as shown on the page) |

## 3. Dynamic-language VMs and JIT ideas considered and rejected

| Key | Verified citation | URL / DOI | Summary | Mismatch with the project | Conf. |
|---|---|---|---|---|---|
| `chevalierboisvert2015simple` | Maxime Chevalier-Boisvert, Marc Feeley. "Simple and Effective Type Check Removal through Lazy Basic Block Versioning." *ECOOP 2015*, LIPIcs 37, pp. 101–123 (ed. J. T. Boyland). | doi:10.4230/LIPIcs.ECOOP.2015.101 | A JIT generates type-specialized versions of basic blocks lazily, as types are observed. It removes about 71% of type tests, with up to 50% speedup, in Higgs (JavaScript). | None ("ECOOP 2015"). | High |
| `chevalierboisvert2016interprocedural` | Maxime Chevalier-Boisvert, Marc Feeley. "Interprocedural Type Specialization of JavaScript Programs Without Type Analysis." *ECOOP 2016*, LIPIcs 56, pp. 7:1–7:24 (eds. S. Krishnamurthi, B. S. Lerner). | doi:10.4230/LIPIcs.ECOOP.2016.7 | Extends lazy basic block versioning across calls (typed shapes, entry-point and return-type specialization). It eliminates 94.3% of dynamic type tests on average. | The assessment's *Sources* link it to **arXiv 1511.02956**, a 10-page preprint that its comments say was "submitted to CGO 2016". Cite the DOI. | High |
| `chevalierboisvert2015arxiv` | Same authors and title, arXiv:1511.02956, Nov 2015. | https://arxiv.org/abs/1511.02956 | Preprint of the above. It also reports 94.3% and up to 56% speedup over 26 benchmarks. | See above. | High |
| `saleil2014code` | Baptiste Saleil, Marc Feeley. "Code Versioning and Extremely Lazy Compilation of Scheme." *Scheme '14* (2014 Scheme and Functional Programming Workshop), Washington, DC, 19 Nov 2014. Proc. eds. J. Hemann, J. Clements (Indiana Univ. TR, 2015). | https://www.schemeworkshop.org/2014/papers/Saleil2014.pdf | LC, a JIT for Scheme that compiles S-expressions directly to machine code lazily, versioning code by observed types to remove type checks. | The project's "2014" is right; its title is never given. TR number 718 is taken from the file name, and page numbers are unconfirmed. | High (title, venue); Medium (TR no.) |
| `saleil2015type` | Baptiste Saleil, Marc Feeley. "Type Check Removal Using Lazy Interprocedural Code Versioning." *Scheme '15*, Vancouver, 4 Sept 2015 (with ICFP 2015). Proceedings as a Northeastern Univ. technical report. | https://www.schemeworkshop.org/2015/sfpw4-2015-saleil-feeley.pdf | Interprocedural basic block versioning in LC. It removes more than 75% of type checks without an IR or static analysis. | The assessment gives the URL but no title. Use this title. The report number is unconfirmed (repository page refused automated fetch). | High |
| `saleil2017interprocedural` | Baptiste Saleil, Marc Feeley. "Interprocedural Specialization of Higher-Order Dynamic Languages Without Static Analysis." *ECOOP 2017*, LIPIcs 74, 23:1–23:23. | doi:10.4230/LIPIcs.ECOOP.2017.23 | The archival version of the Scheme BBV line. | Not cited. It is the peer-reviewed paper to cite for "Saleil and Feeley for Scheme". | High |
| `melancon2024static` | Olivier Melançon, Marc Feeley, Manuel Serrano. "Static Basic Block Versioning." *ECOOP 2024*, LIPIcs 313, 28:1–28:27 (eds. J. Aldrich, G. Salvaneschi). | doi:10.4230/LIPIcs.ECOOP.2024.28 | BBV done ahead of time, in a static compiler, bounding the number of versions. | None. | High |
| `feeley1987closures` | Marc Feeley, Guy Lapalme. "Using Closures for Code Generation." *Computer Languages* 12(1):47–66, 1987. | doi:10.1016/0096-0551(87)90012-9 | Compiles a program to a tree of host-language closures, which are then executed, so the interpreter's dispatch is paid once. | None. The assessment's URL (Utah TeX bibliography index) is valid, but cite the DOI. | High |
| `wurthinger2012self` | Thomas Würthinger, Andreas Wöß, Lukas Stadler, Gilles Duboscq, Doug Simon, Christian Wimmer. "Self-Optimizing AST Interpreters." *Proc. 8th Symposium on Dynamic Languages* (**DLS '12**), Tucson, AZ, pp. 73–82, Oct 2012 (SIGPLAN Notices 48(2)). | doi:10.1145/2384577.2384587 | AST nodes rewrite themselves to specializations for the types they observe. The basis of Truffle and partial evaluation in Graal. | Assessment says "(SPLASH 2012)". **The venue is DLS 2012**, co-located with SPLASH (top mismatch 3). | High |
| `humer2014dsl` | Christian Humer, Christian Wimmer, Christian Wirth, Andreas Wöß, Thomas Würthinger. "A Domain-Specific Language for Building Self-Optimizing AST Interpreters." *GPCE '14*, pp. 123–132, Sept 2014 (SIGPLAN Notices 50(3)). | doi:10.1145/2658761.2658776; PDF https://lafo.ssw.uni-linz.ac.at/pub/papers/2014_GPCE_TruffleDSL.pdf | The Truffle DSL: annotations that generate node specialization and rewriting code. | The assessment uses its PDF as the source for Würthinger 2012 without citing it. Cite both. | High |
| `v8-cl-2680313002` | V8 code review 2680313002, "Count closures using the feedback vector cell map, specialize if count==1." Author `jarin@chromium.org`; reviewers Benedikt Meurer, mvstanton, Michael Starzinger. Created 8 Feb 2017, landed 10 Feb 2017 as V8 commit `36ed4947…` (commit position 43108). | https://codereview.chromium.org/2680313002 | Adds feedback-cell maps that track whether a function literal has produced at most one closure. If it has exactly one, TurboFan specializes optimized code to that closure's context. | The assessment's description "closure counting for function context specialization" is accurate. The commit gives the author only as "jarin"; I did not confirm a full name from the CL. It describes V8 as of 2017; whether the rule is unchanged in today's V8/Maglev is unconfirmed. | High |
| V8 blog (`v8-2017-ignition-turbofan`, `swirski2021sparkplug`, `verwaest2023maglev`, `mercadier2025sea`, `swirski2019codecaching`) | "Launching Ignition and TurboFan" (V8 team, 15 May 2017); "Sparkplug — a non-optimizing JavaScript compiler" (L. Swirski, 27 May 2021); "Maglev – V8's Fastest Optimizing JIT" (T. Verwaest, L. Swirski, V. Gomes, O. Flückiger, D. Mercadier, C. Bruni, 5 Dec 2023); "Land ahoy: leaving the Sea of Nodes" (D. Mercadier, 25 Mar 2025); "Code caching for JavaScript developers" (L. Swirski, 8 Apr 2019). | https://v8.dev/blog/… | Citable descriptions of V8's tiers (Ignition → Sparkplug → Maglev → TurboFan), TurboFan's move off sea-of-nodes, and code caching (for "a page's repeat visits get V8's code cache"). | The project cites none. None documents function context specialization, OSR or inlining budgets specifically. For those the CL or the V8 source remain the primary sources. | High |
| `nodejs2022v1880` | Ruy Adorno, "Node v18.8.0 (Current)", Node.js blog, 24 Aug 2022. The feature is by Joyee Cheung, nodejs/node PR #38905. | https://nodejs.org/en/blog/release/v18.8.0 | Adds user-land startup snapshots: `--build-snapshot entry.js` writes a blob, and `--snapshot-blob` names it for writing or loading. Also `v8.startupSnapshot.setDeserializeMainFunction()`. | None. | High |
| `nodejs-cli-snapshot` | Node.js CLI docs (v26.13.0): `--build-snapshot` added v18.8.0, no longer experimental as of v25.4.0 and v24.13.1. `--snapshot-blob` added v18.8.0, still marked Experimental. `--build-snapshot-config` added v21.6.0/v20.12.0. | https://nodejs.org/api/cli.html; https://nodejs.org/api/v8.html | While building a snapshot, the entry script may load only built-in modules, so an application must first be bundled into one script. A snapshot loads only into the same Node binary with compatible V8 flags and CPU features. | The assessment's "for a single bundled script, not yet ES modules" is consistent, though the docs restrict *all* user-land modules and do not mention ESM explicitly. The project ran Node v24.11.1, before `--build-snapshot` lost "experimental" (v24.13.1). | High |

## 4. Benchmarks

| Key | Verified citation | URL / DOI | Summary | Mismatch with the project | Conf. |
|---|---|---|---|---|---|
| `gabriel1985performance` | Richard P. Gabriel. *Performance and Evaluation of Lisp Systems.* MIT Press (Computer Systems Series), Cambridge, MA, 1985. ISBN 0-262-07093-6. | doi:10.7551/mitpress/5298.001.0001; author copy https://dreamsongs.com/Files/Timrep.pdf | Final report of the Stanford Lisp performance study (1981–84). Defines and measures the "Gabriel benchmarks" (tak, boyer, browse, deriv, …) across many Lisp implementations. | None. The project uses "Gabriel" as a lineage label only. | High |
| `ecraven-r7rs-benchmarks` | ecraven, *r7rs-benchmarks* (GitHub). | https://github.com/ecraven/r7rs-benchmarks; results https://ecraven.github.io/r7rs-benchmarks/ (also `/benchmark.html`) | Harness and results for many Schemes on R7RS versions of the Larceny suite. Upstream description: "Taken with kind permission from the Larceny project, based on the Gabriel and Gambit benchmarks." No licence file. Created 2016-05-04. | **Maintainer:** GitHub user `ecraven`. The profile shows no name; commits are signed "Peter" and no surname is public, so do not supply one. **Pinned commit** `85f6acdc4cc4e2b857f307ba56bd0ba931dcccd1` (2026-02-03, "Run with correct gambit-c version.") is still upstream HEAD. `benchmarks/r7rs/README.md` quotes the description correctly; the dossier drops "and Gambit". | High |
| `larceny` | The Larceny Project (William D. Clinger et al.). Latest v1.3. | https://larcenists.github.io/ (larcenists.org returned 406); benchmark notes https://larcenists.github.io/benchmarksAboutR7.html | An R7RS/R6RS Scheme with the Twobit compiler. Clinger's benchmark pages record the suite's origins: Gabriel's programs, Kernighan–Van Wyk programs adapted by Feeley and Clinger, Feeley's Gambit programs (`peval`, `mazefun`, `compiler`, …), and others' (Wright, Shivers, Henglein, Sitaram, Ellis–Kovac–Boehm `gcbench`). | No paper cited, and none is canonical for Larceny as a whole. For Twobit cite `clinger1994lambda`. v1.3's release date is unconfirmed. | High |
| `clinger1994lambda` | William D. Clinger, Lars Thomas Hansen. "Lambda, the Ultimate Label, or a Simple Optimizing Compiler for Scheme." *LFP '94*, pp. 128–139 (Lisp Pointers VII(3)). | doi:10.1145/182409.156786 | Twobit, Larceny's compiler: treats lambda expressions as labels and gets good code from simple transformations. | Suggested citation for Larceny's compiler. | High |

## 5. Specifications

| Key | Verified citation | URL / DOI | Summary | Mismatch with the project | Conf. |
|---|---|---|---|---|---|
| `r7rs` | Alex Shinn, John Cowan, Arthur A. Gleckler (eds.), with S. Ganz, A. W. Hsu, B. Lucier, E. Medernach, A. Radul, J. T. Read, D. Rush, B. L. Russel, O. Shivers, A. Snell-Pym, G. J. Sussman. *Revised⁷ Report on the Algorithmic Language Scheme.* Dated 6 July 2013. | https://small.r7rs.org/attachment/r7rs.pdf (the 2013 PDF); https://standards.scheme.org/official/r7rs.pdf is a copy dated 13 Feb 2021 | The small-language standard: syntax, semantics, standard procedures, libraries (Appendix A). | `CLAUDE.md` says the standard is `docs/r7rs-small.pdf`, which **does not exist**. Only the errata-corrected PDF is in `docs/`. | High |
| `r7rs-errata-corrected` | Same editors. *R7RS small, errata corrected* (unofficial), dated 13 Feb 2021. | https://standards.scheme.org/unofficial/errata-corrected-r7rs.pdf; HTML https://standards.scheme.org/corrected-r7rs/r7rs.html; errata list https://github.com/johnwcowan/r7rs-work/blob/master/R7RSSmallErrata.md | The 2013 report with the published errata applied. | `docs/r7rs-small errata-corrected.pdf` is **byte-identical** to the standards.scheme.org file. `docs/REFERENCES.md` calls this PDF link "HTML". | High |
| `ecma426` | Ecma International. *ECMA-426: Source map format specification*, 1st edition, Dec 2024. TC39-TG4; project editors Asumu Takikawa, Nicolò Ribaudo, Jon Kuperman. | https://ecma-international.org/publications-and-standards/standards/ecma-426/; living draft https://tc39.es/ecma426/ | Standardizes the source map format (`mappings`, `names`, `sources`, `ignoreList`, index maps). | `https://github.com/tc39/source-map` now redirects to `tc39/ecma426`. Cite the latter. | High |
| `tc39-scopes-proposal` | Holger Benl, Simon Zünd. "Proposal for adding information about scopes and their bindings to source maps." TC39-TG4, stage 3. | https://github.com/tc39/ecma426/blob/main/proposals/scopes.md; draft spec https://tc39.es/ecma426/branch/proposal-scopes/ (dated 7 Oct 2026) | Adds original-scope trees and generated-range trees, so debuggers can rebuild inlined frames, original variable names and hidden compiler scopes. | `sourcemap.scm:237` and `scopes.scm:4` say "ECMA-426's scopes proposal", which is fine as a name. The format they write (one string, tags `A`–`G`, `A` = no scopes) predates the draft spec's split into `scopes` (one string per source, or `null`) and `ranges` (top mismatch 7). | High |
| `chromedevtools-scopes-codec` | Chrome DevTools, *source-map-scopes-codec* (v1.0.0, 28 Sept 2026; v2.0.0, 13 Oct 2026). devtools-frontend commit `d0e4c5a` (10 June 2026), "Enabling source map scopes by default". | https://github.com/ChromeDevTools/source-map-scopes-codec; https://github.com/ChromeDevTools/devtools-frontend | DevTools' encoder and decoder for the scopes proposal. v1.0.0 split scopes and ranges and removed the EMPTY tag. The June commit deleted the `use-source-map-scopes` experiment and turned scopes on by default. A newer experiment, `source-map-scopes-in-sources-panel`, was added 23 Sept 2026. | `scopes.scm`'s header says DevTools shows Scheme variables "with its `use-source-map-scopes` experiment on". That experiment no longer exists. Current DevTools probably expects the split format. | High |
| SRFIs (`srfi1` … `srfi158`) | See the table below. Metadata from `srfi-common/admin/srfi-data.scm`. | https://srfi.schemers.org/srfi-N/srfi-N.html | — | `bitwise.scm:573` cites SRFI 121, withdrawn 2019-07-18 and superseded by SRFI 158. `parameter.scm` cites "SRFI-39 / R7RS section 7.3": §7.3 is right for the derived-form definition, while the procedure is specified in §4.2.6. | High |

**SRFIs that Scheme-JS implements as libraries** (`src/extras/scheme/{1,125,128,151,152}.sld`):

| SRFI | Title | Author(s) | Final | URL |
|---|---|---|---|---|
| 1 | List Library | Olin Shivers | 1999-10-09 | https://srfi.schemers.org/srfi-1/srfi-1.html |
| 125 | Intermediate hash tables | John Cowan, Will Clinger | 2016-05-28 | https://srfi.schemers.org/srfi-125/srfi-125.html |
| 128 | Comparators (reduced) | John Cowan | 2016-02-14 | https://srfi.schemers.org/srfi-128/srfi-128.html |
| 151 | Bitwise Operations | John Cowan | 2017-07-10 | https://srfi.schemers.org/srfi-151/srfi-151.html |
| 152 | String Library (reduced) | John Cowan | 2017-10-04 | https://srfi.schemers.org/srfi-152/srfi-152.html |

**SRFIs followed or referred to in `src/`:**

| SRFI | Title | Author(s) | Final | Where |
|---|---|---|---|---|
| 22 | Running Scheme Scripts on Unix | Martin Gasbichler, Michael Sperber | 2002-01-20 | `reader.scm:370` (`#!` script header) |
| 39 | Parameter objects | Marc Feeley | 2003-06-30 | `parameter.scm:3` |
| 69 | Basic hash tables | Panu Kalliokoski | 2005-09-14 | `hash_table.scm:612,653` (argument order accepted) |
| 121 | Generators | Shiro Kawai, John Cowan, Thomas Gilray | **withdrawn** 2019-07-18 | `bitwise.scm:573` |

**SRFIs named only in the corpus and decline studies** (`docs/corpus_decline_results.md`,
`compiler_findings.md`, `r7rs_benchmark_results.md`):

| SRFI | Title | Author(s) | Final |
|---|---|---|---|
| 13 | String Libraries | Olin Shivers | 2000-12-28 |
| 14 | Character-set Library | Olin Shivers | 2000-12-28 |
| 35 | Conditions | Richard Kelsey, Michael Sperber | 2002-12-01 |
| 41 | Streams | Philip L. Bewig | 2008-01-24 |
| 48 | Intermediate Format Strings | Ken Dickey | 2004-03-02 |
| 64 | A Scheme API for test suites | Per Bothner | 2006-06-18 |
| 113 | Sets and bags | John Cowan | 2014-11-28 |
| 130 | Cursor-based string library | John Cowan | 2016-05-28 |
| 135 | Immutable Texts | William D. Clinger | 2016-09-06 |
| 146 | Mappings | Arthur A. Gleckler, Marc Nieper-Wißkirchen | 2018-05-24 |
| 158 | Generators and Accumulators | Shiro Kawai, John Cowan, Thomas Gilray | 2017-10-27 |

## 6. Implementations compared against

The versions are those recorded in `benchmarks/results/stock-2026-11-07.md` (the same as in
`stock-2026-10-17.md`) and
`docs/r7rs_benchmark_results.md` (Node v24.11.1, Apple M1 Pro). CHICKEN, Gauche and Larceny are
**not** among the systems the project ran; only Larceny's benchmarks are used.

| Key | Verified citation | URL / DOI | Summary | Version used / note | Conf. |
|---|---|---|---|---|---|
| `gambit` + `feeley1990parallel` | Gambit Scheme (Marc Feeley). Canonical paper: Marc Feeley, James S. Miller. "A Parallel Virtual Machine for Efficient Scheme Compilation." *LFP '90*, pp. 119–130, 1990. | https://gambitscheme.org/; doi:10.1145/91556.91606 | Gambit compiles through the Gambit Virtual Machine (GVM) to C and to JavaScript; `gsi` is its interpreter. | v4.9.5 (`gsi`, `gsc` to C, `gsc -target js`). `compiler_findings.md`'s "Gambit's GVM" refers to the 1990 paper. | High |
| `chezscheme` + `dybvig2006development` | Chez Scheme. R. Kent Dybvig. "The Development of Chez Scheme." *ICFP '06*, Portland, OR, pp. 1–12 (SIGPLAN Notices 41(9)). | https://cisco.github.io/ChezScheme/; doi:10.1145/1159803.1159805 | A retrospective on Chez Scheme's development since the mid-1980s and the design decisions behind its compiler and run-time system. | 10.4.1 (`chez`) and Petite Chez (interpreter). | High |
| `racket` + `flatt2019rebuilding` | Racket CS. Matthew Flatt, Caner Derici, R. Kent Dybvig, Andrew W. Keep, Gustavo E. Massaccesi, Sarah Spall, Sam Tobin-Hochstadt, Jon Zeppieri. "Rebuilding Racket on Chez Scheme (Experience Report)." *PACMPL* 3(ICFP), Article 78, 15 pp., Aug 2019. | https://racket-lang.org/; doi:10.1145/3341642 | Reports replacing Racket's C core with Chez Scheme: what had to change in Chez, how Racket's own layers were moved over, and the performance outcome. | v8.6 [cs], in three modes (machine code, JIT mode, interpreter); `r7rs` package at `dfe5a96`. | High |
| `chibi` | Chibi-Scheme (Alex Shinn). No canonical paper. | https://github.com/ashinn/chibi-scheme; https://synthcode.com/scheme/chibi | A small, embeddable R7RS interpreter in C, by one of R7RS-small's editors. | 0.12.0 "magnesium". | High |
| `guile` | GNU Guile. No canonical paper (the Reference Manual). | https://www.gnu.org/software/guile/ | GNU's extension language; compiles through Tree-IL and CPS to bytecode, then JIT. | 3.0.11 (`-O3` compiled, and interpreter). | High |
| `kawa` + `bothner1998kawa` | Kawa (Per Bothner). Paper: Per Bothner. "Kawa: Compiling Dynamic Languages to the Java VM." *USENIX 1998 Annual Technical Conference, FREENIX Track*, New Orleans, June 1998. | https://www.gnu.org/software/kawa/; https://static.usenix.org/publications/library/proceedings/usenix98/freenix/bothner.pdf | Compiles Scheme to JVM bytecode in memory, interpreting only simple expressions. All Java objects are Scheme values. | 3.1.1 on OpenJDK 26.0.1. "Kawa: Compiling Scheme to Java" exists as an undated technical tour (MIT SIPB mirror). **I found no 1998 venue for that title.** Cite the USENIX paper. Page numbers unconfirmed. | High (USENIX); Low (the "Compiling Scheme to Java" date) |
| `biwascheme` | BiwaScheme (Yutaka Hara). | https://www.biwascheme.org/ | A Scheme interpreter in JavaScript. | 0.7.5. | High |
| `lips` | LIPS (Jakub T. Jankiewicz). | https://lips.js.org/ | A Scheme-based Lisp interpreter in JavaScript. | 1.0.0-beta.23.1. | High |
| `chicken` + `baker1995cheney` | CHICKEN Scheme (The CHICKEN Team). Underlying technique: Henry G. Baker. "CONS Should Not CONS Its Arguments, Part II: Cheney on the M.T.A." *SIGPLAN Notices* 30(9):17–20, Sept 1995. | https://call-cc.org/; doi:10.1145/214448.214454 | Compiles Scheme to C in CPS. C's stack serves as the nursery and is reset by a minor GC when it overflows. | Not run by the project. Include it only for related work. The continuations reviewer may also cover Baker. | High |
| `gauche` | Gauche (Shiro Kawai). No canonical paper. | https://practical-scheme.net/gauche/ | A scripting-oriented R7RS Scheme. | Not run. `influences.md` names it only for its macro-phase policy. | High |
| `larceny` | See §4. | — | — | Not run; only its benchmarks are used. | High |
