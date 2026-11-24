# Scheme-JS now compiles: full `call/cc`, and your browser's debugger shows the Scheme stack

<!-- Working title 1 from outlines/post-1-announcement.md. If this coincides with a release, use the
release title instead: [TODO: release name and version]. -->

Scheme-JS, my R7RS-small Scheme for the browser and Node, now has a compiler. It turns Scheme into
JavaScript that keeps full multi-shot `call/cc` and proper tail calls, and it keeps your Scheme on the
JavaScript stack, so the browser's own DevTools shows your procedures and stops at breakpoints in your
`.scm` source. Built ahead of time, it runs at 2.05 to 6.04 times
Chez Scheme's time on six of the eight workload classes I measure, faster than Chez on bignums (0.90),
and faster than Gambit's JavaScript backend on every class. <!-- results.md §4.1, stocktake of 2026-11-07
(sjs-ahead: call 5.26, fixnum 2.62, flonum 2.05, list 6.04, vector 3.61, string 3.38, bignum 0.90;
Gambit->JS 0.015-0.78) -->
The catch: continuations cost 31.7 times Chez's time. <!-- results.md §4.1 --> That is the price of
the debugger, and I explain it below.

## Try it

[TODO: the compiler is on the `compiler-investigation` branch. Merge it into `main`, cut the release
and redeploy the browser REPL before publishing; until then the live REPL runs the interpreter only.]

The browser REPL is at [try.scheme-js.org](https://try.scheme-js.org). <!-- README.md, "Try it!" -->
From the command line, with Node [TODO: minimum Node version]:

```bash
git clone https://github.com/mark-friedman/scheme-js-4.git
cd scheme-js-4
node repl.js myprogram.scm
```

<!-- README.md, "Installation" and "Run a Scheme file". [TODO: confirm whether `npm install` is needed
before `node repl.js` on a fresh clone.] -->

That runs your program with the compiler attached: a procedure that loops is compiled when it is
defined, and any other on its second call. <!-- README.md, "Run a Scheme file"; design.md §22 -->
To build a standalone program, one ES module with no interpreter in it:

```bash
node repl.js --build myprogram.scm -o myprogram.mjs
node myprogram.mjs
```

<!-- design.md §23; README.md -->

To debug in DevTools, run `node --inspect repl.js myprogram.scm`, or open a page with
`scheme-devtools` in its URL (`page.html?scheme-devtools`). Set a breakpoint in the `.scm` file and
step. <!-- README.md, "Run a Scheme file" and the DevTools paragraph -->

## What's new

- A compiler written in Scheme, about 11,500 lines counting its JavaScript support, which compiles
  itself. <!-- design.md §0: 11,462 lines; §20 --> It runs three ways:
  - as a tier that compiles code while your program runs;
  - up front, over a whole environment;
  - ahead of time, into one ES module with no interpreter, expander, reader or library system.
    <!-- design.md §0, §22, §23 -->
- Full multi-shot `call/cc`, with `dynamic-wind`, and proper tail calls in compiled code. A continuation can
  run through any mix of compiled and interpreted frames, so compiled and interpreted code call each
  other freely. <!-- design.md §24 row 5; novelty.md §5 -->
- Your Scheme stack in DevTools. One live Scheme frame is one JavaScript frame, named for its
  procedure and mapped by a source map to its place in your source. The system's own code is
  ignore-listed, so a step goes from your Scheme into your JavaScript and back without stopping in mine.
  <!-- design.md §19; README.md DevTools paragraph -->
- Interop is unchanged. A Scheme procedure is a plain JavaScript function in both tiers, and the two
  tiers share one value representation, so nothing is converted between them. <!-- design.md §24 row 1 -->
- Scheme's variables in DevTools' Scope pane, by their Scheme names, in Scheme's scopes. The compiler
  writes the source-map `scopes` and `ranges` of ECMA-426's scopes proposal for this. In Chrome 157 the
  pane uses them when Chrome is started with `--enable-features=DevToolsSourceMapScopesInSourcesPanel`,
  which is off by default. <!-- task 144; tests/devtools/stepping_tests.js -->

[TODO: DevTools screenshot. DevTools paused in compiled Scheme, showing the call stack with Scheme
procedure names, the `.scm` source with the current line, and a breakpoint.]

## How fast

[TODO: chart. Built-ahead-of-time Scheme-JS against Chez, Racket CS, Gambit to C, Gambit to JavaScript
and plain JavaScript; each bar the ratio to Chez's time, log scale, one group per workload class, sorted
by class, with the 95% intervals as error bars. Draw it from `stock-2026-11-07.jsonl`; the figures
below are from that stocktake, results.md §4.1.]

Built ahead of time, Scheme-JS's time divided by the other's, so above 1 means Scheme-JS is slower:

| class | against Chez | against Gambit→JS |
|---|---|---|
| call | 5.26x | 0.61x |
| fixnum | 2.62x | 0.26x |
| bignum | 0.90x | 0.015x |
| flonum | 2.05x | 0.21x |
| list | 6.04x | 0.30x |
| vector | 3.61x | 0.25x |
| string | 3.38x | 0.15x |
| continuation | 31.7x | 0.78x |

<!-- results.md §4.1, sjs-ahead columns Chez and Gambit -> JS; stock-2026-11-07.md:112-123, 142-153 -->

Each figure carries a 95% interval in the report; most are within 1 to 2% of it. <!-- results.md §4 -->

Against plain JavaScript, on the hand-written kernels, it takes 1.15 times as long on calls, 1.90
times on small integers and 1.62 times on floats. <!-- results.md §4.1 and §4.6 (seven kernels) --> Before
the compiler, the interpreter took 650 times as long as plain JavaScript on `fib(30)`.
<!-- results.md §2 (R0): 6,524 ms against 10 ms -->

The interpreter alone takes 0.41 to 0.74 of BiwaScheme's time and 0.0013 to 0.098 of LIPS's, though
both of those ran only some of the programs (BiwaScheme 30 of 52, LIPS 28). Against Gambit's interpreter
it is still 2.26 to 11.8 times slower, depending on class. <!-- results.md §4.3 -->

The compiler is also a benchmark. I added it to the suite as a 52nd program, `sjscompiler`, which
compiles 62 procedures of its own lowering pass each iteration. <!-- results.md §1.2 --> Once the first
iteration is set aside, it runs at 3.1 times Chez's time compiled up front and 2.7 times built ahead of
time. <!-- results.md §5.4 (R155) --> Compiling is worth 35 times on the compiler itself.
<!-- results.md §5.4 -->

How these were measured: an Apple M1 Pro with Node v24.11.1, running the 51 programs of
`ecraven/r7rs-benchmarks` plus `sjscompiler`, at sizes I set where the upstream ones were out of reach,
each with its expected answer taken from Gambit. <!-- results.md §1.1, §1.2 --> Every run checks its own
answer before its time is kept. Each cell is the median of up to five runs, each in a fresh process,
timed inside the program with `current-jiffy`, so start-up and loading are outside the clock.
<!-- results.md §1.5 --> Classes are geometric means over the programs both columns ran, and I never
blend them into one number. <!-- results.md, "Reading the ratios" --> "Built ahead of time" means
`node repl.js --build` and then `node` on the result. "The tier" means `node repl.js` with the compiler
attached as the program runs, its compiling inside the timed region. <!-- results.md §1.3 --> The full
report, with every configuration and every other Scheme I could install, is
[here](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-11-07.html), measured on 7 November 2026.
<!-- results.md §4 -->

## Why continuations cost what they cost

Keeping Scheme frames on the JavaScript stack is what gives you the DevTools stack, and it has a
price. When a continuation is captured, every compiled frame beneath the capture saves itself as an
object on the way out, where a native stack like Chez's keeps its frames in place. <!-- results.md §4.6 --> Before writing the compiler, I built two prototypes from one
front end: one with Scheme frames on the native stack, and one that keeps frames in an array, as
Gambit's JavaScript backend does. The native-stack design was faster on everything except
capture-heavy programs, where it was 1.2 to 1.5 times slower. <!-- results.md §4.6 (R10); novelty.md §2
--> I took that trade. On the same engine, Gambit's JavaScript backend, which keeps its frames in an
array, runs the continuation programs a little slower than Scheme-JS (0.78). <!-- results.md §4.1
--> Racket CS (7.40) and Gambit's C backend (8.98) are much closer to Chez than either.
<!-- results.md §4.1 --> One cost I found and fixed along the way: V8 was moving saved frames into its
old generation. Fixing it made the continuation programs 1.31 times faster under the tier and 1.07
times faster built ahead of time. <!-- results.md §4.4, §4.6 (R164, task 135) --> How `call/cc` compiles is the subject of the next post:
[TODO: link to post 2].

## What's not done

- Continuations, at 31.7 times Chez's time. Getting close to native speed would need heap frames,
  which would give up the DevTools stack, or WebAssembly stack switching.
  <!-- results.md §4.1; notes_for_writing.md, Open problems -->
- Code size. A small program built ahead of time is about 1 MB, 160 KB gzipped, but a page loads
  8.4 MB (920 KB gzipped) before its Scheme runs. <!-- results.md §5.3 (task 99) --> The resumable
  forms that re-enter procedures after a capture are 47% of the libraries' generated code.
  <!-- results.md §5.3 (R132) -->
- Compile time under the tier. Generating those resumable forms is about half of the tier's compiling,
  and 20 or 21 of the 23 programs in my corpus of other people's code ran slower with the tier than
  without it. <!-- results.md §5.4 (R167; compiler_plan.md:306); notes_for_writing.md, Open problems -->
- Only V8 is measured. I haven't timed anything in Firefox or Safari. [TODO: confirm that Firefox and
  Safari run it at all, and state the minimum browser versions.]
- The Scope pane shows Scheme's variables only with that Chrome feature turned on, for now.
- Two R7RS gaps the compiler adds: a capture beneath an inlined primitive that the program has
  redefined is refused, and so is a continuable raise that reaches compiled code.
  <!-- design.md §24 row 6, §11; notes_for_writing.md words the second as "`raise-continuable` passed as
  a value"; check which is right -->
- No outside users yet. You could be the first.

## How it was built

I built the compiler over about a month with an AI coding assistant, Claude Code.
<!-- novelty.md §10 ("a month-long, AI-assisted build") --> I kept an append-only log of the beliefs
that turned out to be false, 168 of them so far, each with the measurement that overturned it, and a
plan that ranks the work only by evidence. <!-- novelty.md §10 (167 numbered entries at 4f6d37d);
bibliography.md (R168 added 2026-11-06) --> The process post is [TODO: link to post 3].

## Credits and links

The continuation technique comes from Pettyjohn et al.'s *Continuations from Generalized Stack
Inspection* (ICFP 2005) and Joe Marshall's *An Unexceptional Implementation of First-Class
Continuations* (ILC 2009), which returns a sentinel instead of throwing. Florian Loitsch proposed a
separate re-entry version of each function in *Exceptional Continuations in JavaScript* (Scheme 2007).
Eric Thivierge and Marc Feeley's *Efficient Compilation of Tail Calls and Continuations to JavaScript*
(Scheme 2012) describes the explicit-stack design I measured against.
<!-- novelty.md, "Not new" table, §2, §3; bibliography.md entries pettyjohn2005continuations,
marshall2009unexceptional, loitsch2007exceptional, thivierge2012efficient --> Thanks to the
maintainers of `ecraven/r7rs-benchmarks`, and to the authors of every Scheme in the comparison.

- Repository: [github.com/mark-friedman/scheme-js-4](https://github.com/mark-friedman/scheme-js-4)
  <!-- README.md -->
- Documentation: [TODO: docs URL]
- How `call/cc` compiles: [TODO: link to post 2]
- How it was built: [TODO: link to post 3]
- The benchmark report: [stock-2026-11-07.html](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-11-07.html)
  <!-- results.md §4 -->

If you use Scheme, try it on your own programs and file issues for what breaks. If you implement
Schemes, the `call/cc` post and [TODO: link to the paper] have the details and the measurements.
