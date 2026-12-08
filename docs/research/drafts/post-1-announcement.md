# Scheme-JS now compiles: full `call/cc`, and your browser's debugger shows the Scheme stack

<!-- Working title 1 from outlines/post-1-announcement.md. If this coincides with a release, use the
release title instead: [TODO: release name and version]. -->

Scheme-JS, my R7RS-small Scheme for the browser and Node, now has a compiler. It turns Scheme into
JavaScript that keeps full multi-shot `call/cc` and proper tail calls, and it keeps your Scheme on the
JavaScript stack, so the browser's own DevTools shows your procedures and stops at breakpoints in your
`.scm` source. Built ahead of time, it takes 1.53 to 3.59 times Chez Scheme's time on five of the
eight workload classes I measure. It takes less than Chez on floating point (0.59) and bignums
(0.86), and less than Gambit's JavaScript backend on every class.
<!-- results.md §4.1, stocktake of 2026-12-07 (sjs-ahead against Chez: call 3.59, fixnum 1.56,
bignum 0.86, flonum 0.59, list 3.58, vector 2.55, string 1.53, continuation 7.32; Gambit -> JS
0.014-0.40) -->
The catch: continuations take 7.32 times Chez's time. <!-- results.md §4.1 --> That is the price of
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

- A compiler written in Scheme, about 20,600 lines, 16,851 of them Scheme and the rest its JavaScript
  support, which compiles itself. <!-- design.md §0 (at HEAD); §20 --> It runs three ways:
  - as a tier that compiles code while your program runs;
  - up front, over a whole environment;
  - ahead of time, into one ES module with no interpreter, expander, reader or library system.
    <!-- design.md §0, §22, §23 -->
- Full multi-shot `call/cc`, with `dynamic-wind`, and proper tail calls in compiled code. A continuation can
  run through any mix of compiled and interpreted frames, so compiled and interpreted code call each
  other freely. <!-- design.md §24 row 5; novelty.md §5 -->
- Continuations used only to escape cost much less. When the compiler can see that a continuation is
  only called to jump out, as in every `guard`, the jump returns through the frames in between instead
  of saving them. Built ahead of time, `fibc` got 9.84 times faster, a `guard` that raises 8.41 times,
  and one that returns normally 1.72 times. <!-- results.md §3.3, P6.2; design.md §31 -->
- Your Scheme stack in DevTools. One live Scheme frame is one JavaScript frame, named for its
  procedure and mapped by a source map to its place in your source. The system's own code is
  ignore-listed, so a step goes from your Scheme into your JavaScript and back without stopping in mine.
  <!-- design.md §19; README.md DevTools paragraph -->
- Interop compiled where you write it. A Scheme procedure is a plain JavaScript function in both tiers,
  and the two tiers share one value representation, so nothing is converted between them.
  <!-- design.md §24 row 1 --> A property read, a method call or a constructor call written in Scheme
  now compiles to the JavaScript operation at its call site: a property read got 8.9 times faster, and
  the methods of a JavaScript class defined in Scheme run compiled.
  <!-- results.md §3.3, P3.1 and P3.3 -->
- `async-lambda`, a Scheme procedure that can wait on a JavaScript promise, now a transformation
  written in Scheme. A call that doesn't have to wait got 4.99 times faster when escapes became cheap.
  <!-- results.md §3.3, P3.4 and P6.2 -->
- A faster interpreter, for code that isn't compiled and for the REPL and its debugger. Interpreted
  programs got 1.4 to 2.8 times faster in every class. <!-- results.md §4.4, "What moved", P7.2 -->
- Scheme's variables in DevTools' Scope pane, by their Scheme names, in Scheme's scopes. The compiler
  writes the source-map `scopes` and `ranges` of ECMA-426's scopes proposal for this. In Chrome 157 the
  pane uses them when Chrome is started with `--enable-features=DevToolsSourceMapScopesInSourcesPanel`,
  which is off by default. <!-- task 144; tests/devtools/stepping_tests.js -->

[TODO: DevTools screenshot. DevTools paused in compiled Scheme, showing the call stack with Scheme
procedure names, the `.scm` source with the current line, and a breakpoint.]

## How fast

[TODO: chart. Built-ahead-of-time Scheme-JS against Chez, Racket CS, Gambit to C, Gambit to JavaScript,
Hoot and plain JavaScript. Each bar the ratio to Chez's time, log scale, one group per workload class,
sorted by class, with the 95% intervals as error bars. Draw it from `stock-2026-12-07.jsonl`; the
figures below are from that stocktake, results.md §4.1.]

Built ahead of time, Scheme-JS's time divided by the other's, so above 1 means Scheme-JS is slower:

| class | against Chez | against Gambit→JS | against Hoot |
|---|---|---|---|
| call | 3.59x | 0.40x | 0.28x |
| fixnum | 1.56x | 0.14x | 0.23x |
| bignum | 0.86x | 0.014x | 0.0084x |
| flonum | 0.59x | 0.048x | 0.17x |
| list | 3.58x | 0.17x | 0.15x |
| vector | 2.55x | 0.12x | 0.17x |
| string | 1.53x | 0.066x | 0.013x |
| continuation | 7.32x | 0.18x | 0.044x |

<!-- results.md §4.1, sjs-ahead columns Chez, Gambit -> JS and Hoot; stock-2026-12-07.md -->

Each figure carries a 95% interval in the report; most are within 1 to 2% of it. <!-- results.md §4.1 -->
Floating point is faster than all three native compilers I measure, at 0.49 to 0.66 of Chez's,
Racket's and Gambit's C backend's time. <!-- results.md §4.1 --> A month ago, at the stocktake of
7 November, the same build took 2.05 to 6.04 times Chez's time outside bignums and continuations, and
31.7 times on continuations. <!-- results.md §3.4.1 -->

Against plain JavaScript, written as faithful translations of the same programs, it takes 1.43 to 2.70
times as long: 1.57 on calls, 1.63 on small integers, 2.63 on floats. <!-- results.md §4.1 --> These
aren't comparable with the figures I gave before, which were against a few hand-written kernels.
<!-- results.md §1.2, §4.1 --> Before the compiler, the interpreter took 650 times as long as plain
JavaScript on `fib(30)`. <!-- results.md §2 (R0): 6,524 ms against 10 ms -->

The interpreter, running your program over a compiled system, takes 0.15 to 0.48 of BiwaScheme's time
and 0.00066 to 0.061 of LIPS's, though both of those ran only some of the programs (BiwaScheme 32 of
57, LIPS 30). Against Gambit's interpreter it is still 1.3 to 7.5 times slower, depending on class.
<!-- results.md §4.3 -->

The compiler is also a benchmark. I added it to the suite as a 52nd program, `sjscompiler`, which
compiles 62 procedures of its own lowering pass each iteration. <!-- results.md §1.2 --> In October,
once the first iteration was set aside, it ran at 3.1 times Chez's time compiled up front and 2.7 times
built ahead of time, and compiling was worth 35 times on the compiler itself. <!-- results.md §5.4
(R155, 2026-10-14) --> [TODO: re-measure `sjscompiler` at equal counts against Chez after the
optimizer arc; the stocktake's own cells are at unequal calibrated counts, results.md §4.6.]

Five more programs are written in R7RS's newer idioms: records, `case-lambda`, multiple values,
promises, hash tables and `match`. I report them apart from the classic suite. Built ahead of time
they take 0.92 (`hash-text`) to 9.4 (`modular-adt`) times Chez's time. <!-- results.md §1.2, §4.5 -->

How these were measured: an Apple M1 Pro with Node v24.11.1, running the 51 programs of
`ecraven/r7rs-benchmarks`, `sjscompiler` and the five newer programs, at sizes I set where the upstream
ones were out of reach, each with its expected answer taken from Gambit. <!-- results.md §1.1, §1.2 -->
Every run checks its own answer before its time is kept. Each cell is the median of up to five runs,
each in a fresh process, timed inside the program with `current-jiffy`, so start-up and loading are
outside the clock. <!-- results.md §1.5 --> Classes are geometric means over the programs both
columns ran, and I never blend them into one number. <!-- results.md, "Reading the ratios" --> "Built
ahead of time" means `node repl.js --build` and then `node` on the result. "The tier" means
`node repl.js` with the compiler attached as the program runs, its compiling inside the timed region.
<!-- results.md §1.3 --> The full report, with every configuration and every other Scheme I could
install, is [here](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-12-07.html),
measured on 7 December 2026. <!-- results.md §4 -->

## Why continuations cost what they cost

Keeping Scheme frames on the JavaScript stack is what gives you the DevTools stack, and it has a
price. When a continuation is captured, every compiled frame beneath the capture saves itself as an
object on the way out, where a native stack like Chez's keeps its frames in place.
<!-- results.md §4.7 --> Before writing the compiler, I built two prototypes from one front end: one
with Scheme frames on the native stack, and one that keeps frames in an array, as Gambit's JavaScript
backend does. The native-stack design was faster on everything except capture-heavy programs, where
it was 1.2 to 1.5 times slower. <!-- results.md §3.4.6 (R10); novelty.md §2 --> I took that trade.
On the same engine, Gambit's JavaScript backend, which keeps its frames in an array, runs the
continuation programs in more than five times Scheme-JS's time (0.18). <!-- results.md §4.1 -->
Racket CS (1.72) and Gambit's C backend (2.40) are closer to Chez. <!-- results.md §4.1 -->

Most of the distance closed this month. When a continuation is only used to escape, the compiler
treats its `call/cc` as a region the jump returns to, and nothing is saved. That took the
continuation class from 23.2 times Chez's time to 7.32. <!-- results.md §4.4, §4.7 (P6.2) --> What's
left is mostly `ctak`, at 14.3 times Chez's time. One of its `call/cc`s is in tail position, where
R7RS needs the stack not to grow, so that one stays a full capture.
<!-- results.md §4.7; R219 --> How `call/cc` compiles, escapes included, is the subject of the next
post: [TODO: link to post 2].

## What's not done

- Continuations that are really captured. Getting close to native speed there would need heap frames,
  which would give up the DevTools stack, or WebAssembly stack switching.
  <!-- results.md §4.7; notes_for_writing.md, Open problems -->
- Code size. A small program built ahead of time is about 1 MB, 160 KB gzipped, but a page's bundle
  is about 7.9 MB (890 KB gzipped) before its Scheme runs. <!-- results.md §5.3 (task 99; the
  bundle as measured 2026-11-27) --> The resumable forms that re-enter procedures after a capture are
  47% of the libraries' generated code. <!-- results.md §5.3 (R132) --> Under the tier they're now
  made only when first needed, but the shipped libraries and programs built ahead of time still carry
  them all. <!-- design.md §5; task 143 -->
- Compile time under the tier. Before those resumable forms were made lazily, 20 or 21 of the 23
  programs in my corpus of other people's code ran slower with the tier than without it.
  <!-- results.md §5.4 (R167; compiler_plan.md:306) --> [TODO: re-measure the corpus with the tier
  after task 143 and the optimizer arc, and say how many still lose.]
- Speed off V8. In late November I ran the suite on SpiderMonkey and JavaScriptCore, and in Firefox and
  Safari. Compiled code took 1.5 to 2.6 times its V8 time on SpiderMonkey outside bignums and strings,
  and was faster than on V8 on JavaScriptCore except for floats. <!-- results.md §5.5 --> That was
  before this month's work, and I need to run it again. [TODO: state the minimum browser versions.]
- The Scope pane shows Scheme's variables only with that Chrome feature turned on, for now.
- Two R7RS gaps the compiler adds. A capture beneath an inlined primitive that the program has
  redefined is refused. So is a capture beneath such a primitive's own pending raise, though
  `raise-continuable` from `(scheme base)` works compiled. <!-- design.md §24 row 6, §11 -->
- No outside users yet. You could be the first.

## How it was built

I built the compiler over eleven weeks with an AI coding assistant, Claude Code.
<!-- novelty.md §10 (2026-09-18 to 2026-12-08) --> I kept an append-only log of the beliefs that turned
out to be false, 223 of them so far, each with the measurement that overturned it, and a plan that
ranks the work only by evidence. <!-- novelty.md §10 (R1-R223 by 2026-12-08) --> The process post is
[TODO: link to post 3].

## Credits and links

The continuation technique comes from Pettyjohn et al.'s *Continuations from Generalized Stack
Inspection* (ICFP 2005) and Joe Marshall's *An Unexceptional Implementation of First-Class
Continuations* (ILC 2009), which returns a sentinel instead of throwing. Florian Loitsch proposed a
separate re-entry version of each function in *Exceptional Continuations in JavaScript* (Scheme 2007).
Eric Thivierge and Marc Feeley's *Efficient Compilation of Tail Calls and Continuations to JavaScript*
(Scheme 2012) describes the explicit-stack design I measured against. Compiling escape-only
continuations specially is listed by Dimitrios Vardoulakis and Olin Shivers among the uses of their
analysis of first-class control (2011).
<!-- novelty.md, "Not new" table, §2, §3, §11; bibliography.md entries pettyjohn2005continuations,
marshall2009unexceptional, loitsch2007exceptional, thivierge2012efficient, vardoulakis2011pushdown -->
Thanks to the maintainers of `ecraven/r7rs-benchmarks`, and to the authors of every Scheme in the
comparison.

- Repository: [github.com/mark-friedman/scheme-js-4](https://github.com/mark-friedman/scheme-js-4)
  <!-- README.md -->
- Documentation: [TODO: docs URL]
- How `call/cc` compiles: [TODO: link to post 2]
- How it was built: [TODO: link to post 3]
- The benchmark report: [stock-2026-12-07.html](https://github.com/mark-friedman/scheme-js-4/blob/main/benchmarks/results/stock-2026-12-07.html)
  <!-- results.md §4 -->

If you use Scheme, try it on your own programs and file issues for what breaks. If you implement
Schemes, the `call/cc` post and [TODO: link to the paper] have the details and the measurements.
