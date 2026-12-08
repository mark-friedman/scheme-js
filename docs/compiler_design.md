# Compiler design

How the Scheme-to-JavaScript compiler tier works, and why it is built this way.

**This document can be rewritten.** That is the point of it existing separately: the design changes,
and it used to live inside an append-only log that structurally could not hold it — which is how a
list of three "known-broken things" stayed in the documentation for months after all three were
fixed.

Three companions, and the division is by lifetime:

| | lifetime | answers |
|---|---|---|
| this document | rewritable | how does it work, and why |
| [compiler_plan.md](compiler_plan.md) | living | what next, blocked on what |
| [compiler_findings.md](compiler_findings.md) | append-only | what did we believe that was false |
| [../CHANGES.md](../CHANGES.md) | append-only | what happened, increment by increment |

## What belongs here

Only the reasoning **no single module can own**. The calling convention spans the emitter, the
resumable form, the interpreter's frames and the runtime — no header owns it, so it is here. Why
`letrec` self-reference needs no box is one decision inside `lift.scm`, so it is in that file's
header and not here.

The rule is checkable, and it matters because module headers are the *freshest* rationale in the
project — the "comments must stand alone" convention forces them to be edited with the code.
Duplicating a header here would rot it. Where this document needs that detail it links.

---

## Why a compiler at all

`fib(30)` took 6.5 seconds against 10 ms for the same program in plain JavaScript, and a CPU profile
put **~95% of runtime in interpretive overhead and ~2.3% in the program's actual arithmetic**.
Gambit's *interpreter* was 27x faster than us, so being an interpreter accounted for maybe a quarter
of the gap and the rest was how ours was written. The full numeric tower — the thing the roadmap had
queued optimizations for — cost about 3x.

Full detail, including the measurements and the parts of that analysis later overturned, is R0 in
the findings log.

## Target: JavaScript source

Not a bytecode VM: writing an interpreter loop in JavaScript that V8 cannot optimize, in order to
avoid emitting JavaScript that V8 *can* optimize, is self-defeating on this platform.

Not WebAssembly: stack switching has not shipped, so Wasm offers no continuation primitive — the
same machinery would have to be built anyway, *plus* a boundary crossing on every JavaScript interop
call, which is constraint 1. Worth revisiting if stack switching ships.

## Calling convention B

The pivotal decision, settled by a bake-off (`experiments/stage2a/`) rather than by argument.

Non-tail calls use **the native JavaScript stack**, and when it gets deep the compiled frames on it
move to the interpreter's heap stack (see *Deep recursion*). Tail calls return a `TailCall` to a
**trampoline**, so tail recursion runs in bounded space -- except that a tail call to another
compiled procedure is made directly while there is room on the stack (see *Tail calls between
procedures*). Continuation capture runs a **cooperative
unwind** — Pettyjohn et al.'s generalized stack inspection, with Marshall's modification replacing
the thrown exception with a distinguished return value, which is what removes the technique's
historical weakness.

The alternative (A) kept every continuation frame in a JavaScript array under a trampoline: the
design of Gambit's JavaScript backend, which Thivierge and Feeley measured far faster than the
exception-based native-stack compilers of the time. Measured against B, it lost on both counts that
mattered. It was slower overall, 13.0x the interpreter against B's 17.5x, winning only the
capture-heavy programs, by 1.2-1.5x (R10). And **the JavaScript call stack would be one frame deep**,
so DevTools could never show Scheme frames, and the browser would have no debugger for compiled code
but a custom one (R11). Under B, one live Scheme frame is
one JavaScript frame, until the stack is deep enough that some move to the heap, and tail calls add
none beyond the room below. The bake-off's probe measured that shape. Each frame shows as its Scheme
procedure, and a source map puts it at its place in the Scheme source (*Compiled code in a stack
trace*, below).

The cost of B is procedure fragmentation, which is the next section.

### Compiled code in a stack trace

An engine names a frame, in an error's stack trace, a debugger's call stack or a profile, by its
function's `name`, and places it by its script's URL. Generated code would show every procedure as
`$proc`, at `eval at instantiate (host.js)`. So each fast and resumable form is made as the value of a
property keyed by the Scheme procedure's name, `const $proc = { "count-down": function (n) {...}
}["count-down"]`, which names the function as it is made (`named-function` in `emit.scm`); a nested
procedure shows as its name if a named `let` or an internal definition gave it one, and as
`anonymous`, the expander's name for it, otherwise. Setting `name` afterwards would read the same in a trace, but reconfiguring a function's
own property leaves all its properties slow to read (R110), and compiled code reads its callee's on
every call. V8 removes the object literal, so making a closure costs what it did.

A debugger shows a paused frame's variables by their names in the generated code, so a Scheme local
is named there as it was written, as near as JavaScript allows (`local-name` in `emit.scm`):
`items`, `found_p` for `found?`, `list_to_vector`, rather than the expander's `items_$12`. A
character JavaScript does not allow is spelled with a word, or with its code. A name need only be
unique in its JavaScript function, and each procedure the unit lifts is a function of its own,
beside its parent: a nested procedure's `x` and its parent's are both `x`, each in its own frame.
Two locals of one function spelled alike -- `x` bound twice, or `a-b` beside `a_b` -- are told apart
by a suffix on the later one bound, `x_2`, since a frame saved while both are live holds both by
name; a function's locals are named in the order the source binds them before any code is generated,
so a parameter, or a factory's free variable, keeps its name. Showing both as `x`, in nested scopes,
as DevTools shows JavaScript's blocks, is what the source map scopes do, below. And a name the
generated code or JavaScript already uses -- a reserved word, `arguments`, `undefined`, the runtime
`R` or a global's cell `C0` -- takes a trailing `_`. The emitter's own names all begin with `$` or
are a capital and digits, and no local's has a `$`, so the two never meet. DevTools' Scope pane shows
the generated names (`tests/devtools/`).

While the tier compiles for DevTools (`tier-compile-eagerly!`), a unit's source map gives the scopes
of its Scheme too, as ECMA-426's scopes proposal writes them (`scopes.scm` makes them,
`sourcemap.scm` writes them): the draft on the specification's `proposal-scopes` branch, which the
DevTools of Chrome 157 reads through its `source-map-scopes-codec`, with a `scopes` entry for each
source, null for one without, and the generated ranges in a field of their own, `ranges`, each naming
its scope by its source and its number among that source's scopes. The DevTools of Chrome 146 read an
earlier draft, one `scopes` string, and drops a map that has the current one whole, its mappings
too, so the tests run Chrome 157 (`.puppeteerrc.cjs`).
They are made from the unit's IR before its code is generated: a
function scope for each `lambda`, named for its definition or for the variable a `let` or `letrec`
binds it to, a block for each `let` -- the nested IR `let`s of one `let` of several variables are one
block -- and each `letrec` but a loop placed inline, and the file's, whose variables are the globals
the unit reads; each with its variables as the source writes them, `found?`, and none the system
made, named with a `%`. The emitter notes the scope each statement is emitted in, beside it as its
span is, and wraps each function, factory and the unit in the scopes they are; rendering then makes
the ranges of the generated code, whole lines but a function's, which begins at its head's
`function`: for each, the scope it is and, for each variable, the JavaScript that reads it there --
its local, through its box where a closure captures and assigns it, through the factory's parameter
in a procedure that captured it, a global through its cell -- or nothing where the code there cannot
reach it. A debugger reading them shows a frame's variables by their names in the scopes the source
nests them in, the compiler's temporaries left out. They cost a unit about 30% more to generate and
map, 0.37 ms over the self-host corpus, so only a debugger is given them; a unit without them is
rendered as before, a record a line where it conses a pair having cost every unit 4%. The Scope pane
of Chrome 157's DevTools shows them, and names a frame by them, in a browser run with the feature
`DevToolsSourceMapScopesInSourcesPanel` on (`--enable-features=`), which is off by default; without it
the pane shows the generated names. Chrome 146's pane never asked for them (R146). The tests drive the
pane's own resolver, `NamesResolver.resolveScopeChain`, with the feature on, and check that without it
the names are the JavaScript's. A macro's
expansion is no scope of its own: DevTools steps over source-mapped JavaScript by its mappings alone,
so marking one as a procedure inlined at its use would not let a step over the use go past the
template (R147).

Code generated as a program runs is given a `//# sourceURL=scheme:///<file>/<procedure>`, the file
being the one the procedure was read from, or else its library, or else `program`
(`source-url` in `driver.scm`), so a debugger lists each procedure's code as a source of its own.
The prebuilt tables are module code, placed by their module's URL, and named the same way.

And it is given a source map, which places each frame in the Scheme source. Positions ride from the
reader to the lines of generated code: the expander gives the core form of each form read with a
span its span (its `source`) -- an application's, an `if`'s, a `set!`'s, a quoted constant's -- and
gives a macro's expansion the span of its use when it has none of its own (`with-use-span` in
`src/core/scheme/expander.scm`), a template's pairs being made fresh; the lowering keeps a call's
span on the `call` node it makes and any other's beside the node, in a weak table (`node-span` in
`ir.scm`); and while the emitter emits a call, each statement it makes is noted as coming from that
span -- beside the statement, in a weak table, since every reader of a statement would otherwise
have to step over it. Any other node's span places the first statement of its code only, unless the
code of a node inside it comes first (`with-node-placed` in `emit.scm`): so a line of Scheme that
calls nothing -- a `set!`, a binding to a constant, a quoted constant, a named `let`, a macro's use
whose expansion calls nothing -- has code a breakpoint binds to, and the rest of a node's code -- an
`if` after its test's call, a binding after its value's -- is placed as the code around it is, since
a debugger stepping from the inner node to a line placed at the outer node's start would seem to
step back. A macro the system defines is so one stop, at its use, then the forms the use gave it, in
DevTools and in the REPL debugger alike. A variable or a number alone on a line has no span: the
reader gives spans to lists, vectors and quotes only, and a field on every pair for the rest was
measured and not added (task 53). A procedure renders as items, each a line, a line with its span,
or an indented group of them, so the function, the factory and the unit around it wrap what is
inside rather than copying it, and the unit's text is written once, listing each line's span
(`render-items` in `emit.scm`). Each line with a span maps, from its start, to the start of the span
(`sourcemap.scm`): a frame shows at the Scheme expression whose code holds its call. A function's
entry -- its declarations, its checks of its arguments and the stack, the resumable form's restoring
of its frame -- comes before its first expression and is placed with it (`with-entry-placed`), so a
step into a procedure stops showing its first expression, and a step over goes past the two as one.
A line with no span after an expression is part of that expression's code, and a debugger, given no
place for it, takes it as the line before. The factory's lines are not placed. What DevTools makes
of it -- breakpoints in a Scheme file, steps into JavaScript from Scheme and back and into Scheme
from JavaScript and back, never pausing in the system's code, which it skips as ignore-listed -- is
tested by driving DevTools' own front end in a headless Chrome (`tests/devtools/`). The map goes
into the script as a `data:` URL holding the JSON as it is: a URL's parser percent-encodes what it
must and the URL's body is percent-decoded, so only `%`, `#`, `?` and spaces in a file's name are
escaped. Only code read under a name is mapped. A page's scripts are read under names
(`html_adapter.js`): one with a `src` under its URL, which a debugger fetches, and an inline one as
`<page>#scheme-<n>`, whose text the page keeps (`source_texts.js`), for nothing could fetch it, and
the map carries as its `sourcesContent`. A file named by a URL is placed in the `scheme:///` URL by
its path. The prebuilt tables, which are modules, have maps of their own, beside them: the table
writer writes a module as pieces, its text and its generated code, each line of which carries the
span the compiler gave it (`render-tables-with-spans` in `scripts/lib/table_writer.scm`), and the
build makes the map of those spans, naming each file by its path from the module, holding its text,
and ignore-listing every one, being the system's (`write-tables!` in `scripts/lib/prebuild.scm`); a
span names its file only, which is found where the build finds the libraries' files, the shipped
libraries' names being each one file's. The bundle's map is chained to them (`tableMaps` in
`rollup.config.js`), so a frame of `map` shows in the system's `list.scm`, ignore-listed, and the
bundle's map is half what it was, the tables' generated code replaced by their Scheme. A program
built ahead of time gets a map of its own the same way (below).

## A compiled procedure faces JavaScript; its code faces Scheme

Every Scheme procedure is called the same way from JavaScript, whatever its tier: called as a plain
function, it converts its arguments into Scheme and its result out of it, and finishes its tail
calls, deep recursion and continuations before it returns, as an interpreted closure always has
(`Interoperability.md`, *Calling Scheme from JavaScript*). Compiled code wants none of that between
compiled procedures, so a compiled procedure is two functions:

- **the procedure**, which Scheme holds and JavaScript is given, made by `markProcedure` in
  `runtime.js` (`createCompiledProcedure` in `values.js`). Its plain call converts its arguments,
  calls its code directly and converts the value out; what the code leaves unfinished -- a pending
  tail call, frames to move to the heap, a continuation being captured, an exception -- it hands to a
  run of the interpreter the procedure's environment belongs to (the program's, or for the compiler's
  own procedures the compiler's), whose first step takes it up with the stack the call would have had
  in a run (`Interpreter.callCompiledEntry`, `CompiledEntryRemainder` in `frames.js`). Every call used
  to start that run, which cost JavaScript about half a microsecond a call; now only the calls that
  need it do.
- **its code**, the fast form, which is the procedure's raw entry, `SCHEME_RAW_CALL`, and takes and
  returns Scheme values, a pending `TailCall` or the unwind sentinel among them, the stack's record
  saying which (*What a call answers with*). Compiled code calls
  it: a call whose value is wanted always read the raw entry, and a direct tail call now does too,
  `(callee?.[$RAW] ?? callee)`, a primitive being its own. So does the interpreter, which holds Scheme
  values, and `callSchemeProcedure`, the public call that converts nothing.

The procedure is what `eq?` sees, what a global holds in a build ahead of time, what a move of
frames records to call again, and what carries `$compiled`, `$resume` and `source`; the code is never
a Scheme value. The tier's procedures and the libraries', restored from their prebuilt tables, are
closures run compiled instead (`runCompiled`): the global holds the closure, whose raw entry is the
code, so a self-call through the global is compared with the procedure and then with the raw entry
(*Loops*, below). A primitive is a single function, which converts
nothing.

What it cost, compiled, measured in `run_codegen.js` (best of five, alternated with the commit before): a direct tail call 1.0 to 2.4 ns, ten mutually recursive ones 56 to 77 ns, a tail call to a primitive 5.8 to 7.1 ns, from the second property load; making a closure 13.5 to 14.5-14.9 ns, from the second function, once every compiled procedure shared one `toString` rather than each being given its own, which had made it 17.5; calls whose value is wanted unchanged, since they always read the raw entry; recursion deep enough to move frames 5-7% slower; JavaScript calling a compiled procedure about 600 ns, as it costs an interpreted closure, where calling the code itself was 30 ns and wrong; the generated code 1.1% larger, 1.3-1.8% gzipped. On the canonical suite, compiled, best of two passes alternated with the commit before, every workload class within 1-2% (0.99-1.02), and `earley`, which makes many tail calls, 7-8% slower, measured alone three times.

**A procedure nested in another is its code alone** (task 142). A closure is made as often as the
code making it runs, and the two functions, the second with six properties, were most of what making
one cost. So a procedure compiled code makes nested in another is its fast form, marked as a
primitive is, as taking Scheme values, with its lambda's descriptor in place of `true`
(`SCHEME_PRIMITIVE`, `CompiledLambda` in `values.js`), and its own raw entry, as a primitive is: two
properties set as each closure is made, the descriptor made once with the unit (`render-factory` in
`emit.scm`). The raw entry is not optional: a call site loads it first, and as first built, with
none, `nboyer`, `sboyer` and `gcbench` ran 7-9% slower for the lookup that missed at each call,
which the store as each closure is made gives back. Compiled code calls it as it
calls a primitive, and so does the interpreter, which counts it compiled (`isCompiledProcedure` in
`values.js`, which knows both representations). What faces JavaScript for
it is made the first time the procedure crosses into JavaScript, as a value is converted for
JavaScript -- an argument to a JavaScript function, a property set, a value returned to JavaScript, a
callback handed to a timer, a promise or a class (`schemeToJs` in `js_interop.js`) -- and kept on it,
so that JavaScript sees one function for the procedure, and Scheme handed that function back takes it
for the procedure (`jsToScheme`). What crosses unconverted -- a procedure in a list JavaScript walks,
or what `callSchemeProcedure` returns -- is Scheme's own representation, a function taking and
returning Scheme values, as a primitive is (`Interoperability.md`). A unit's own procedure keeps both
functions: it is made once, and it is what a global holds.

## Every procedure is emitted twice

Straight-line JavaScript is fast and impossible to re-enter in the middle. So each compiled
procedure is emitted as:

- **the fast form** — ordinary JavaScript, what actually runs;
- **the resumable twin** — a state machine over that procedure's own call sites, entered as
  `($pc, $f, $r)`: the block to resume at, the frame saved, and the value the call it was
  suspended at returned.

The twin runs *only* during continuation reinstatement, so it is allowed to be slow. The cost is
code size at compile time rather than speed at run time: measured at 2.21x, against 4.09x predicted. Where the
tier compiles, though, compile time is run time: generating the twins was half of what the tier spent
compiling, and compiling is 41-64% of a short program's first run (R167).

**So the tier makes a twin when it is first needed** (task 143). Nothing the fast form does depends on
the twin: it numbers the points it suspends at, in the order it meets them, and finds what a frame saves
at each from its own statements (`fast-frames` in `liveness.scm`), and the twin, whenever it is generated,
resumes each point at the block of that number (`resume-block!`), its other blocks numbered after them.
Code the tier compiles -- and anything else compiled beside the running program -- has a stub where each
twin would be, which faces the runtime as the twin did: a saved frame names it, and the re-entry counts
are kept by it. Called the first time, the stub asks the compiler, through `R.lateTwin`, to generate the
twin from the IR its unit kept (`make-late-twin` in `driver.scm`); the twin is then a function of its
own, outside its unit, so the stub gives it, at every call, itself, and for the unit's own procedure
the procedure and its fast form, and the unit gave it once its factories, by which it makes the
procedures nested in it. What is left of the stub's cost is a call more at each resume. The prebuilt
tables, programs built ahead of time and code compiled for DevTools keep their twins, made with the
fast forms: the first two are written down once and run where no compiler may be loaded, and DevTools
reads both forms' scopes.

**A nested procedure's twin is its lambda's, not its closure's** (task 142). A closure is made as
often as the code making it runs, and a twin made in its factory was a second function made with each,
over the same free variables. So the twin, or its stub, is the unit's, made once, and a nested
procedure's frames save what its factory gives it -- its free variables, the `letrec` name it calls
itself by -- and the procedure itself, wherever its code reads them after the call
(`captured-by-frames` in `emit.scm`); the twin restores them with its own locals. A procedure that
never suspends has no twin.

The twin saves, when it suspends again, the frames the fast form saves, which hold at least what it
reads. The two are found apart, the fast form's over its own statements, so a twin generated later
checks that each frame holds every local its own liveness says it reads where it resumes
(`check-frames!`); a frame that saves more is only larger. Made with the fast form, a twin checks only
where the build steps that make the prebuilt tables ask it to (`check-resumable-frames!`), since the
check is a second liveness, which made builds ahead of time 2.5% longer: so every library procedure
and the compiler itself are checked as the tests run. A failure is a fault of the compiler's, which
declines the procedure where the twin is made with it and raises where it is made late.

One emitter produces both, in `src/compiler/emit.scm`, with a mode. Only control flow — `if`,
calls, captures, loop heads — depends on the mode; all expression emission — inlining, global
reads, temporaries — is the same code, so the two forms cannot drift apart in what they mean.
What must still agree exactly is temporary *naming*, because the fast form spills into a frame the
twin restores by name. They agree because each counts from zero and both walk the same IR in the
same order; getting it wrong once produced a nested `$fn0` that shadowed its parent's twin.

**Statements are data.** The emitter builds each statement as a tagged list, and each expression as
a list of text and local variables, and renders them last. So which locals a statement reads is
in the data rather than recovered by scanning the text — which is what liveness, below, needs. The
emitter is Scheme, written with SRFI 1, SRFI 151 and SRFI 152 like any other Scheme program, and it replaced
a JavaScript one after producing byte-identical output across the test suite, the benchmark
programs, the standard library and the compiler itself — except for frames that save less.

## The capture protocol

Owned by `src/core/interpreter/unwind.js`, deliberately on the interpreter side: the interpreter
must not depend on the compiler.

`call/cc` begins an unwind by returning a distinguished sentinel. `run` propagates it. Each compiled
frame on the way out **reifies itself** — saving its locals and which call site it had reached — and
the interpreter splices the resulting frames in where the tier boundary sat. Invoking the
continuation re-enters each compiled procedure through its twin at the saved `$pc`.

Multi-shot works because frames are copied rather than consumed. A resumed frame runs as compiled
code the interpreter called: it records the interpreter's stack for whatever the procedure calls
back into Scheme, as `continueApplication` does -- without it, a continuation invoked from a
resumed frame started from whatever stack was recorded last, and rewound into winds it was already
in, which the differential fuzzer found.

**A capture made by compiled code is finished by a driver of the runtime's own** (`drive` in
`unwind.js`, task 77), when nothing but compiled frames lies between it and the outermost run and
no debugger is on. The frames go on a list of the driver's, innermost first, which a continuation
shares rather than copies; each is resumed by calling its twin; and a continuation invoked from
compiled code running in the driver -- by a call or a tail call -- is taken by a jump, a plain
object thrown to the driver. The continuation is the interpreter's too: the run's stack beneath
the driver, copied once at the driver's first capture, with the frames on top, made only when
something else invokes it -- interpreted code, code inside a nested run, anyone after the driver
has returned -- and those take the interpreter's way, which runs the `dynamic-wind` thunks between.
A run clears the driver it starts beneath (`enterRun`), so no jump crosses one. Anything else an
unwind collects -- a nested run's frames, a capture made by interpreted code, a step taken again
for the debugger, and a move to the heap -- goes to `completeCapture` as before, the driver's
frames beneath it. Compiled `ctak` runs 1.65 times faster and `fibc` 2.5 times; `puzzle`, whose
capture holds frames in the driver while its whole search runs, 7% slower.

Moves to the heap stay with the interpreter, which hands each moved frame back to its run to resume
(`MovedFrames`): run inside a driver, what a move's frames go on to do -- in `earley` the rest of
the program -- took a fifth longer, all of it in garbage collection, the same cost that once made
resuming a moved frame from inside the frame holding it slower (R140).

**A frame saves only what is live where it resumes** (`src/compiler/liveness.scm`). Saving every
local at every suspension point was quadratic — frame literals were 57% of all generated code in
the benchmark corpus — and a frame only needs what can still be read after it resumes. Three
properties make that safe, and they belong to three different modules, which is why they are
recorded here:

- **The analysis runs over the generated statements, not the IR**, because what must
  survive a suspension includes JavaScript temporaries the IR has no name for: in
  `(list (one) (capturer))`, the result of `(one)` is live across `(capturer)`. The statements are
  data with every local marked, so a local's name inside a string literal is not a read. The fast
  form's frames come from its own statements, which are structured -- an `if` with its arms, the
  loops and labelled blocks a `break` or `continue` leaves -- and the analysis follows the structure
  backwards, going round each loop until nothing more is live at its head; a loop inside another
  starts from its last answer, or a loop nested n deep would be gone round 2^n times. The twin's
  frames come from its blocks, as below, for the frames it saves itself.
- **A spill reads what is live at its resume block.** A capture has no ordinary control-flow edge
  to the code after it — it spills and returns, and the frame is the only path. Treat the spill as
  anything less and a value read only after a capture is judged dead before it.
- **No nested function closes over a frame's locals by reference.** Lambda lifting hands every
  nested procedure its free variables as factory arguments, so creating one is a visible read. An
  inline closure could instead read a local whenever it was *called*, invisibly; the emitter has
  no way to write one, since every nested lambda is lifted.

The twin's analysis is ordinary backward dataflow over its blocks, with each set of locals an exact
integer holding a bit per local (SRFI 151). A guarded jump inside a block -- a tail call to the
procedure's own global, which loops while the global still holds it -- is a path of its own, whose
assignments kill only on it; counted as reads, they made the copies a jump takes of its arguments live
at every call before it. The sets are integers because a large procedure has hundreds of locals live across
its call sites, and kept as lists, where each union tests every member of one set against the
whole of the other, the sets were a sixth of what compiling cost the canonical programs under the
tier.

**A temporary an expression writes and reads itself is text, not a local** (`scratch!` in
`emit.scm`): the value an inline field read holds while it tests it for a number, the record an inline
constructor fills in. Liveness sees no write inside an expression, so as a local such a temporary was
read with nothing written before it: live where the procedure starts and at every call before it, and in
a loop at every call in every arm. Since no call that could suspend comes between its write and its
read, no frame needs it. A tail call's entry, written and read inside the tail statement, is left out of
what the statement reads for the same reason.

The restore side is unchanged and names every local. One that was not saved destructures to
`undefined`, which is safe precisely because it is dead there.

**A frame is made by a constructor, never as an object literal, and resumed as it was saved.** Each
unit declares a constructor for each set of locals its frames save --
`function $S0(a, b) { this.a = a; this.b = b; }` -- and a spill makes its frame with it
(`frame-object` in `emit.scm`); the runtime's records of a saved frame and of the frames a driver
keeps are classes (`SavedFrame` and `FrameLink` in `unwind.js`). V8 keeps statistics by the place each
literal is made, its allocation site, and once nearly everything a site made has survived a scavenge,
allocates what is made there in the old generation, which only a full collection frees. With the
system loaded the heap is larger and a scavenge comes while more frames are held, so V8 tenured the
sites that save frames: the same build of `ctak` took 1.38 s run in a process that had loaded the
system first, 0.98 alone, and in-process `ctak`, `fibc` and `puzzle` took 1.3-1.5 times their built
time. An object a constructor makes has no allocation site. The constructors are functions rather than
classes because a unit declares them every time it runs, and V8 makes a function's prototype only when
it is first asked for: as classes, the libraries' two thousand added 7 ms to the CLI's start, as
functions 2. The twin is given the value the call returned as an argument of its own, so a resume hands
it the saved frame itself: the twin reads the frame into locals and never assigns it, so a continuation
invoked again finds it as it was saved, where each resume once copied it to add the value. It costs
compiling: the generated code is 3.6% larger, and the tier took 2.9% longer compiling the canonical
programs (`benchmarks/results/frame-constructors-2026-10-18/`).

**Compiled and interpreted code may alternate any number of times beneath a capture.** An
interpreted procedure that compiled code calls runs in a nested run of the interpreter on the
JavaScript stack, starting on a copy of its parent's frame stack and a sentinel. A run compiled code
called passes an unwind on (`Interpreter.unwindsOut`): it adds its own frames -- those above its
sentinel -- and returns the unwind sentinel, and the compiled code that called it saves itself as any
compiled frame does. The first run that cannot pass it on stacks everything in order: compiled
frames, the frames of the run they called, the compiled frames that run called, and so on inwards.
This used to be refused past one boundary, and that shape was reachable with no user code compiled:
an interpreted procedure passed to the compiled `for-each`, calling the compiled `map` with an
interpreted procedure that captures.

**A run passes the unwind on only if its compiled caller can pass it on in turn** -- only if
`flushable` was true when the caller called, so that no JavaScript caller sits beneath it. JavaScript
that is not compiled code -- the file procedures calling a procedure back, `js-invoke`, a class
constructor, a promise's executor -- cannot save itself, so a run such a caller started finishes the
unwind, and the continuation leaves out the JavaScript caller and anything beneath it that the
interpreter did not run, exactly as it does with no compiled code anywhere. It works as an escape,
which is how `guard` uses it; resumed after those frames have returned, it resumes without them. Before
this, the unwind was handed to such a caller as a return value, which produced a wrong answer rather
than a refusal: 11 for `(+ 1 (+ 100 ...))` with the capture beneath `with-input-from-file`.

One shape is **refused rather than answered**: a capture beneath a redefined inlined primitive, whose
expansion is not a call site the resumable form splits at. `R.callBinding` marks the state
(`refusesCapture`), and the sentinel of the run it starts carries it to `call/cc`.

## Continuations used only to escape: regions

Most continuations are only ever called, to leave a computation early -- `guard`'s among them,
since `guard` is `call/cc` around `with-exception-handler` -- and a capture saves and resumes every
compiled frame beneath the `call/cc` for them whether or not they are called. `escape.scm` finds the
`call/cc`s whose continuation can only be called within the extent of the call, and those are
compiled as regions: a call of the runtime's `callWithEscape` with the receiver, which calls it with
an escape procedure holding a token for the region.

The escape returns rather than throws. Called, it goes back to the winds and handlers the region was
entered with, records its token and value, sets the stack's record as a pending call does, and
answers the unwind sentinel; each compiled frame it returns through finds the record set, as it
would for a capture, and passes the sentinel on without saving itself; and the region holding the
token takes it. A `throw` was the first design, and measured by hand it ran `fibc` 8x slower than
the capture it replaced: V8 charges about 4 µs for a throw through compiled Scheme (R217).

A region's frame is not always on the JavaScript stack when its escape is taken. A capture or a move
to the heap begun inside the region saves the region with the frames it saves, a frame of its own
whose locals are the token, and a driver or a run of the interpreter holding it takes the escape
there, dropping the frames above. JavaScript that is not compiled code cannot be returned through,
so an escape that meets it is thrown past it, as a plain object (`EscapeJump`), to whatever lies
beneath that holds the region. The analysis's part is to make sure something always does: `k` only
called, or handed to a procedure of the unit that only calls it, or free only in lambdas that run
within the region's extent; and no region in tail position where the receiver's tail call would
release a frame the region keeps. What it relies on of the library and the unit it takes as cp0
takes a global, so that the code falls back should one change.

Built ahead, `fibc` ran 9.84x faster and `ctak` 2.44x; a compiled `guard` whose body returns 1.72x,
one that raises 8.41x, one entered 20 calls deep 3.88x. `ctak` keeps one capture in four: its
`call/cc` in tail position, whose receiver's tail call leads back to it (R219).

## Operands in the interpreter's order

A call's value is a statement and a temporary in generated code, but a global read, a boxed local's
read, or a sequence ending in either is an expression, written into the call that uses it -- and
so evaluated after every operand to its right. R7RS leaves the order of a call's operands
unspecified, so that was Scheme; but the interpreter evaluates the procedure first and then the
operands left to right, and it is the reference semantics. A program that depended on the order --
`(list g (f))` with `f` assigning `g` -- gave a different answer compiled. So `emit-operands!` puts
such an operand into a temporary before any later operand that could have an effect -- anything but
a literal, a variable or a lambda. A literal and an unassigned local are left as they are, since
nothing can change them. The differential fuzzer found this in its first long run: six programs in
5,000, one cause.

## `this` in compiled code

`this` is the receiver JavaScript calls a procedure as a method of -- a class's constructor and
methods read their fields through it. The interpreter binds it at each application while a method's
call runs (`registers[THIS]`, `frames.js`), so a procedure the method calls sees the method's
receiver, and a procedure made during the call sees, called after it, the receiver it was made
under. Compiled code does the same with a cell the runtime keeps, the receiver of the call running
(`methodReceiver` in `values.js`): each run of the interpreter sets it to its own for as long as it
runs, and so does each way JavaScript calls compiled code with a receiver, each putting back what
it found; and a nested run that compiled code starts by calling an interpreted closure is given it,
as one run of the interpreter would be. A lambda that reads `this`, itself or in a lambda inside
it, takes as it is entered the receiver running, or else the one the lambda around it took
(`receiver-binding` in `ir.scm`, `R.thisAt`), into a local that frames save and closures capture
like any other; a read of `this` is of that local, and where there was no receiver, an unbound
variable, as in the interpreter (`R.thisOf`). Procedures that never read `this` pay nothing.

## Raising from compiled code

`raise`, `raise-continuable` and `error` do not raise: they return a pending raise, a `TailCall`
whose function is a `RaiseNode`, for their caller to perform. The interpreter performs it by
running the node, which finds the handler on its frame stack, runs the `dynamic-wind` after-thunks
on the way, and pauses first if the debugger breaks on exceptions. Compiled code has no evaluator,
and continues any pending call by calling its function; so a pending raise that reached compiled
code where it wanted a value -- the argument checks in the compiled library's `length`, `assv` and
`member` -- used to fail with JavaScript's "args is not iterable".

It is now performed by **throwing it to the nearest interpreter run**, which performs it from
where it called compiled code. `RaiseNode` has a raw entry, as an interpreted closure does, and a
pending raise carries the exception as its arguments, because a raw entry is called without a
receiver (`src/core/interpreter/ast_nodes.js`). This is exactly the raise the interpreter would have
performed, for one reason: **compiled frames never hold a handler or a wind.** A procedure that names
`with-exception-handler`, `guard`, `parameterize` or `dynamic-wind` is not compiled, so everything
in force where compiled code raises is on the frame stack of the run beneath it. The compiled
frames the throw leaves are abandoned, which a raise that cannot return does to them anyway.

What is thrown is what a raise nobody handles throws, so JavaScript calling a compiled procedure
directly, with no run beneath it, receives what it would have from an interpreted one.

A **continuable** raise is refused, with an explanation: a handler that returns would deliver its
value to the frame that raised, which is compiled and which the throw has left. Compiled code only
meets one when handed `raise-continuable` as a value.

**Calling a non-procedure** is reported as the interpreter reports it, not as JavaScript does --
naming the temporary that held it, "$t0 is not a function", or, for the empty list, which is `null`,
failing to read its raw entry. Where a call's value is wanted, the callee is tested for being a
function first, as a statement of its own. It runs on every such call, so the form was measured:
folded into the call expression it made `divrec` 9% slower; as a statement it costs 2-4.5% on the
programs made of calls between compiled procedures, and a few nanoseconds a call. Catching the
call's failure in a `try` instead cost those nothing and a call into an *interpreted* procedure 15% --
the call the compiled library makes to a program's callbacks, which is the browser's common case --
so it lost. A tail call already reported a non-procedure, in `R.tailCall`.

## Boxing, and why copying was wrong

A spilled frame copies each local's value, but Scheme *shares* the binding: an assignment made after
a continuation is captured must be visible when that continuation is invoked again, and to every
closure over the same variable. Copying is right for temporaries, which are always written before
they are read, and wrong for anything the program can name.

So an assigned local is held in a one-element array, and a spilled frame copies the reference.
Measured cost: 2–7%. The alternative — declining every procedure with an assigned local — cost
16.05x on the declining-cost vector against 4.40x for boxing.

Which locals must be boxed is decided in one place, `src/compiler/lift.scm`, from walks over
the IR. That includes cases lowering has no view of: `letrec` names a sibling refers to, and
internal definitions a nested procedure refers to.

## A body's definitions

A body's internal definitions mean `letrec*`. Lowered as written, each was a variable assigned where
its definition is, boxed if a nested procedure refers to it, so a loop written `(define (loop i) ...)`
was a closure in a box, called through the box, where the same loop written as a named `let` is placed
inline. So `lower-body-in` in `ir.scm` first binds the definitions whose values are lambdas, and whose
names are never assigned, as `letrec` groups (Waddell, Sarkar and Dybvig, *Fixing Letrec*,
Higher-Order and Symbolic Computation 2005, bind a `letrec`'s lambdas together; the partition into
components is Ghuloum and Dybvig's, *Fixing Letrec (reloaded)*, Scheme Workshop 2009, here for lambdas only):
one for each strongly connected component of the graph of which refers to which (Tarjan), each placed
just before the first of the body's other forms that needs it, after the groups it needs. Making a
closure has no effect anything could observe, so binding one sooner than written changes nothing a
program can see but a variable read before its definition has run, which R7RS calls an error. A
definition whose value is a literal, of a name never assigned that nothing before it refers to, is
bound by `let` around the forms after it, so a reference to it is the literal and a procedure that
refers to it captures nothing; a continuation run again binds it to the same literal, which nothing
can tell from assigning it. The other definitions stay where they are. A `letrec` group is what the rest of the compiler already
makes fast: a name boxed only where a sibling refers to it, a reference to itself free, a single loop
entered by the body's tail call placed inline. `letrec*` is a body of definitions (`macros.scm`), so
it is treated the same.

The arrangement is paid for in the lowering's own time, which the tier spends as a program runs, so
it does little: a body that defines nothing is lowered as it is, after one look at its forms; each of
the others is walked once for the names of both kinds it mentions; the definitions' values only if
there are two procedures to order or a literal to place; and the last form, which follows every
definition, only if more than one of the groups no earlier form needs is needed by none of the others
-- with one such, all of them are bound around the last form in the order they need each other, that
one innermost, so that a loop the form enters is the group directly around it.

Internal definitions keep the names they are written with -- the expander binds them unrenamed -- and
the emitter names a function's locals by their symbols. Two bodies of one procedure that defined the
same name, such as a procedure's and that of a `(let () ...)` inside it, which is placed in the same
JavaScript function, shared one variable, and the inner definition's value replaced the outer's. A
body that defines a name another body of the procedure defined first now renames its own definition
(`definition-renames!`), to the name with `_$0` and a number after it, a shape the expander's renaming
never makes.

## Multiple values

A procedure returns several values as one `Values` object, holding them in an array, and one value as
itself, so a call site that wants one value needs to know nothing. Compiled code cannot call
`call-with-values`: the primitive returns something only the interpreter can continue, and a
pending consumer would sit in a frame a captured continuation could not restore. So the lowering does
what it does (`lower-call-with-values` in `ir.scm`). Where both operands are lambdas written in place,
which is how `let-values`, `let*-values`, `define-values` and `receive` write them, neither lambda is
made: the producer's body runs where the call is, then the consumer's, its parameters bound like a
`let`'s (Ashley and Dybvig, LFP 1994, in spirit). Values the producer writes, `(values e ...)`, as
many as the consumer takes, are the consumer's arguments, with nothing allocated. Any other producer's
result is taken apart by the runtime -- the value itself for one parameter, otherwise the `Values`'
own array, its length checked as applying the consumer would check it, with the message the
interpreter gives -- and the parameters read from it. The producer must take nothing and define
nothing, so that its body means where the call is what it meant inside it, and neither body may read
`this`, which inside each is that lambda's receiver. Otherwise the call is `(apply consumer
(%values->list (producer)))`, the producer's call an ordinary call site, each operand that is not a
lambda written in place checked first, as the primitive checks it.

Run in place, the consumer's body is in tail position where the call is, so a loop whose looping call
is in a `let-values` -- a named `let` receiving each step's values -- is a loop the lowering places
inline; and a continuation captured in the producer, run again, resumes in the procedure, where the
values it is given are taken apart as the producer's were. The values a procedure returns are still
allocated, as a `Values` and its array, made where `(values e ...)` is written rather than by the
primitive (`values-expansions` in `inline.scm`): Ashley and Dybvig return them in registers, which here would
mean a value standing for "the rest are in the runtime's registers", and every caller that does not
take values apart -- the interpreter, a primitive, `dynamic-wind`'s after thunk running between a
producer's return and its consumer -- having to make them a `Values` before anything else runs.

`let-values` binds every clause's formals to temporaries and the formals to the temporaries once every
producer has run, as R7RS 7.3 expands it, so that no producer sees another clause's bindings; one
clause needs no temporaries.

## Lambda lifting

A procedure is emitted twice, and so is every procedure nested inside it, once within each form of
its parent — so a lambda at depth *d* appeared about 4^d times. Measured at 4.2x per level.

Each nested procedure is now emitted **once, at the top level**, as a factory over its free
variables, created with `$t5 = $mk$fn0(a, b)`. Variable *references* do not change, which is what
makes it cheap: the inner function closes over the factory's parameters, which already have the names
its body used. Code size becomes linear in the program rather than exponential in its nesting.

Free variables can be passed by value because an unassigned one cannot be observed to differ from a
copy, and an assigned one is already a box — so what is passed is the box. `letrec` is the whole
difficulty and `lift.scm`'s header explains it.

## Loops

The trampoline costs an allocation and a return per tail call, and a loop is a tail call per
iteration, so two shapes are compiled as JavaScript loops instead. Both are decided by lowering, in
Scheme, and handed to the emitter as flags on the IR:

- **A tail call to the procedure itself** reassigns the parameters and jumps back to the top:
  `continue` in the fast form, `$pc = 0` in the twin. For a procedure bound by `letrec` or an internal
  definition this needs the name never to be assigned. For a top-level procedure calling its own
  global, the jump is guarded on the binding, since the global can be redefined after compilation:
  on the global holding the procedure, as a build binds it, or a closure whose raw entry is its code,
  as the tier and the libraries' tables bind it (`self-loop-test` in `emit.scm`). Guarded on the
  procedure alone, the jump was never taken but in a build, and `takl` under the tier took twice its
  time built ahead of time. Where the procedure's entry asks whether calls must go to an interpreted
  closure instead (*A way back to the interpreter*, in `emit.scm`), the guard asks it too, since a
  loop does not pass through the entry.
- **A `letrec` loop entered once** — a named `let`, a `do`, the loop inside `assq` — is emitted
  inside the procedure that enters it, when its name is only ever called by that entry and by its own
  looping calls. Its parameters become the enclosing procedure's locals and entering it allocates
  nothing. Without this, each call of `assq` still made a closure and a `TailCall` to enter a loop
  that usually runs twice.
- **The same loop where its value is wanted**, not in tail position: `(+ 1 (let loop ...))`, or a
  loop in another's body that the outer loop goes round after. Each way out of its body puts its value
  in a temporary and leaves: a `break` out of its labelled `for` in the fast form, a jump to a block
  after it in the twin (`emit-return!` and `form-exit` in `emit.scm`); the code after it goes on from
  there. `inline-loop?` in `ir.scm` marks such a group `value` rather than `#t`, and a call inside it
  to a loop around it stays a call: a jump would skip the code after the inner loop. Before this, a
  loop inside another's body was made as a closure on every turn of the outer loop: `simplex`, whose
  matrices are 6 by 5, made 41 closures for its 20 loops. Of the canonical suite's 449 loops, 141
  are of this shape, 47 of them inside another loop; of the corpus's 1,011, 159
  (`benchmarks/results/loop-shapes-2026-11-25/`). Such a loop is not run on raw doubles (below):
  that copy leaves only by returning.
- **Nested value-position loops, lifted flat.** When a value-position loop itself contains an inner
  placed loop, inlining the outer loop too stacks multiple loops into one JavaScript function, which
  can push the enclosing function past JavaScriptCore's 10,000-byte caller inlining budget (or
  60,000-byte FTL compilation budget, as in `fft` and `simplex`). `inline-loop?` marks such a group
  `lifted`: emitted as a flat unit-level helper taking its free variables and loop parameters
  directly, with no closure factory, no closure context, and no suspension/trampoline protocol when
  the helper is pure (`emit-lifted-loop!` and `render-lifted-loop` in `emit.scm`).

A loop placed inside its procedure is that procedure's code, so a tail call from its body to a loop
around it -- the one it was entered from, or the procedure itself -- is a jump too: to that loop's head,
by the label of the loop it names, as long as every loop between is placed inside as well. Whether one
is is known only once its group is lowered, so such a call is tagged as it is seen and settled as each
group around it is decided (`settle-enclosing-jumps!` in `ir.scm`): dropped if the group is a procedure
of its own, a jump once the group directly inside its loop is placed inside. Without it, a loop over a
list inside a loop over another, the inner one ending by going round the outer, made the outer loop a
procedure of its own and every turn of the inner a trip through the trampoline back to it: an
evaluator written in Scheme, whose loop over an application's operands ends by going round its main loop
(on the branch `evaluator-in-scheme-investigation`), ran two and a half times slower without it.

Reassigning parameters in place is sound only because every nested procedure is lifted and receives
its free variables by value, or by box: a closure made in one iteration holds that iteration's values.
Each iteration re-runs what a fresh call would — boxing the boxed parameters and making the boxes for
internal definitions — so no two iterations share a binding.

**Loops on raw doubles.** An inexact integer is a box, so a loop whose variables are inexact reals
allocated whenever one landed on an integer, and V8, finding a variable sometimes a double and
sometimes a box, stopped holding it in a register. So the fast form runs a second copy of such a loop
first, on raw doubles (`emit-loop-copy!` in `emit.scm`): one whose body calls nothing but inlined
primitives and itself -- so no continuation can be captured in it, and no frame of it is ever
reified -- holds an inexact constant, and whose variables provably stay inexact, found as a fixed
point over its looping calls, with the `let`s in its body and the locals bound outside it that those
need. It is entered when those variables arrive inexact and its operators are intact, and unboxes
them; the ordinary loop follows it. Nothing inside it boxes or calls: a way out breaks out and its
return, boxing what it returns, is made after the loop (`deferred-exits`); an operator rebound
mid-loop breaks out of a block whose end boxes the variables, and the ordinary loop goes on from
there; and the test that the operators are intact is JavaScript's boolean, not a Scheme value. A box
made in a branch inside the loop, even one that never ran, made `sumfp`'s loop seven times slower,
since V8 compiles such a loop as it runs and then stopped holding its variables raw (R120). The cost
is the compiler's size: the analysis and the emitter are about 600 KB of its prebuilt image.

**And on small integers.** The same copy holds the loop's small integers, those in 32 bits: its
variables that arrive so and that each looping call passes a sum or difference of such values, and
the locals bound outside it that it adds, subtracts or compares with them -- only those: a flonum
bound a loop on raw doubles compares a double with, tested too, kept that copy from being entered.
Every arithmetic
expansion tests its operands twice -- small integers, or else numbers whose result needs no deciding
-- and calls the general operation if neither holds; that call, never made, or the second test alone,
made V8 keep the loop's integers tagged and recheck them at every step: `sum` took 2.3 times as long,
`mbrot`'s counter 1.6 (`benchmarks/results/slow-paths-2026-11-26/`). In the copy they are tested as
it is entered and at the head of every iteration, and `+`, `-` and the comparisons of them are
JavaScript's operators alone, since the sum or difference of two small integers is exact, and of
sums nested up to `small-depth-limit` deep. When one no longer is small, the copy leaves at the head
of the iteration -- nothing of it has run, so nothing has to be undone -- and the ordinary loop goes
on from the same values, which need no boxing: they are Scheme's exact integers already. A copy is
made when some variable of the loop can be held small, with no inexact constant needed -- but a loop
with no doubles gets none when it does arithmetic on anything else: holding only the counter of its
loop on complex numbers, `mbrotZ`'s copy gained nothing, and the second copy of the complex
arithmetic took V8's budget for inlining into the procedure, 12% slower built ahead of time. As it is
entered the copy makes each small variable a 32-bit integer, `i = i | 0`, the value it already has:
V8 then knows it for one at the head of the loop and drops the test there. Without it V8 knew the
variable only where it inlined the procedure into a caller that showed what it was given, and
elsewhere kept the test, which cost `sum` built ahead of time all the copy gained. A copy with no
doubles returns from inside the loop, as the ordinary loop does, having nothing to box.

**And on complex numbers.** A loop over an inexact complex number -- `mbrotZ`'s `count`, which
iterates z := z*z + z0 -- made a `Complex` for each product and each sum, through the runtime's
generic arithmetic. Its copy holds such a number as its two parts, each a raw double (`complex.scm`).
Rather than teach the copy a second kind of value, the loop is rewritten for it: each local held so
becomes two locals, its parts; `real-part` and `imag-part` of it become the part; and `+`, `-` and
`*` of two such numbers become the arithmetic of their parts, in the order the runtime does it for
two inexact complex numbers (`mulComplex`'s `ac - bd` and `ad + bc`), so that the copy computes the
ordinary loop's doubles to the bit. The copy's own analysis then holds the parts raw, and the guards
at the head of each iteration include `real-part` and `imag-part`, which the copy reads as it reads a
local. A local is held so only where each of its uses is one of those -- a part read, an operand of
that arithmetic beside another such number, or the value passed back to the loop for a variable held
so -- and some use is: a variable only passed back as it is stays a Scheme value, or the copy would
be entered only when it arrived complex. A number combined with a real is not held so: the tower
multiplies a real by a complex number as `(a*re, a*im)`, which differs from the product of two complex
numbers in the signs of zeros and in NaNs. The copy is entered when each number held so arrives an
inexact complex, and makes one again only as it leaves.
Built ahead of time, `mbrotZ` ran 5.7 times as fast (`0.486 -> 0.085 s`), two-thirds of the way to its
ceiling by hand (`0.057 s`), which held `count`'s first point, `(+ z0 (* z step))`, raw too: a real
times a complex number, outside the loop, still computed through the generic arithmetic at each call.
In `run_codegen.js`, a point inside the set, 64 turns, took 177 ns where it took 2,400.

**And loops that write vectors.** `fft`'s innermost loop reads four elements of a vector of inexact
reals, multiplies them by two reals bound outside it, and writes four elements back. Its elements are
boxes wherever they are integral, `0.0` among them, so all its arithmetic went through the generic
operations, and it had no copy at all: its way out is the next turn of the loop around it, which a
copy cannot run. A copy can leave only before an iteration has done anything that can be seen, since
the ordinary loop runs the iteration again from its head; so the loop is rewritten for its copy to
read first (`writes.scm`). An element that is an operand of `+`, `-` or `*` beside a real -- a local
bound outside the loop, tested inexact as the copy is entered, or one a `let` binds, or an inexact
constant -- is read as a raw double into a `let` of its own, before the expression that reads it and
before the iteration's first write; the read leaves for the ordinary loop where the vector is not
one, the index is outside it, or the element is not an inexact real. A read the loop makes after a
write is moved above it only where its index can never be the written one's: the indices are sums
of locals and constants, and their difference is a nonzero constant or a sum of locals bound outside
the loop, tested nonzero as the copy is entered -- in `fft`'s, `mmax` not 0, 1 or -1 -- or the read
is of another vector, tested not to be the same one. A `let` bound to such a sum is written into its
uses, so that an index computed from the loop's counter is a small integer as the counter is, and
every index read early or tested must be one the copy holds small, so that computing it early cannot
raise an error. A way out of the iteration through code the copy cannot run -- a call of a procedure,
the next turn of a loop around it -- becomes a leave. What the copy writes it boxes, as the ordinary
loop would, and a write that fails raises its error in place, after the writes before it, as there.
A comparison does not make an element a double: a library loop comparing a vector of line starts with
a position, an exact integer, would have left at its first read every time. Built ahead of time,
`fft` ran 3.45 times as fast (`0.169 -> 0.049 s`), within 4% of the same copy written by hand.

**In variables of its own.** What the copy holds raw or small it holds in variables of its own,
named for their locals -- `i_small`, `x_double` (`copy-variable!`) -- filled as it is entered and
given to the ordinary loop's variables, boxed if raw, only as it leaves; a local bound outside the
loop is left as it was, and a `let` in the copy holding a raw double has one too. JavaScriptCore
predicts a variable's type from all its uses, and a variable shared with the ordinary loop, which
holds the same local as any exact integer or as a box, it took for either: wherever it inlined the
loop into the caller, the copy's test at the head of an iteration made `sum` 3.2 times as long, in
Safari as on the shell (R182). An `if` in the copy tests a comparison's value as it is, a JavaScript
boolean, rather than against `false`, which JavaScriptCore did not fuse with the comparison
(`boolean-test?`). V8 runs every form alike. A debugger stepping through the copy shows a local
under its copy's name there, and the ordinary loop's variable as it was when the copy was entered.

A debugger steps through the copy as through the ordinary loop: the value of each arithmetic or
comparison in it is set in a statement of its own, placed at its call, and the test at the head of
an iteration is placed where the body's first statement is, so that a step from the last of the
loop's steps goes to its test and not back to the loop's start (`tests/devtools/stepping_tests.js`).

## Procedures on raw doubles

A loop runs on raw doubles in a copy of itself (above); a procedure does in a second entry, `$proc$d`
(`raw.scm`). The first, task 88's, was for a procedure whose every value is inexact and that calls
nothing but itself -- `fibfp`'s. P6.4 made it for any procedure that only computes: one that reads its
locals, globals, vectors and pairs, does arithmetic, builds vectors and lists, and calls itself and the
unit's other such procedures. `ray`'s `sphere-intersect` is the case it was made for: its spheres'
centres and its eye are integral inexacts, so boxes, every inline expansion missed on them, and half
its time went to the runtime's generic `sub`, `mul` and `add`.

**A second entry, not types in the fast form.** The fast form has to take any value, and to save its
frame and resume. The entry takes only what it can, and gives up on anything else -- an exact integer
where it took an inexact real, a complex number, a symbol, an index out of range -- by a throw back to
the attempt that called it, after which the fast form makes the call the ordinary way from the start.
That is sound only because nothing the entry did can be seen: it writes nothing, makes no closure, runs
no loop and calls nothing but other entries, which are the same. So it can take a value for an inexact
real with no slow path at all, the slow path being the whole fast form.

**Exactness is R7RS's contagion.** An operation with an operand that is a raw double, or an inexact
constant, is done on doubles, its other operands taken for the reals they hold, since R7RS makes the
result inexact. Arithmetic on Scheme values alone is done on doubles only if each is an inexact real,
so that two exact integers are added as integers: `norm` of an exact point stays exact. A negative
number's square root, which is complex, and a division by an exact zero, an error, are not taken.

**Entered from beside the fast form.** The fast form tests each argument the entry holds raw for an
inexact real -- a number for not being an integer, anything else for a box -- and, unless calls are
skipping the entry, calls `$proc$h`, the attempt, which calls the entry and makes its answer a Scheme
value, or answers `R.rawNo`, and the fast form goes on. The attempt holds the `try`: written in the fast
form, it made `(define (mid a b) (* (+ a b) .5))` too large for V8 to inline into its callers, and a
loop calling it with exact integers, which never entered the entry, 1.32 times as slow. The count of
calls to skip stays in the fast form, a decrement, since V8 may inline a procedure into its caller and
not the attempt into it.

**Failures, counted as a share.** A throw costs about 4.4 µs in compiled code (R217), where an entry
saves tens or hundreds of nanoseconds a call. So the attempt counts its attempts and its failures, and
where more than one in 256 fail, sixteen at least, calls skip the entry for about a million calls, then
try it again: a procedure that fails now and then keeps its entry, one given exact values while a
program starts gets it back, and one that always fails spends sixteen throws a million calls. Both
counts start again every 65,536 attempts, so what a procedure did long ago does not decide. A call of
a procedure with no entry fails differently (`R.rawAbsent`), and skips at once: the callee will have
none on the next call either.

**Room, and frames that cannot be saved.** An entry's frame holds raw doubles, which are not Scheme
values, and has no resumable form, so nothing beneath it can move to the heap. Each call takes room as
a compiled frame does (*Deep recursion*, below), counted from every value the entry computes: counted
by its `let`s alone, a recursion 100,000 deep ran out of the JavaScript stack before its room, the
engine's registers for what it computes taking the stack as locals do. Out of room, it throws to the
attempt, and the fast form makes the call, whose frames can move. A recursion deeper than the room
holds would then try the entry again at each level beneath and run out again, so after running out of
room calls skip the entry four times for each slot of room it had.

**Calls between entries.** An entry is kept on its procedure under a key naming its arity, `$raw<n>`,
taking a mask of which of its arguments are raw and answering a raw double or a Scheme value. A caller
reads the key through the callee's global at each call, so a callee redefined, or with no entry,
fails the call rather than being called wrongly. Which globals a caller may treat so is the driver's:
in a program, the unit's procedures that are never assigned; built ahead, the program's own; at the
REPL, whose environment is not strict, none. A closure the tier compiles stays the object its holders
have and runs as the compiled procedure (`runCompiled` in `values.js`), which copies the key onto it:
the global holds the closure, and a key on the compiled procedure alone was never found (R222).

**Computed once.** Since nothing in an entry has an effect, and no local it binds is ever assigned, the
same expression in the same scope has the same value, so it is computed once, and a `let` that only
names another local's value binds nothing. The small procedures `cp0` copies into their callers read
the same elements again -- `sphere-intersect` read each coordinate of its point and its sphere's centre
twice, through two copies of `point-x` -- and each read is a test of the vector's shape and of the
element's type, which V8 did not merge: reading each once ran `ray` 1.44 times as fast, and was the part
of its ceiling that raw doubles alone did not reach (R221). Only a value the entry uses twice is bound:
the entry is written once as a draft, every value bound, to count each one's uses and its frame's room,
and again binding those used twice. Bound before a call, `fibfp`'s `(- n 2.)` was held across the
call that computes `(fibfp (- n 1.))`, 1.6% slower.

**Measured,** built ahead of time against the compiler before it, A-B-B-A twice: `ray` 4.43 times as
fast (`0.885 -> 0.200 s`), its picture the same, of the 4.9 its ceiling by hand reached; the other 24
programs within 1%, but `maze` 1.035x, `deriv` 1.029x and `array1` 0.981x, whose program differs from
the base's only by a call a run -- the runtime's layout. In `run_codegen.js`'s groups, compiled: a ray
meeting a sphere 1.21x, a product of two vectors by a recursion 1.22x, `fib-fp` and the norm of
inexact reals level, of exact integers 2% slower, and a small procedure given exact integers, which
never enters its entry, level (`0.284 s` for 20 million calls, both); given boxed inexact integers,
1.5 times as fast.

**Not yet.** A procedure that writes a vector has no entry -- a loop that does runs on raw doubles
in its copy (*Loops*, above) -- and a complex number is held as its parts only in a loop, so `mbrotZ`'s `count` computes its first point
through the generic arithmetic. A procedure doing two operations on values that are not boxes
gains nothing from its entry and pays its test and call: `more` in `run_codegen.js`'s group of
programs' entries, which a cross call to `choose`'s entry makes larger still.

## Tail calls between procedures

Any other tail call used to return a `TailCall`, which allocated the pending call and an argument
array, returned through the caller, and was run by the nearest trampoline through `invoke`'s spread:
a fifth of `earley`'s time, with an eighth more in the collector. Made as plain JavaScript calls,
unsoundly and without any bound, those calls were worth 1.2-1.4x on six canonical programs.

The unsound version is unsound twice over. A chain of tail calls that never returns -- `cpstak`, the
loops in `fft` -- grows the JavaScript stack until it overflows, where Scheme requires constant space.
And a tail call to a continuation, made directly, throws to get where it is going, where a returned
`TailCall` let the interpreter reinstate it without one: `fibc` ran 2.6 times slower.

So a tail call is made directly only to a compiled procedure, through its raw entry (*A compiled
procedure faces JavaScript; its code faces Scheme*), or to a primitive -- the callee's raw entry, or
the callee with none, being marked `SCHEME_PRIMITIVE` -- and only while compiled frames have room left on the stack, `R.stack.room`
(see *Deep recursion*, which the same count serves). Anything else, and anything without room,
returns a `TailCall` as before; a chain that runs out of room unwinds to the nearest trampoline and
carries on from there, so it runs in bounded space.

Two things about the bound were decided by measurement rather than by argument:

- **It counts stack, not calls.** Frames differ by two orders of magnitude: a chain through a
  procedure with 60 locals filled V8's whole stack in about 730 calls, and one with 200 overflowed in
  400. The emitter knows each frame's size at compile time -- its locals and parameters plus the fixed
  part of an interpreter frame.
- **It is one count for the whole segment, not one per chain.** Resetting the count at every
  non-tail call would bound each chain rather than the total: a program recursing through long tail
  chains then keeps every chain on the stack at once, and with a limit of 100 calls a chain, one
  survived 132 levels of recursion where it had survived 10,385.

When this was first built the count held only direct tail calls, each adding its frame before the
call and taking it off in a `finally`. Counting every frame for deep recursion replaced that: room is
now stored before each call rather than taken and given back, which needs no `finally` and cannot be
left wrong by an exception.

A capture beneath a direct tail call needs nothing from the caller's frame, whose continuation is its
callee's: the unwind sentinel is returned as the callee's value, and the frame is absent from the
recorded continuation, as it would have been had the call been trampolined.

Only the fast form makes direct calls. The resumable form runs only when a continuation is resumed,
and always returns the `TailCall`, which keeps down what the roughly 1,200 tail call sites in the
shipped libraries and the compiler add to the generated code: 4.5-6%.

Direct tail calls do show in a JavaScript stack trace, as they would in a language without proper
tail calls; the room bounds how many.

## What a call answers with: one test of the stack's record

A callee's raw entry answers with one of three things: a value; a pending call, a `TailCall` -- a
tail call it did not make directly, or what `apply`, `call-with-values`, `dynamic-wind`, `call/cc`,
`with-exception-handler`, `eval` and a raise answer with for their caller to make; or the unwind
sentinel, when a continuation is being captured or frames are moving to the heap. Every call site
whose value is wanted must tell them apart. It used to ask the value, twice:
`while (r instanceof $TailCall) { ... r = $step(r); }`, then `if (r === $UNWIND) { ... }`.

What the two tests cost was measured first, by removing them from the generated code of 27
canonical programs built ahead of time -- unsound, but those programs never meet either: 1.107x
overall, the `list` class 1.12x, `fixnum` 1.14x, `call` 1.09x. The cost was the tests themselves,
not the code they make the call site carry: moving the loop out of line, to a helper called only
when the value is a `TailCall`, gained 1.004x; that and no unwind test, 1.025x; a pending call
signalled by a sentinel compared with `===` rather than by `instanceof`, 1.03x. A call site meets
values of every type, and V8 keeps an `instanceof`, and a `===` against a sentinel, in their general
form there; a sentinel kept in a module constant cost a check that it was initialized as well.

So whether a callee answered with something other than a value is recorded where that is made,
rather than asked of the value: `R.stack.unsettled` (`compiledStack.unsettled` in `unwind.js`), a
boolean on the record the call sites already read for their room. Whatever makes a pending call
sets it -- `pendingCall` in `values.js`, through which `R.tailCall`, every primitive that answers
with a call, and `pendingRaise` make theirs -- and so does whatever answers with the sentinel:
`R.capture`, `R.flush`, and the interpreter returning to compiled code beneath a capture. A call site
reads it once:

    if ($stack.unsettled) { $t1 = $settle($t1, $d); if ($t1 === $UNWIND) { ...save the frame... } }

`settleAt` makes the pending calls, each with the room the caller leaves, as `$step` did, and clears
the record whatever is left. A frame given the sentinel sets it again as it saves itself (`reify`),
so the frames beneath see it as this one did; a frame passing it on from a tail call leaves it as it
is. Nothing else clears it. Comparing the value with the sentinel instead, to clear the record only
for a value, cost a call through `call-with-values` that ends in a pending call each time 5 ns of
its 53.

The record may be set when the callee answered with a value -- after a pending call that something
other than a call site made, `callBinding`'s `settle` among them, which does not clear it. That
costs one call of `settleAt` that finds a value. It must never be clear when the callee answered
with anything else, or a `TailCall` reaches the program as a value: the first build missed
`pendingRaise`, and the compiled library's `length` failed on what its own argument check answered
with, "cdr: expected pair", rather than raising "length: expected list". `tests/tiers/control_values_tests.scm` (*What a callee answers
with other than a value*) calls each producer from compiled code whose value is used, in both tiers.

The plan had been an analysis instead: procedures that can answer with no pending call, or never
unwind, called without the tests, through an unchecked entry. It was not built. A tail call to
another procedure or to a primitive answers with a pending call when the stack has no room left, so
the first half would have covered only procedures whose tail calls all loop back to themselves; and the record removes both tests' cost from every call
site, whatever the callee, where the analysis could have removed it only where the callee is known.
What the unchecked entry would save besides -- the arity test and the callee test -- measured 1.00-1.03x
(R153). That the plan's premises were false is R215.

Measured against the two tests, in copies side by side, A B B A: built ahead of time, the 27
programs 1.074x (`list` 1.085x, `fixnum` 1.124x, `call` 1.067x, `flonum` 1.062x, `vector` 1.048x,
`continuation` 1.019x; `earley` 1.16x, `lattice` 1.15x, none slower), against the prototype's 1.092x
and the ceiling's 1.107x. Under the tier the canonical programs, run once as a page runs them,
1.058x, the record taking the compiler's own calls as it does the program's. In `run_codegen.js`, a
compiled procedure passed in and called 5.5 -> 3.4 ns, recursion 1.08x, an escape from ten calls
deep 1.18x. A call through `call-with-values` of a producer and a consumer passed in, each ending in
a pending call that the old test caught at the call site, 48.7 -> 53.7 ns: the one place it costs, a
call of the shared `settleAt` where the loop was written in place; built ahead of time the two are
level. The generated code is 2.7% smaller for the libraries, 3.7% for the compiler.

## `apply`

The primitive gathers its arguments into an array, the list's elements after the ones given apart,
and answers with a `TailCall` for the caller's trampoline to make: 40 ns a call more than calling the
procedure, 95 with an argument before the list. Where `apply` is still the primitive and has two to
five operands, compiled code calls a runtime helper instead (`apply-expansions` in `inline.scm`,
`applyList` and its siblings in `runtime.js`), guarded as any expansion is. The helper calls the
procedure's direct entry -- a compiled procedure's raw entry, or a primitive -- with the list's
elements as its arguments, a list of up to four taken apart into the call and a longer one spread, and
returns what the procedure returns, a value, a `TailCall` or the unwind sentinel, which the call
site settles as it settles any call's. Anything else -- a continuation, a parameter, an interpreted
closure, what is not a procedure, an improper list -- goes to the primitive, so every error and every
kind of procedure behaves as it always has. Built ahead of time, `(apply f lst)` costs 12.6 ns where
calling `f` costs 10.6.

The helper is shared, and megamorphic in its callee: a spike measured that at 7.3 ns against 5.9 for
a direct call, while spreading the list at the call site cost 27-29 ns, as the spread's iterator
protocol does. The helper's own frame lies between the caller's and the callee's at every level of a
recursion through `apply`, so it takes room from the count (`APPLY_CALL_ROOM`), as the method helpers
do; without it a compiled recursion through `apply` 30,000 deep overflowed JavaScript's stack.

R7RS 3.5 makes `apply`'s call a tail call. In tail position the helper is returned directly while
there is room, `$d > 0`, the same bound as any direct tail call, and otherwise `apply`'s own call is
returned as a `TailCall`, so a chain of tail calls through `apply` runs in bounded space. The
resumable form always returns the `TailCall`, as it does for any tail call. A loop placed inline for
its value has no tail position of its own, and calls the helper as any call site does.

`case-lambda` is a lambda taking its arguments as a rest parameter, its clauses chosen by tests the
lazy rest view reads from the arguments (*A rest parameter* in `emit.scm`). A form of its own, one
`switch` on `arguments.length` with the clauses' parameters as the function's, was measured and not
built. Written by hand, it made a two-clause `case-lambda` of constants 22.4 -> 12.8 ns a pair of
calls; but with V8's inlining limits raised, the generated code ran at 13.0, and with inlining off
the two differed by 0.8 ns a call. The whole difference is that V8 inlines a function under 460
bytes of bytecode and the generated one is 1,732, and the `case-lambda`s the libraries call often --
SRFI 125's `hash-table-ref`, `vector_lib`'s unfolds, `string_lib`'s searches -- have clauses that
check their arguments and call on, too large to be inlined whichever way they dispatch. Separate
entries for each arity, for calls whose count is known, would save less than the 0.8 ns (R207).

## Symbolic code: `match`, `quasiquote`, and comparisons against a literal

Code that takes data apart and builds it again -- a simplifier, a rewriter, a compiler's passes --
spends its time in three constructs the rest of the system made no better than a call.

**`match` makes no closure for a clause that fails.** SRFI 241's `match` tries its clauses in order,
and a clause that fails -- a test of its pattern, its guard, an element under an ellipsis -- goes on to
the next. It was expanded with the rest of the clauses as a thunk, `(let ((fail (lambda () next)))
...)`, which compiled code made as a closure every time the clause was tried, and called through as a
tail call at every failure. Each clause is now a loop entered once, `(let clause ((first #t)) (if first
<the clause> <the next clause>))`, its failures `(clause #f)` (`prepare-clause` in
`src/extras/scheme/match.scm`), which the compiler places inside its procedure as it places any
`letrec` loop entered once (*Loops*): a failure is a jump back to the loop's head, which goes on to
the next clause, and a match makes nothing. A clause that cannot fail is just its code. A decision tree (Maranget 2008), which the plan
proposed, would also share the tests clauses have in common; written by hand for `symbolic-rewriter`,
it ran at 14.2-15.8 ms, where the same clauses tested in turn with no closures ran at 12.9-15.1 and
the generated `match` at 17.5-17.8, so what cost was the closures, not the tests (R209).

**A quasiquote's constant parts are made once.** The expander built a template's data with `cons`,
`list`, `append` and `vector`, an element at a time, constant or not, so `` `(tag ,x a b c) `` made
five pairs each time it ran. R7RS 4.2.8 lets a quasiquote expression return literal structure for
what need not be rebuilt; a part with nothing in it to evaluate, and a list's tail of such elements,
is now one literal (`quasi` in `src/core/scheme/expander.scm`), which compiled code holds in its
constant pool: the template makes two pairs, 16.4 ns -> 3.9. What precedes something evaluated is
still new, since its spine must be.

**`equal?`, `member`, `memv` and `memq` against a literal compare where they are written.** Called,
`equal?` walks both operands, asking at each step what kind of value each is, though one is a datum
in the program. Against a small literal whose leaves `===` compares as `eqv?` does -- symbols,
booleans, the empty list, characters, exact integers in the safe range -- the walk is written out:
`x instanceof R.Cons && x.car === K[0].car && ...`, a leaf that is a symbol or a character read from
the literal itself (`literal-comparison-expansions` in `inline.scm`); `member`, `memv` and `memq` of a
short literal list of such data test each item so and answer the literal's own tail. These are
`(scheme core)`'s Scheme procedures, not primitives, and no test as the code runs can tell that a name
still holds a procedure written in Scheme, as a primitive's cell tells of a primitive. So they are
expanded only where the name is taken for good, as an imported primitive is (`fixed-primitives`): in a
program or library that imports it, and generated ahead or with a way back to the interpreter should
the import change. The driver recognizes the procedure as the compiler's own import of it, which the
code the tier compiles holds too, or, where a build interprets the libraries, as the closure `(scheme
core)` defines by that name (`library-procedure?` in `driver.scm`). In a program, `equal?` against a
list of three went 44.3 ns -> 6.0, and `member` of the second of two lists 119 -> 6.8; typed at the
REPL it is still the call.

## Library procedures written where they are called

A call of `cadr` is a call of a Scheme procedure that makes two calls of primitives, and a call of
`map` with a lambda written in place makes a procedure of the lambda and calls it through a variable
for each element. Neither is something the emitter can see past: a library procedure is a global,
and the code behind it is the library's. Before a procedure is lowered, `src/compiler/cp0.scm`
rewrites such calls as the library procedure's own code, written where the call is:

- `cadr` and the other 27 compositions of `car` and `cdr` (`src/core/scheme/cxr.scm`) become the
  composition, whose `car`s and `cdr`s the emitter writes inline.
- `map` and `for-each` of one list, SRFI 1's `filter`, `filter-map`, `any`, `every` and `fold` of one
  list, and SRFI 133's `vector-fold` of one vector, each given a lambda written in place, become
  the library procedure's loop, with the lambda applied where the loop calls its procedure. The
  lowering makes that application a `let`, so no procedure is made of the lambda and none is called
  for each element; the loop is a `letrec` of one lambda whose body is a single call of it, which
  the lowering places inline (*Loops*).

A rewrite is faithful to the library's code, not to the standard's description: the same tests of
the same values in the same order, `car` and `cdr` taken where it takes them, the lambda applied
where it applies its procedure, and for an argument it refuses, the same error, raised by the
library procedure itself, called with `car` standing for the lambda, since what is refused is the
list, not the procedure. `map` builds its result in reverse and reverses it at the end, as
`list.scm` does, so a continuation captured in the lambda and re-entered sees the same lists either
way. `any` and `every` apply the procedure at two places, the second in tail position, so the
lambda is bound once, by a `let`, and called at both, rather than its body written twice.

The rewrite is correct only while the name denotes the library's procedure, and it is taken in
the same cases as an imported primitive (*Inlined primitives*): where the environment is a
program's or a library's, closed, the name imported there (`usable-reference?` in `driver.scm`),
and generated ahead or with a way back to the interpreter should a later definition change it.
Every global a rewrite relies on is taken for good -- the procedure, and each primitive its loop
calls -- and a program that defines one of them afterwards sends the code back, as it does for a
fixed primitive. The driver tries the rewritten form first; if that unit has no way back where it
needs one, it compiles the form as written. A procedure that compiled code made from a rewritten
form, and that becomes an interpreted closure again, is made from the form the program wrote
(`rewritten-lambdas` in `ir.scm`), whose calls go through the globals as they now are. The tier
compiling for DevTools rewrites nothing, so a program being debugged steps through the calls it
wrote.

In `run_codegen.js --only 'library rewrites'`, compiled, without the rewrites and with them: `map`
of a lambda over ten elements 162.1 ns -> 52.8, `filter` 134.6 -> 42.5, `any` 109.3 -> 37.2, `fold`
95.5 -> 19.1, `vector-fold` 49.1 -> 15.5, `cadr`, `caddr` and `cadddr` 16.4 -> 10.1. Built ahead of
time, `deriv` 1.46 times faster, `peval` 1.18, `modular-adt` 1.12, `sjscompiler` 1.09.

The name is Chez Scheme's, for the pass that simplifies a program before its compiler's others
(Waddell and Dybvig, "Fast and Effective Procedure Inlining", 1997); this one inlines these library
procedures, and a program's small procedures (below), with no score of what a copy saves: what it
copies is small enough that it never makes the code larger by much.

## Small procedures written where they are called

A program's accessors are procedures of one line, `(define (matrix-ref a i j) (vector-ref
(vector-ref a i) j))` in `simplex`, `cell:walls` in `maze`, called in its inner loops, and each
call costs a compiled procedure's entry -- its arity test, its room on the stack, its check for a
way back -- for a body that is two `vector-ref`s. `cp0.scm` writes such a call as the callee's
body, its parameters bound to the operands by a `let` the lowering makes no procedure of, and
simplifies the copy in turn, so a call in it of another small procedure is copied too, three
bodies deep (`inlining-depth`).

What may be copied is narrow, so that no score of size against savings is needed:

- the callee is defined at the top level of the caller's own unit -- the program, or the library
  being compiled -- by a lambda with no rest parameter, called with as many operands as it has
  parameters;
- its body is at most eight forms (`inlining-budget`), each a constant that a copy cannot tell from
  the original (a number, a string, a symbol, a character, a boolean, `'()`), a reference, an `if`,
  a sequence, or a call: no local but the parameters, and no procedure made;
- it names neither itself nor `this`, and no global it names is defined by a body around the call.

Eight takes in `simplex`'s `matrix-ref`, of seven, and `matrix-set!`, of eight; at six `simplex`
ran 0.61 times as fast. Each copy makes its caller larger, and the tier compiles the caller as a
page runs it: at ten no program ran faster than at eight, and the tier's compiling of `compiler`,
`dynamic` and `slatex` took 50 ms more than with no copying, where at eight it takes 31 ms more. At
twenty, `modular-adt` ran 0.93 times as fast up front, its `shape-contains?` taking in copies of
`vec2-sub` and `vec2-dot`; why that is slower was not found.

Whether a procedure may be copied at all -- its rest parameter, its size, a `this` -- is the same
at every call of it, and is answered once for each procedure and kept (`copyable-procedure` in
`cp0.scm`, `copyable-procedure-of` in `driver.scm`); asked again at every call, it cost the tier's
compiling of `compiler` about 20 ms more. What depends on the call -- the number of operands, the
procedure's own name in its body, the locals around the call -- is checked at each.

A copy is good only while the variable holds the procedure copied. A program can change that by
defining the name again, by a `set!`, or, for a name it defines over an import, simply by running
the definition, since the variable held the import until then. Each of these is expanded before it
runs, and the expander notes it (`%environment-assigned?` in `src/core/primitives/library.js`;
`expand-define`, `expand-set` and `bind-defined-variable!` in `expander.scm`), so a procedure is
copied only from a variable no code expanded so far assigns. Under the tier, and compiled up front,
the call's global is then taken as an import taken for its primitive is (*Inlined primitives*):
code expanded later that assigns it -- a form the tier has not reached yet, an `eval`, the
debugger -- makes the code that copied it run as interpreted closures from each procedure's next
entry. The callee is copied from the closure the variable holds, which must be compiled and made
in the unit's own environment (`inlinable-callee` in `driver.scm`). Built ahead of time, every form
of the program is known, and the copies are of the procedures it defines once, as lambdas, and
assigns nowhere (`unit-procedures`); one the program only calls, every call copied, is then left
out of the build. The prebuilt library tables copy nothing: an exported macro can expand to a
`set!` of its library's variable in code the library never sees.

A guard at each copy, `(if (eq? f K) copy (f args))`, was tried first: against no copying, up
front, `compiler` ran 0.94 times as fast with it and `dynamic` 0.97, where without it they run 1.16
and 1.03 times as fast, and `simplex` 1.31 against 1.59. The call it keeps, for when the guard fails,
leaves in a caller that otherwise calls nothing what a call costs it -- its room on the stack, its
test for a suspension -- which is the likely reason, not measured apart.

In `run_codegen.js --only 'small procedures'`, compiled, four calls of `matrix-ref` 21.2 ns ->
11.9 and an accessor in a loop of ten 46.8 -> 27.1. Built ahead of time, `simplex` 1.70 times as
fast, `compiler` 1.30, `maze` 1.21, `quicksort` 1.12 (with the change to `exact` below),
`modular-adt` and `dynamic` 1.05; `deriv`, `peval` and `sjscompiler` level. Under the tier the
copies cost compiling: the canonical programs, each run once as a page runs it, take 3,220 ms
against 3,139, their compiling 1,928 against 1,837, most of it `compiler`'s and `sjscompiler`'s.

**`exact` of an inexact integer.** `exact` of a boxed inexact integer gave the box's number, `+ 0`
making -0 0: a double, to V8, and a vector or record field it is stored in holds doubles from then
on. Where the number fits in 32 bits it is `| 0` instead, the same number, which V8 holds as a
small integer; `quicksort`, whose vector is filled with `(exact (floor ...))`, ran 1.05-1.07 times
as fast for it alone.

**A procedure over no variables is made once.** A nested procedure is made by calling its factory
with its free variables (*Lambda lifting*); one with none makes the same procedure every time, so
the first is kept on the factory, `($mk$fn0.$one ??= $mk$fn0())`, and given each time after. R7RS
leaves whether two such procedures are `eqv?` unspecified (6.1), and this is where the two tiers
differ: the interpreter makes a new closure each time. Passing a procedure over no variables went
8.3 ns -> 4.7.

## Deep recursion

The interpreter keeps its frames on the heap and recurses as deep as memory allows. Compiled
frames are on the JavaScript stack, which holds about 5,900 of the smallest under Node's default
stack, and the standard library the browser installs is compiled -- so there `map`, `make-list`,
`list-copy` and `equal?` overflowed on a list of 10,000 elements, which the interpreter handles at
100,000.

The capture protocol already knew how to take compiled frames off the stack, so deep recursion uses
it. Each procedure that calls anything takes its frame's size from `R.stack.room` on entry and stores
what is left before each call. A fast form entered with no room does not run: it records itself and
its arguments as a pending call (`R.flush`) and returns the unwind sentinel. Every compiled frame
beneath it saves itself on the way out, exactly as for a capture, and the interpreter puts them on
its heap stack and makes the pending call, with the JavaScript stack empty again. Each frame moved
finishes, later, in its procedure's resumable form.

The moved frames go on the heap stack as **one** frame, `MovedFrames`, and a later move that finds
the last one still on top links to it. Pushed one at a time, they made the interpreter's frame stack
as deep as the recursion, and every call from compiled code into an interpreted procedure starts a
nested run with a copy of that stack: compiled `map` with an interpreted procedure took a second on
20,000 elements and ran out of memory on 100,000. Held as one, it takes 110 ms on 100,000 and 0.8 s
on a million, where the interpreter takes 4.5 s. `MovedFrames` is never changed, only replaced, since
a continuation shares it and may be resumed more than once.

- **Room is a segment's, and only some segments may move.** The interpreter resets the room whenever
  it calls compiled code (`openCompiledSegment` in `unwind.js`), because the unwind ends there and
  it can finish it. Anything else that calls a Scheme procedure from JavaScript -- a port primitive,
  `js-invoke`, a class constructor, a promise's executor, the evaluator and the compiler's
  JavaScript calling its Scheme (`callSchemeProcedure` in `values.js`) -- turns moving off for its duration
  (`suspendFlush`), since it would take the sentinel for a value; compiled code beneath it can still
  overflow as before. One way past that remains: compiled code calling a plain JavaScript function
  directly, which calls compiled code back. The interpreter gives the setting back after a normal
  return, and `run` gives back what it found however it ends; a `finally` at each call would sit in
  every nested run on the JavaScript stack.
- **It counts room left, stored, not depth added and taken away.** Adding a frame before each call
  and taking it off after, testing at each call site, cost 5-12% on programs made of calls; storing
  what is left before each
  call and taking the frame once on entry, 1-4% -- and comparing room with zero, rather than depth
  with a limit read from a second field, took `tak` from 7% to under 4%. A procedure that calls
  nothing cannot deepen the stack and pays nothing.
- **The limit is measured, three quarters of the stack**, in the emitter's estimate of frame sizes,
  and at most 65,536 slots (`stackBudget` in `unwind.js`, `stackCapacity` in `stack_capacity.js`).
  Stacks differ more than engines: V8's main thread holds about 86,000 slots of small frames in Node
  and Chrome, a Worker's in Chrome 43,758, SpiderMonkey's shell and a Worker's in Firefox about
  56,000, a page's in Firefox and Safari more than enough. A fixed 65,536, sized on Node, ran `cpstak`
  out of the stack in the last three before the room was spent, and in a Worker in Chrome any
  compiled recursion a few thousand deep. As the runtime loads, two recursions shaped as compiled
  procedures -- a narrow frame, which costs SpiderMonkey most for its slots, and a wide one passing
  four arguments, which costs V8 most -- run until the engine stops them or they have shown enough,
  and the lesser depth is counted. Each is a ring of 32 functions written out separately, so that
  none is called often enough to be optimized: a deep recursion's first frames are the
  interpreter's, larger than optimized code's, and one function recursing a few thousand deep is
  optimized partway down, which made a Worker's measure in Chrome vary from 43,700 to 60,600 where
  the ring's is 43,758 every time. The quarter left is for what lies beneath and above a segment,
  and for frames costlier than the measure's: `cpstak`'s on V8 ran out at 0.87 of it.
  Moving is not free, because a moved frame finishes in its resumable form. Swept over the canonical
  suite on V8 (`benchmarks/results/stack-budget-2026-11-25/`), a quarter of the limit was level
  overall, 0.99 in both tiers, but for `primes`, 0.73 under the tier; a sixteenth was 0.88 under the
  tier and 0.92 built ahead of time, the programs that recurse moving their frames and finishing
  them slowly (`ack` and `divrec` 0.15). Only `cpstak`, all tail calls, gained with less: a direct
  tail call is a JavaScript call while room lasts, so less room bounces it off the trampoline on a
  shallower stack -- a reason to make its tail calls cheaper, not to shrink every program's stack.
- **A rest parameter's arguments count**: they arrive on the stack, and `apply` spreading a long list
  put 20,000 of them in one frame.
- **A procedure entered with the whole room runs**, whatever it needs. A move would call it again
  with no more room than it had, so one whose frame and arguments are more than the limit -- a rest
  parameter given 70,000 arguments by `apply`, or at a small enough limit a procedure with many
  locals -- moved and was called again forever (R170). The test, `R.stack.room < R.stack.limit`,
  comes after `$d < 0`, so a procedure with room never makes it.

**Recursion that alternates between compiled and interpreted code** goes as deep as either alone. An
interpreted procedure called from compiled code runs in a nested run on the JavaScript stack, so a
run that passes unwinds on continues the room of the compiled code that called it, less a fixed
`NESTED_RUN_ROOM` for its own JavaScript frames, rather than starting fresh; a move started deep in
the alternation passes through the nested runs, each adding its frames, to the run that finishes it,
and the JavaScript stack is empty again. It used to overflow at about 575 levels -- an interpreted
tree walk through compiled `map` -- and 100,000 levels now take 169 ms against the interpreter's
135 ms. Moving frames out of nested runs also made shallower alternation faster: each nested run
starts on a copy of its parent's frame stack, and between moves that stack grows by a sentinel a
level, so a tree walk 400 deep through compiled `map` went from 1.9 to 1.25 ms.

## Inlined primitives, and knowing they are still primitives

`(car x)` compiles to `x.car` behind a type test, `(+ a b)` to a JavaScript addition, and
`(remainder a b)` to `%` on two integers held as numbers, with the real primitive as the fallback for
every other operand shape (`src/compiler/inline.scm`). An expansion is worth having where the
primitive's call is hot, and also where an engine will not inline the primitive itself: V8 in Node
inlined the division primitives into compiled code and V8 in Chrome did not (task 105). Scheme lets a
program redefine `car`, so the expansion is correct only while the name still denotes the
primitive — and that has to hold every time it runs, not just when it was compiled.

A character is one object a code point (`src/core/primitives/char_class.js`), so two characters
compared, or one compared with a character constant -- `case` on characters, one `eqv?` a datum --
are tested for identity, `===`; ordered, by their code points, as R7RS orders them through
`char->integer`, for two characters and for three, a reader's `(char<=? #\a c #\z)`; and the type
predicates a printer and a reader ask of every value -- `char?`, `symbol?`, `string?`, `vector?`,
`boolean?`, `procedure?` -- are the type tests their primitives make. The reader read the compiler's
sources in 0.69 of the time for it, and a `case` on eight characters went from 107 to 6 ns (task 54).
A name may have an expansion for each of several arities.

A record's accessors are one function, made over a field's name, so its read of the field is one
site for every record type and field there is, which V8 reads by hashing; its constructor took its
arguments as an array and set each field by a name read from a list, in a class every record type
shares. A call of a global that holds a record's constructor, predicate, accessor or modifier as the
code is compiled -- which the driver asks the environment (`record-globals`) -- does what it does
itself, a site of its own, by the field's name: makes the record of the class with no arguments,
which sets no field, then sets every field in field order, as the constructor does, so records made
either way share a shape; tests its type; reads or writes the field. As it runs it checks that the
global still holds one that does the same, whose record type it carries -- a constructor by a key
naming its type's fields and its own, an accessor or modifier by its field and the record by its type
-- and calls what the global holds otherwise ("Records" in `emit.scm`). Only names and the key are in
the code, so a prebuilt table holds it; a number goes through the table of inexacts stored as numbers,
as the procedures' own do. 10 ns a read became 3.7 (task 54); making a record of two fields and
keeping it in a global 68 ns became 28, of four 95 became 28, where a pair takes 20 (task 109). A predicate was cheap already where V8 inlined it, in a
small procedure; the inline test is for a large one, where it does not.

A rest parameter the procedure neither assigns nor lets a procedure inside it capture stays, in the
fast form, the array of the arguments until it is used as a list ("A rest parameter" in `emit.scm`):
`null?`, `pair?` and `car` of it, and of its tails by `cdr`, read the array, while the local holds no
list, or the empty one, which nothing can change; anything else -- passing it on, returning it,
saving the frame the resumable form reads it from -- makes the list, once, in the local. So an
optional argument costs what a fixed one does, and `case-lambda`, which takes its arguments apart with
`car` and `cdr`, a fifth of what it did. The two forms of a procedure must number their temporaries
alike, since a frame one saves the other restores by name; the emitter checks they do
(`check-temporaries!`), all but those of a loop on raw doubles, which only the fast form runs and
after which, a loop being placed inline only in tail position, no frame is saved.

The obvious guard asks the environment on every use: read the global, compare it with the
primitive. That is a hash lookup per `car`, and it was most of what compiled code did. Removing
every guard outright, unsoundly, made the `call` and `fixnum` classes about 1.95x faster.

Caching the answer inside a procedure does not recover that. The binding can change whenever code
runs, which in compiled code means at any call, so a cached answer lasts until the next call — and
in recursive code like `fib` there is a primitive between every pair of calls. What does recover it
is turning the question round: **the interpreter notices rebinding instead of compiled code asking
about it.** Every binding write reports its name and value to
`src/core/interpreter/primitive_bindings.js`, which keeps one cell per primitive's name, and marks
the cell *not intact* the first time the name is bound to anything but its primitive, anywhere.
The guard is then `W.intact || (C.v ?? G()) === P`: one property load while nothing has rebound
`car`, and a read of the global once something has.

Two properties make that sound:

- **Every write is seen.** Environments are written through `define` and `set`, which report; the
  interpreter's frames of slots, a call's and a `letrec`'s, are filled as they are made, and
  installing compiled code writes through `rebind`, neither of which reports, because they only
  ever bind renamed locals or replace a closure with its own compiled form. A body's definitions,
  whose names the expander leaves as written, go through `define`, and so do library imports.
- **The flag is per name, not per environment.** A library that defines its own `car` turns the
  shortcut off for `car` everywhere. That costs speed in an unusual program and is never wrong, and
  it is what lets the check ignore which environment a piece of compiled code resolves its globals
  in.

**Numbers, as they are held, and arithmetic on them.** An exact integer is a JavaScript number in
the safe range and a `BigInt` beyond it; an inexact real is a number unless its value is an integer
-- 3.0, -0.0 -- when it is a `Flonum`, a box holding the double
(`src/core/interpreter/number_representation.js`). So an integral number is exact, which is what
JavaScript hands Scheme too. Chosen (43) over `BigInt` for every exact integer, which held fixnum
loops at `BigInt`'s floor, 12x a loop on numbers, and over boxing every inexact, which would make
every float operation allocate; the price is that an inexact integer allocates, unless it is one of
those from -1024 to 1024, whose boxes are shared.

An arithmetic expansion is the JavaScript operator on two numbers whose result needs no deciding:
one that is not an integer is inexact, and an integer in the safe range of two integers is exact.
Anything else -- an inexact result that lands on an integer, an exact one past 2^53, a box, a
`BigInt` -- calls the runtime's operation (`add` and the rest in `src/compiler/runtime.js`), small
enough for V8 to inline, which decides exactness, boxes an inexact integer, and hands rationals,
complex numbers and errors to the primitive. Two inexact complex numbers it adds, subtracts and
multiplies on their parts itself, after the reals and before the primitive (`addComplex` and the
rest), and `real-part` and `imag-part` of one are expanded inline: through the primitive, `(* z z)`
passed through about fifteen functions before it multiplied, among them the tower's conversions and
a constructor that made a closure to check each part. A comparison is the operator on two numbers; `=` as
`===` agrees with the tower on NaN, and every ordering with a NaN is false. Against an inexact
constant the result is inexact whatever the other operand is, so a box is taken inline on its
double too -- `fibfp`'s `(- n 1.)` on every call -- and an inexact integral constant is its double
there. Taking a box inline in every generic operation was tried, for `fft`, whose data are all
`0.0`, and made it slower: the larger expansion, everywhere, cost more than the calls it saved
(R121). Before 43 the two fast paths were two `bigint`s and two `number`s, and adding the second
had made the flonum class 7.5x faster compiled.

The signs and parities -- `zero?`, `positive?`, `negative?`, `odd?`, `even?` -- are primitives, so
that they can be inline: a comparison with zero for a real held as a number, and for an exact
integer held as one its lowest bit, `& 1`, which keeps the parity of any integer in the safe range;
the primitive otherwise. Defined in Scheme over `=`, `<`, `>` and `modulo`, as procedures of
`(scheme base)`, they were called through the generic call path, which the inline table cannot
expand: `odd?` was 6% of `maze`'s time in Chrome (task 164).

A sum or difference is first taken for two integers of 32 bits, `typeof x === 'number' && (x | 0)
=== x`, as an alternative within the same condition, since their sum or difference is a safe integer
(`small-integers-test` in `inline.scm`). It is the test V8 types best: once it holds, V8 keeps the
operands and the result as 32-bit integers and checks only for overflow, as it does plain
JavaScript's, where the general test's calls on the result kept them doubles -- the fixnum class
1.10x faster, and `sum`'s loop, taken alone, at plain JavaScript's speed (R162). Written as a
conditional of its own before the general one, the operation twice over, it was as fast but
lengthened procedures past what V8 would inline (`triangl` 3-5% slower); with the general test's
work given to the runtime instead, floats outside the loops on raw doubles were slower. A product of
two such integers may be past the safe range, so it has the general test alone, and the general test
asks nothing of an operand that is a safe exact integer constant.

The primitives keep the tower's own representation, `BigInt` exact and number inexact: `math.js`
wraps each to convert its arguments in and its result out, and gives the commonest a direct path on
numbers, boxes and `BigInt`s, each in a function of its own, since the wrapper, shared by every
primitive, is a call V8 cannot inline: it cost `(inexact x)` 33 ns a call against 4.6.

**Vectors are read and written inline.** `vector-ref` and `vector-set!` read or write the array
when the vector is an array and the index an exact integer inside it, and pass anything else, and so
every error, to the primitive. Calling the primitive through the generic call path cost vector-heavy
programs 1.4-2.1 times their time. Each was first a helper of the runtime, read from `R` once per
procedure, while an exact integer could be a `bigint`, which an inline test would have compared
with the length at more cost than converting it once. Since exact integers are numbers (task 43),
the test is cheap inline, and a helper has a cost of its own: V8 keeps one record of the arrays a
function has read or written, for every caller in the process, and inlining the helper copies that
record into each caller. Compiled in the process, a program shares the helper with the compiler,
which reads its own vectors first, and `puzzle` took 1.07 times its time for it. The read inline
cost `triangl` 1.06-1.12 times its time, for a reason not found; the write inline as well made it
1.16 times faster than with the helper, and `fft` 1.09-1.11 on V8 and SpiderMonkey, but `array1`
1.08 slower on V8 alone, the loop of its `create-x` slower under V8's middle tier, Maglev, where its
vector is read from a box on each iteration: with Maglev off, or the vector out of its box, the
store inline was as fast as the helper's (task 162).

**Arithmetic of more than two operands is folded.** `(+ a b c)` called the variadic primitive,
which takes a rest array and applies a function of its own to each pair at a site every caller
shares, which V8 inlines only where nothing else in the process has called the primitive. Where
every operand is a JavaScript number or an inexact integer's box it is now the two-operand
expansion folded from the left, as the primitive folds, each partial result in a temporary
(`emit-folded-arithmetic!`); otherwise, or if the name is rebound, the primitive is called with
every operand, so a wrong operand is named by its place among all of them, as the interpreter
names it. Boxes are taken because arithmetic on inexact reals makes them -- `(* 2. x)` of 1.5 is
one -- and the call, given its operands as an array, is slower than the call the fold replaced. In
the resumable form the two arms are blocks, as an `if` whose value is wanted is. `nucleic`, whose
transforms sum three and four products, is the program it was for: 1.21-1.28 times faster in every
column, and `ray` 1.06-1.13 once boxes were taken.

**Some expansions apply only to some operands.** `eqv?` is JavaScript `===` exactly when one
operand is a constant whose identity is its value -- a symbol, a boolean, the empty list -- and is
not for numbers, which compare by value and exactness, or characters, which compare by code point.
So its table entry has a compile-time predicate over the operands' IR as well as the run-time test,
and a call against anything else stays a call. That is the shape `case` produces: it expands to one
`eqv?` test per datum, nested `if`s rather than `or`, whose expansion binds a variable per datum
that the interpreter pays for as an environment. Compiled symbol dispatch went from a `memv` call
per clause, 15-207 ns, to 1.3-10 ns a call.

An expansion is also only *emitted* when the name is bound to its primitive at compile time. It
used to be emitted when the name was bound to any function, and the guard compared against
whatever that was — so a program that redefined `car` and then compiled a procedure had its own
`car` replaced by the primitive's.

## Reading a global

A global cannot be taken at compile time: a definition may be a forward reference, and any binding
may be redefined or assigned afterwards, by a later `define`, a `set!` or a REPL. Compiled code
used to find the frame holding the name once and then look the name up in that frame's map on every
read. Rewriting the generated code to cache each value after its first read -- unsound, a ceiling
only -- was worth `call` 1.50x and 1.12–1.24x on four other classes.

So the question is turned round, as it was for primitives: **the frame keeps a cell current rather
than compiled code asking it.** `Environment.cellFor(name)` hands out one cell per name, created the
first time compiled code asks; `define`, `set`, and `rebind` update it. Generated code declares, per
global, a cell and its resolver, `let C0 = R.UNRESOLVED; const G0 = () => (C0 === R.UNRESOLVED ?
(C0 = R.globalCell(E, "fib")) : C0).v;`, and reads `(C0.v ?? G0())`. `R.UNRESOLVED`'s value is
`undefined`, so the first read goes to the resolver, which finds the cell; every later read is a
property load and a null check. A global holding `'()` (`null`) or `undefined` goes to the resolver at
every read, which answers from the cell it kept rather than finding it again: before P1.1 it found it
again, 12.5 ns a read. Two forms that test the cell instead of its value, `C0` starting `null`, were
slower on every other global: `(C0 ? C0.v : G0())` made calls through globals 1.08-1.42 times slower
(`takl`), and `(C0 ?? G0()).v` a chain of ten tail calls 1.18 times slower (R212). A name that is only
a JavaScript global has no frame to keep a cell, so its cell reads the name afresh each time.

The frame is found once, as the lookup it replaces found it once, so a later definition of the same
name in a frame nearer the reader would go unseen. That does not arise for the top-level and library
frames compiled procedures close over.

A library's macro used outside the library refers to the library's own bindings, as R7RS 4.3
requires (`library-var` in the core forms; `docs/hygiene.md`). Lowered, such a reference is a global
of its own, keyed by the name and the library -- `eqv?@scheme.control` -- so that it never merges
with the program's `eqv?`; its cell is read from the library's environment, which the constant pool
holds, `R.globalCell(K[n], "eqv?")`. Inlining checks that the library's binding is still the
primitive, and the control-global check and the safety analysis read the binding by its name in the
library's environment. A prebuilt table writes that environment as the library's name, which whoever
installs the table finds: the registry it is installed in, or the library system's seed among its
own libraries, which are in no registry.

The other cost expected on every call, the `SCHEME_RAW_CALL` lookup that decides whether a callee is
an interpreted closure, measured as nothing, and is left alone. Reading the runtime values every
call site uses -- then `TailCall`, `step`, `UNWIND` and `SCHEME_RAW_CALL`; now the stack's record,
`settleAt`, `UNWIND` and `SCHEME_RAW_CALL` (*What a call answers with*) -- once per procedure rather
than from `R` at every site was worth a few percent more.

## What a unit may assume: closed and open

A compiler that knows a global keeps its value can call it directly, inline it and drop the checks
around it, and every native compiler in the comparisons is told as much: upstream's Gambit prelude
declares `block` and `standard-bindings`, Racket runs each program as a module whose definitions are
constants unless assigned in it, Chez as a top-level program, and R7RS calls assigning an imported
binding an error (5.6.1). Here, until the rule below, any global might change at any call, and
compiled code was generated for that.

On V8 only the checks are worth dropping. Measured as a ceiling, with code emitted unsoundly a switch at a
time in programs built ahead of time (`benchmarks/results/ceiling-2026-10-15/`): leaving out the test that
an inlined primitive's global still holds the primitive gained 1.16x, and the type tests of inlined
arithmetic most of the rest; calling a known procedure directly, past its cell and its tests, gained
nothing, nor did V8 inlining the procedures it otherwise refuses as too large (R153, R154).

**The rule.** A unit is **closed** if it is a library's body, a program that begins with import
declarations -- a file the CLI runs, or a page's script -- an environment `environment` made, or a
program built ahead of time. A program with no import declarations shares its environment, as at the
REPL, and is **open**: a file program, a page's script, the REPL itself. In a closed unit:

- What it imports is the binding of the library it came from, and **assigning it is an error, when
  the assignment is expanded** (`assigns-an-import?` in `expander.scm`), before the code could run, so
  a procedure that would assign one is refused where it is defined, not where it is called. Racket and
  Chez refuse it the same way ("cannot mutate module-required identifier", "attempt to assign
  immutable variable").
- A definition of its own of a name it imported makes the name its own, to assign as it likes.
- A name it does not define stays dynamic, since it may be a JavaScript global.

An import is noted as the library system binds it (`%environment-import!`, kept in a table weakly
keyed by environment, since a field on `Environment` would ride on every call frame), and a
top-level definition of the name in the unit forgets it (`bind-defined-variable!`).

**Debugging is open.** An expression typed in a paused frame (`expand-in-environment`) may assign
what the unit imported; what the debugger runs is compiled as nothing would be in a closed unit.

`eval` and `load` already cannot reach a closed program's definitions: `(interaction-environment)`
is an environment of its own beside the program's, as R7RS allows, and `load` uses it. A program
with no import declarations shares the interaction environment, and `eval` there redefines its
procedures, which is why it is open.

Not chosen, and why. Recompiling what assumed a binding when it changes, as V8 does for
JavaScript's globals, keeps everything working but needs every binding to keep the code that relied
on it, and a frame already running would keep the old assumption, with no on-stack replacement to
move it; it waits for a need to patch running programs. Letting the change happen and compiled code
miss it, as Guile's declarative modules and Gambit's `block` declaration do, fails silently.
Treating a page's scripts as one program does not fit how a page loads: its scripts arrive one at a
time, and the console can add to the shared environment at any moment.

**What is compiled for it.** Generating a library's prebuilt table or a program built ahead of
time (`generating-ahead?` in `driver.scm`, which the build scripts set), the compiler leaves out the
test that an inlined primitive's global still holds the primitive where the global is an import of a
closed unit (`fixed-primitives`): nothing there runs a REPL or pauses in a debugger, and the unit
has loaded whole before it is compiled, so no later definition of its own can take the name. Built
ahead of time, the canonical programs ran 1.21x as fast (`benchmarks/results/guards-2026-10-15/`),
and every program gains in its libraries' code.

In the tier, for a closed program or a library it compiles, the same, but two things can change such
an import there: the REPL's debugger may assign it in a paused frame, and the unit may define the name
itself after code using it was compiled. So code compiled taking an import for its primitive gives
every procedure in it, the one compiled over a closure too, a way back to an interpreted closure
(`way-back` in `emit.scm`), asked on entry of the interpreter's fallback cell
(`Interpreter.fallbackCell`), as the debugger's ways back ask its own; the environment notes the
names such code took (`%environment-assume-fixed!`). Should one of them change -- the expander
expanding the debugger's assignment (`%environment-import-assigned!`), or a definition of the name
(`%environment-forget-import!`) -- the cell turns, every such procedure in that interpreter runs as
its closure from then on, and nothing more is compiled so. A procedure left with no way back -- one
not made from a lambda of the program -- would keep taking the import, so a unit with one keeps its
tests. While the tier compiles for DevTools, whose ways back are the debugger's, it keeps them too.

A procedure of `(scheme core)` written in Scheme that an expansion reproduces -- `equal?`, `member`,
`memv`, `memq` against a literal -- has no test at all, since no cell says that a name still holds it:
it is expanded only where its name is taken for good, as above, and otherwise stays a call (*Symbolic
code*).

## The IR, and lowering

Lowering consumes the **analyzed** AST, not source — so macro expansion, hygiene, alpha-renaming and
internal-definition hoisting are already done, and compiled and interpreted code agree on the meaning
of a program by construction rather than by two front ends being kept in step.

It computes the two things code generation needs and the analyzed AST does not record: **tail
position** (the expander makes every application a `TailAppNode` regardless) and **local versus global
reference**.

Lowering is **partial on purpose**. Anything outside the compiler's subset is declined and left to the
interpreter, because a compiler that must handle everything before it handles anything cannot be
shipped incrementally or trusted early.

The pass is Scheme: `src/compiler/ir.scm`, reached through `src/compiler/lowering.js`.

## Self-hosting, and the bootstrap

The compiler is meant to end up in Scheme, because a Scheme compiler good enough to compile a Scheme
compiler is the goal and it cannot be argued from priors. Lowering, code generation, the driver that
decides what to compile and why not, and the tier's decisions about a program's own code are Scheme;
and so is the expander in front of them, `(scheme-js expander)`, whose core forms the compiler lowers
as they are: each node of the evaluator's keeps the core form it was made of (`assembler.js`), and
the host hands the compiler that. What the compiler's Scheme needs from the interpreter --
`new Function`, reading and rebinding environments, the lambda behind a closure, weak tables -- it
imports from `(scheme-js compiler host)`, `src/compiler/host.js`, and the JavaScript entry points in
`index.js` and `tiering.js` only hand arguments across and read back the records it returns.

A compiler written in the language it compiles has to start somewhere. It starts in the
**interpreter**, which loads the compiler's Scheme from source with no compiler at all:

| step | produces |
|---|---|
| the interpreter loads the compiler's library | a working, slow compiler |
| it compiles every library the bundle ships | `src/packaging/compiled_libraries.js` |
| that compiles the compiler's library | `src/packaging/compiled_compiler.js` |

The compiler's Scheme is a library, `(scheme-js compiler)`: `src/compiler/compiler.sld` imports
`(scheme base)`, `(scheme char)`, `(scheme cxr)`, SRFI 1, SRFI 26, SRFI 133's `vector-fold`, SRFI 151,
SRFI 152, `(scheme-js interop)` and the host library, includes `ir.scm`, `cp0.scm`, the emitter's
files, `driver.scm`, `safety.scm` and `tier.scm` in
dependency order, and exports the entry points JavaScript calls, which `lowering.js` hands out. So the list of
files that make up the compiler, and their order, is said once, in Scheme, and SRFI 1's private
helpers stay private to SRFI 1. Its table keeps only what its exports can reach, and what the data
it builds as it loads names: a procedure named only in a table, as `inline.scm`'s expansion builders
are, is reached through the table's form (`data-references` in
`scripts/generate_compiled_compiler.scm`). A lambda written in such a form is not compiled: the form
is run through the interpreter as the library loads, so the closure it makes is interpreted.

Every table has one shape, a map from library name to the procedures that library defines, and is
installed into the library's own environment as the library loads (`installLibraryTable`). A
library's environment also holds everything it imported; `generateEnvironment`'s `ownOnly` option
leaves those out, so no procedure is compiled into two tables.

A shipped library whose table matches its sources is restored from it, its procedures bound from
compiled code and its other forms run, and no closure is made (`libraryRestorer`). One loaded from
source has its table installed over the closures its source made: **each closure runs compiled in
place** (`runCompiled` in `src/core/interpreter/values.js`), staying the object every holder of it
has -- a library that imported it, a value made with it, a name bound to it -- so nothing is
searched or replaced, and installing is only that and recording the closures for a debugger. The
compiler tier's compiles, `compileEnvironment` and a compiled program's procedures are the same: a
closure compiled keeps its identity, `(eq? f (car kept))` after `(define kept (list f))` and `f`
compiled. A closure run compiled stops being marked a closure, the interpreter's mark for entering
its body, and answers as a compiled procedure, with the compiled procedure's raw entry, so neither
tier asks anything more on a call.

The compiler loads its library into **a registry of its own** (`withPrivateLibraries` in
`src/core/interpreter/library_registry.js`): its library holds the tier's state -- the failures it
has warned of, its weak tables, whether it generates for a build -- which a program or a build step
importing the library must not share, and a build step compiling the libraries must see them load.
The shipped libraries it imports are **the process's** (`process-library` in
`src/core/scheme/library_system.scm`): one instance of each, made in the library system's seed's
environment, which the program's registry and the seed share. Each of their procedures then has one
closure; with one closure for each registry, V8 did not specialize their optimized code to the
closure's context, and compiled code calling into the libraries ran 1.05-1.2x slower in a process
than built ahead of time (R163). A program's redefinition of `map` is a binding of its own, which
`(scheme base)` never reads. What sharing does expose is the libraries' state: the compiler warns of
its failures on the error port current when it started, not on one a program has made current with
`parameterize` (`compiler-warning-port` in `driver.scm`).

`npm run prebuild` runs the chain in about 1.8 s from a checked-in build, and about 15 s from
nothing, where the first link compiles every shipped library with the compiler still interpreted.
Both tables come out byte-identical either way. Code generation costs more in Scheme than it did in
JavaScript: about 1.2 ms a procedure against 0.16 ms, measured over 1,014 procedures, most of it
`case` dispatch through `memv`, a code-generation target, so the compiler speeds up as the tier
does. Reading globals through cells (below) made its lowering 1.31x faster and left code generation
where it was.

**The order is the design, not an optimization.** Lowering calls `memq` and `assq` on every scope
lookup and every global it records, and those are themselves Scheme. Compiling the lowering against
an interpreted library is worth 1.33x; against a compiled one, 25x (`npm run benchmark:self-host`).
Almost all of a compiled module's cost can be the interpreted library underneath it.

Every prebuilt table is guarded by a fingerprint of the library's sources -- its `.sld` and each file
it includes -- (`src/compiler/prebuilt.js`), so a stale build costs speed and never correctness.

Because every library the bundle ships arrives compiled from its table, **a page needs no compiler
to get compiled libraries.** The compiler is therefore not in `dist/scheme.js`: it is
`dist/scheme_compiler.js`, which the bundle fetches after it has started, to compile the page's own
code (*Compiling the program's own code*, below); the page does not wait for it.

`runtime.js` stays JavaScript permanently — not because generated JavaScript calls it, but because it
needs native JavaScript features that neither generated code nor Scheme libraries can express, a
`Map` behind hash tables being the clearest case. Chez keeps a C kernel for the same reason.

## What is compiled: procedures, and top-level expressions

A top-level procedure definition is compiled as a procedure. A top-level expression, or the value of
a definition that is not a procedure, is compiled as a thunk and called once, from the interpreter
so that a capture or a move of frames in it finishes where it should (`tryCompileExpression`,
`runCompiledThunk`) -- where it makes a procedure or loops; straight-line code runs once, and
compiling it costs more than running it. A form that defines at top level through `begin` stays
interpreted, since wrapping it would make its definitions internal. This is not a nicety:
`benchmarks/r7rs/src/nboyer.scm` defines stubs and assigns every real procedure from inside one
top-level `(let () ...)`, so with definitions alone compiled it never ran compiled code at all
(R84).

## What is declined, and why

Two different questions, deliberately kept apart.

**Cannot be expressed.** Lowering fails and reports a reason. The procedure stays interpreted.

**The compiler fails.** An error raised while compiling a procedure -- in the lowering, the emitter,
or making the code a function -- is a bug of the compiler's own, and must not change what the
program does, since compiling is only an optimization. The procedure is declined, with "the compiler
failed" and the error's message as its reason, and runs interpreted; a warning naming it goes to the
error port -- the console on a page, standard error under the CLI -- and the failure is kept until
taken (`unless-failing` and `take-compiler-failures!` in `src/compiler/driver.scm`). The test suite,
the canonical harness and `run_tier.js` take them and fail on any, so that the bug is fixed rather
than hidden. One guard per procedure compiled, about 4 microseconds.

**Can be expressed, and might be slower compiled.** A procedure that captures a continuation, or
that a capture unwinds through, is compiled; whether that pays is decided as the program runs.
Compiled frames can take part in a captured continuation, so this is not a soundness question. It
is a speed one: each capture unwinds and saves the compiled frames beneath it, and each re-entry
resumes them, which costs more than the interpreter's copy of its frame stack.

Measured with every such procedure declined and with all compiled (`--decline-captures` on
`benchmarks/run_compiled.js` and `benchmarks/run_r7rs.js`), declining wins on three programs --
`btsearch` 4.5x, `fibc` 1.8x, `ctak` 1.1-1.2x -- and loses on five, by more -- `quicksort` 21x,
`puzzle` 4x, `maze` 3.8x, `contfib` 2.9x, `threads` 1.35x. The winners of declining re-enter their
continuations or capture at every call; the losers escape now and then, which is nearly every
capture in real libraries (`benchmarks/decline_reasons.js --corpus`, results in
`corpus_decline_results.md`: 98% of the procedures declined for a control form ended at `call/cc`).
No static test tells the shapes apart -- both are `call/cc` -- so a count made as the program runs
does:

- **Every compiled frame saved is counted, and every saved frame resumed**, by the procedure's
  resumable form (`reify` and `noteResume` in `src/core/interpreter/unwind.js`). An escape saves a
  frame and resumes it once; so does a frame moved to the heap to make room on the JavaScript
  stack. Backtracking resumes the same saved frame again and again: `btsearch` resumes its frames
  200 times for each save. A procedure nested in another has one resumable form for all its
  closures, so its counts are its lambda's; only a top-level procedure can be switched back.
- **A procedure whose frames are resumed at least four times as often as they are saved, after a
  thousand resumes, is switched back to its interpreted closure, for good**
  (`note-resume` in `src/compiler/tier.scm`, through `switch-back-to-closure!` in
  `src/core/scheme/library_system.scm`): the closure runs as itself again, for whatever holds it.
  It is then no longer recorded, so the debugger's switching leaves it alone. The runtime keeps the counts, since that is where frames are saved and resumed, and asks
  the Scheme only at the resumes it names: first at the minimum, then wherever the ratio could next
  hold, since saves only grow. Asked at every resume instead, `ctak` was 9% slower. Until the
  compiler has started nothing is switched back, which only a program running prebuilt library
  code with its own code interpreted can see. A procedure restored from a library's table has no
  closure, and is never switched back.

That needs the closure, so every procedure is compiled over the one the interpreter made of its
definition, and the pair recorded: the tier, `compileProgram`, `compileEnvironment`, the prebuilt
tables and the canonical benchmark harness all do. A procedure nested in a compiled one has no
closure of its own and stays compiled; so does anything compiled from its analyzed definition
(`tryCompileDefinition`). `safety.scm` keeps the old rule, closed over the call graph, for
`declineCaptures`.

What the count does not catch is a program that captures at every call and resumes each frame
once -- `fibc`, `ctak` -- which is the shape the escape fast path below is for. They ran compiled
slower than interpreted mostly for another reason: each invocation of a continuation across
compiled code threw a `ContinuationUnwind` that was a JavaScript `Error`, and so took a stack trace,
half of `ctak`'s time. A plain object since task 96, they run compiled 1.8 and 4.3 times faster than
interpreted (R139), and the fast path's case rests on escapes in general rather than on them.

An escape also needs less than the protocol gives it. A continuation called while the capture that
made it is still on the stack reifies nothing it will use: a JavaScript `throw` caught at the
capture does, running `dynamic-wind` after-thunks on the way out. What makes that harder than it
looks is that the same continuation may be called again after the capture has returned, and must
then re-enter, so a fast path has to fall back to the full protocol rather than refuse.

The other control forms -- `dynamic-wind`, `parameterize`, `with-exception-handler`, `guard`,
`raise`, and `raise-continuable` -- are now compiled in both ahead-of-time builds and the live tier.
Their wind and handler stacks (`windList` and `handlerList`) are shared runtime state read and
updated by both interpreted and compiled frames, so only `eval` remains in `control-globals` as a
tier decline.

## A program compiled ahead of time

A program can be built so that it runs with no interpreter, expander, reader or library system:
`node repl.js --build PROGRAM -o OUTPUT` writes one ES module, which `node OUTPUT` runs and a page
loads with `<script type="module">` (tasks 98 and 99). The build, `(scheme-js ahead)` in
`scripts/lib/ahead.scm`, writes a table of the program's code, which imports nothing; rollup bundles
it with the runtime, `runMain` in `src/compiler/ahead.js`, which runs it as the module loads and
reports a raise nobody handles as the CLI reports one (`src/packaging/ahead_bundle.js`). The module
has a source map beside it, `OUTPUT.map`, chained through the table's, which the build makes of each
line's span, each span given the path of its file as the build found it -- the program's in its
directory, a library's beside the library's file -- so a file a library of the program's includes,
named like one of the system's, is the program's (`span-placer` in `ahead.scm`); the system's sources,
its libraries' Scheme and the runtime's JavaScript, are ignore-listed. Three things make running it so
possible, and each is a choice the rest of the system has to keep true.

**Every form that runs is compiled, and nothing else is needed.** The build loads the program's
libraries from their source in a registry of its own, noting each top-level form with the core form
it expanded into, as the prebuilt tables' build does, and expands the program's own forms without
running them. It looks for a library's file in the program's directory, then the `-I` ones, then
the system's, and for a file a library includes beside the library's own file first, as most
Schemes resolve an include relative to the file that includes it (`library-resolver` in
`scripts/lib/prebuild.scm`): a file of the program's named like one a library of the system's
includes, `list.scm` say, is not taken for it. Each core form is items, in order: a procedure's definition, bound to compiled code; a
value's, computed by a compiled thunk; a form run for its effect, the same. A macro's definition
expands into nothing, and an expanded program uses no macro, so neither the expander nor the macros'
transformers are carried. A library's few values -- the current ports' cells, `equal-tree-budget`
-- are items like the program's.

**A name is bound where the program would find it, and only what is reached is kept.** Each unit's
imports are replayed as `import-into!` binds them, and each name a piece of code reads is followed
to the item that defined it, through every library that re-exported it, or to a primitive
(`binding-of`). The build follows the code from every item that runs as its unit loads, and keeps
the procedures it reaches: of `(scheme core)`'s 140-odd procedures, a program that prints keeps
about 40, most of them the printer. An import is written from the unit that defined the binding,
by value, as the library system binds one; a primitive imported under its own name is not written
at all, since every unit's environment is inside the runtime's environment of primitives.

**What cannot run is refused by name, at build time, rather than failing as it runs.** Code the
compiler declined, reached from anything that runs -- a procedure naming `eval` or `exit`, for
which there is no compiled code yet -- refuses the program, saying which procedure and why;
so does a constant that cannot be written down, and a primitive the runtime does not carry
(`AHEAD_PRIMITIVES`: those that need nothing of the interpreter or the library system, JavaScript
interop, classes, promises and the command line among them). A constant that can be written down is
written as JavaScript that rebuilds it (`constant-expression` in `scripts/lib/table_writer.scm`), a
list of more than sixteen elements as an array folded into the list: a constructor call for each
pair nests the text as deep as the list is long, and no engine parses that past a few thousand,
SpiderMonkey's shell not past 700 (R172). Unreached, a procedure that could not
be compiled costs nothing. A procedure JavaScript calls back -- a callback, a promise's handler --
runs on the driver, which stands for the interpreter the environment of primitives would otherwise
belong to. A primitive that is a door into a library the library system's seed loads for itself is
that library's procedure instead, compiled with the program (`library-primitives`): `%read`, which
`read` calls, is the reader's `read-from-port`, which checks its port as `read` must, so a program
that reads has the reader compiled in -- about a megabyte more. Under Node the current ports are
the process's standard ones, as the CLI makes them.

**Winds are a list the runtime keeps.** The interpreter keeps `dynamic-wind`'s winds as frames on
its stack, and a program compiled ahead of time has no interpreter. So the runtime keeps them as a
list of `(before . after)`, innermost first (`windList` in `src/core/interpreter/unwind.js`), and
`dynamic-wind` is a procedure of Scheme's over it, `(scheme-js winds)`, supplied in the primitive's
place as `%read` is. A continuation records the list as it is captured; invoking one runs the
after-thunks of the winds it leaves, innermost first, and the before-thunks of those it enters,
outermost first, each with the list set to that wind's outer list, as R7RS 6.10 requires
(`travelTo`). Since the build supplies it, `dynamic-wind` is no control global there: code naming
it is compiled, as a call of an ordinary procedure (`lowering-decline`'s `ordinary`).
`parameterize` is `dynamic-wind` around a change to the parameters' environment (`parameter.scm`),
so it comes with it. Under the interpreter, continuations are the interpreter's, and the list
stays empty.

**Handlers are a list the runtime keeps too.** Each is `(handler . winds)`, the winds those in force
where it was installed, and `with-exception-handler`, `raise` and `raise-continuable` are Scheme
over the list, `(scheme-js handlers)`, supplied as `dynamic-wind` is. A handler is in force for an
extent `dynamic-wind` makes, so a continuation that leaves or enters the extent puts the handlers
back with the winds. They do what the interpreter does: a raise leaves the extents between it and
its handler, running their after-thunks, before calling it -- so a `guard`'s clauses run outside
them, as R7RS's own `guard` runs them -- and raises an error to the handlers outside if the handler
returns; a continuable raise calls its handler where it is. `guard` itself is unchanged: its
`call/cc`, which names `(scheme control)`'s binding, is a capture like any other.

What JavaScript throws -- a primitive's error, or what `error` raises, which compiled code throws
(`raiseFromCompiledCode`) -- the driver with no interpreter hands to that `raise` (`ahead` in
`unwind.js`), so `error` needs no Scheme version. It does so only under a handler installed while it
ran; under one installed before it started, around the JavaScript that called the procedure it
runs, the error goes on through that JavaScript to the driver beneath, as it goes to the run beneath
under the interpreter. A continuation of a driver still running beneath the current one is taken by
a jump through the drivers and the JavaScript between (`jumpIfDriving`), where it used to be
re-entered, which ran the rest of the outer computation inside the callback.

The program runs on the driver that needs no interpreter beneath it (`runAhead`), which finishes
its captures and its moves to the heap itself. Where the compiled tier hands a move to the
interpreter, finishing it in the driver made `earley` a fifth slower, all of it garbage collection
(R140); with no interpreter there is nothing to hand it to, and `earley` compiled ahead of time is
1.2 times slower than under the tier, and the difference is garbage collection: at 200 iterations,
1.05 s of its 3.6 s, against 0.55 s under the tier. Nearly everything else runs as fast or faster
ahead of time: every one of the 45 programs of the canonical suite's default profile runs, at 0.52
to 1.02 times the tier's time per iteration, median 0.93 -- `takl` 0.52, `sum` 0.64, `ctak` and
`mazefun` 0.67 (`benchmarks/run_ahead.js`); `read1` and `dynamic`, which read data files with
`read`, 0.86 and 0.97. Why those are faster was not looked into.

The one file a small program makes is about 1 MB, 160 KB gzipped, against the 8.4 MB, 920 KB
gzipped, a page loads today before its Scheme runs; a program that writes reaches `(scheme core)`'s
printer, and its table, 550 KB, is mostly that, but compresses to 50 KB, so that gzipped, most of
the file is the runtime, 470 KB as written, a quarter of it comments, which nothing minifies yet.
It starts in about 46 ms under Node, where `node repl.js` takes 300, and on a page has finished 31
ms after its navigation began, where today's page takes 205 ms to run the same program
(`benchmarks/run_ahead_startup.js`). A large program's table is large: 15 MB for
`benchmarks/r7rs/src/compiler.scm`, nearly all of it generated code (task 41).

## Tiering

**The interpreter is permanent**, not transitional. It is four things at once, all of which are still
needed after the compiler is finished:

- the **CSP-safe** execution mode, where generating code is forbidden;
- the **reference semantics** for differential testing;
- the **maximum-fidelity debug tier**;
- the compiler's own **bootstrap**.

Under a strict Content-Security-Policy the configuration is AOT plus interpreter, and it needs no
`new Function` anywhere: every shipped library and the compiler's own Scheme are compiled at build
time into ordinary module text. Dynamic paths — `eval`, `load`, the REPL — fall back to the
interpreter. (`js-eval` in `src/extras/primitives/interop.js` is a deliberate interop escape hatch;
it throws under strict CSP, which is acceptable and forces nothing else to depend on `eval`.)

Strict CSP is not a target in its own right, so this is a guarantee to keep, not a constraint on
design: a page under one degrades to interpreted user code, and a test enforces that by making
`Function` throw. An optimization that needs `new Function` is allowed provided the code it
replaces remains as the CSP fallback.

### Compiling the program's own code

A program's own procedures are compiled while it runs, by a tier attached to its interpreter
(`src/compiler/tier.scm`, attached by `src/compiler/tiering.js`) -- on by default in the CLI (`--no-compile` turns it off), in the browser
bundle (`setUserCodeCompilation(false)`), and in both REPLs. The interpreter never depends on the
compiler, which a browser page loads after it has started; it reports to the tier, if one is
attached, and asks it to run top-level forms (`Interpreter.runTopLevel`):

- **A closure bound at top level**, by `define` or by `set!` -- `nboyer` assigns every procedure it
  has from inside a `let` -- in the program's global environment or in the body of a library of the
  program's own. A shipped library's procedures are its prebuilt table's.
- **A waiting closure's calls running out.** Each closure carries a count, zero unless the tier set
  it, checked where the interpreter applies closures; the check costs 1-2% of interpreted call time.

**How the interpreter calls the tier.** It holds the tier's record (`interpreter.tier`), which
carries a Scheme procedure for each of the three -- `bound`, `due` and `form` -- and calls them
directly, from the step that noticed, with compiled frames kept from moving to the heap
(`callSchemeProcedure` in `values.js`); the runtime asks the re-entry policy (`note-resume`, below)
the same way. So the tier's Scheme runs compiled, or in the compiler's own interpreter, and never
where the program's debugger could pause it. Applied instead through the program's interpreter, as
it applies any procedure, each compile's capture -- the compiler's interpreted `emit-guarded` holds a
`guard` -- would unwind into the program's interpreter, which would then run the rest of the
compiler's code (R95). A mode in which the debugger may pause in the system's own code needs exactly
that, and is planned for later (62). Calling a hook costs about 0.1 µs; what the hooks do costs about
2 µs a binding and 0.7 µs a top-level form, and compiling about 3 ms a procedure.

**When.** Compiling a procedure that runs once costs more than interpreting it: a small one takes
0.1 to 0.2 ms to compile, its one call microseconds to interpret, and compiling every definition as
it was made measured 0.5 to 2.5% slower over `benchmarks/run_tier.js`'s programs, never faster
(R144). A procedure whose body loops or makes procedures is compiled when it is bound, since a loop
inside a procedure called once is where time goes and no call count would ever see it; any other is
compiled on its second call, which itself runs compiled, the interpreter applying the procedure as
compiled once the tier has compiled it. A `let` counts as making a procedure, its expansion applying
a `lambda`, though the lowering compiles it as a binding (R145). A top-level expression is compiled,
as a thunk called once, only if it loops. A closure the tier has no name for -- one a top-level form made and keeps in
data, or one an interpreted procedure made -- is compiled over itself once it has been called 200
times (`unnamed-calls-before-compiling`), every closure made while the tier is attached counting its
calls as a top-level procedure's do, and no more than three closures of one lambda: compiling such
forms whole when they ran cost the repository's test files 59% (task 112), and a count of ten cost the
corpus's test programs 12%, where 200 kept them level.

**Compiling everything, for DevTools.** DevTools steps only into compiled code: the interpreter is
the system's own, which it skips, so a procedure's first call would be passed over and a breakpoint
in a procedure not yet compiled has no code to bind to. So a tier can compile eagerly
(`tier-compile-eagerly!`): every procedure as it is bound, a library's at its first call once it has
loaded, every top-level form, and of a definition whose value is not a `lambda`, the value -- the
interpreter binding what the compiled code computes (`compiledForm` in `interpreter.js`), so a
procedure the value holds in data is compiled with it; turned on as the program runs, the procedures
it has bound at top level are compiled at once, which a breakpoint set right after can bind to, and
one waiting elsewhere -- in a library, or a program of its own imports -- at its next call. The
interpreter, finding a waiting closure due at any call while the tier is eager, has the tier compile
it and runs that call compiled. A page turns it on with `scheme-devtools` in its URL, or
`schemeJS.devtools()` in the console, which the tab remembers through reloads until
`schemeJS.devtools(false)`, and then has its scripts wait for the compiler, about 90 ms
(`scheme_entry.js`, `html_adapter.js`); the CLI turns it on when Node's inspector is on, as
`--inspect` turns it on, or with `--devtools`, and `--no-devtools` keeps it off (`cli.js`). Not
reached: a procedure compiled code assigns to a top-level name, which the tier is not told of. A
program built ahead of time needs none of it: every procedure in it is compiled from its first call.

**A way back, for the REPL's debugger.** Compiled whole, a top-level form or a definition's value
makes procedures with no interpreted closure behind them, which the REPL's debugger, pausing only in
interpreted code, could not stop in. So while the tier compiles for DevTools, each procedure
compiled code makes is given a way back (`way-back` in `emit.scm`): its fast form first reads the
interpreter's record of which compiled procedures the debugger runs interpreted (`debuggingCell`,
kept by `interpretForDebugger`), and while that is not none, makes, once, an interpreted closure of
the `lambda` it came from -- the core form, kept beside its IR node (`lambda-core` in `ir.scm`), its
spans with it, in the constant pool -- asks the debugger's choice of it as it asks of a closure the
tier compiled over, and if chosen runs the call as that closure (`wayBack` in `runtime.js`,
`closureOver` in `assembler.js`, which only the runtime the tier's code is given carries, a program
built ahead of time carrying no interpreter). The closure's frame binds what the procedure captured:
a variable by value, or, assigned, by the box the compiled code holds it in, which the frame reads
and writes through (`SharedFrame` in `environment.js`), so a counter's state is the same whichever
runs; the name a `letrec` gave it, the procedure; and a local bound to a constant, which the code
has as the constant, the constant (`constant-origin`). Nothing of it is generated otherwise: the
prebuilt tables and the code of a program not debugged in DevTools are as they were. The check costs
about a nanosecond a call -- a loop doing nothing but call such a procedure ran 11% longer -- and a
frame shares its variables only once the debugger runs a procedure interpreted.

**No on-stack replacement.** Both tiers look a top-level name up at every call. Once the compiled
procedure is bound in the closure's place, the next call through the name -- a recursive call below
frames already made, or the next iteration of a loop written as a self tail call -- runs compiled, and
the frames already on the stack finish interpreted. Every other name holding the closure is rebound
too, as are the copies other libraries imported, since an import copies the value.

**Over the closure, for the debugger.** Every procedure is compiled from the closure the program
made, and the pair recorded, so it runs as that closure while the program is debugged (below), and
its breakpoints fire. That is why a top-level expression that only makes procedures is not compiled:
compiled as a thunk, the procedures it made and kept would have no closure to go back to. The
procedures it binds are compiled when bound instead. A loop's thunk keeps that limitation for any
procedure the loop makes and stores, and compiling everything for DevTools sets it aside.

**When not.** No procedure is compiled while the debugger runs every closure as itself -- a step in
progress, or the program paused -- since it would be switched straight back; a procedure due
meanwhile is compiled on its first call after. With only breakpoints set the tier compiles: one that
holds a breakpoint is switched back to its closure as it is recorded, and the rest run compiled, as
the debugger has the others (R181). A top-level form, which has no closure to go back to, is not
compiled while the program is being debugged at all. Nor while a library is
loading: the compiler is Scheme, and running it defines things, which inside a library's body would
be registered with the scopes that library's macros resolve their free identifiers through. A
library's procedures wait for calls once it has loaded, however they loop: ten, since most of what a
library defines is not hot in any one program -- compiled at their first call, as they were, the
test programs of 21 of 22 libraries that are not shipped ran slower with the tier than without
(`library-calls-before-compiling` in `tier.scm` says why ten).

**Starting the compiler.** The tier's decisions are the compiler's Scheme, so the compiler starts when
the tier is attached: about 130 ms, which a script that compiles nothing now pays as well -- the CLI
running `(display 1)` takes 0.28 s against 0.14 s with `--no-compile`. A program that compiles
anything paid it before too, at its first compile. Most of it is analyzing and running the source of
the compiler and of `(scheme base)`, SRFI 1, SRFI 151 and SRFI 152 in the compiler's own registry, which their
prebuilt tables then replace; making that fast is ranked in `compiler_plan.md`.

**Only top-level procedures.** A procedure nested in one is compiled with it. So a procedure the tier
declines keeps its inner loops interpreted; compiling those separately is possible, since the
interpreter looks a local loop's name up in its frame at every iteration too, but not done.

## The constraints, honestly

| Constraint | Status |
|---|---|
| **1. JS interop** | Met. Scheme closures stay callable JavaScript functions; compiled procedures keep the same wrapper. Value representation is untouched, and compiled code converts at the boundary exactly as the interpreter does -- including where the interpreter is inconsistent: a JavaScript function's integral result reads as exact through `js-invoke` and inexact through a direct call (`Interoperability.md`, *Numbers at the boundary*). No benchmark measures interop yet. |
| **2. Browser + CLI** | Met. Generated code is ordinary JavaScript; the libraries and the compiler are AOT-compiled, and a browser page fetches the compiler after it has started, to compile the page's own code. |
| **3. REPLs in both** | Met. Compilation is a backend *after* `analyze`, so `analyze` stays runtime-callable and `eval`, `load` and macro expansion keep working, and both REPLs compile what is typed into them as it runs, by the policy above. |
| **4. Debuggers in both** | **Met by running compiled code as its closures where it is debugged**, in the CLI and the browser: a procedure holding a breakpoint runs as its closure, and every one while stepping or paused, so every breakpoint fires, the library's and the program's own included, stepping and `:bt` see every frame, and a breakpoint in a callback of the compiled `map` stops the program where it is hit, `map` still compiled. Not reached: code compiled with no closure kept -- `tryCompileDefinition`, and a procedure a compiled top-level loop made and kept -- and debugging compiled code in place, which needs source maps. See below. |
| **5. Multi-shot `call/cc`** | Met, across any number of alternations of compiled and interpreted code. Refused rather than answered: a capture beneath a redefined inlined primitive. A continuation captured above a JavaScript caller that is not compiled code leaves that caller out, as the interpreter's always have. |
| **6. R7RS-small** | The compiler adds two refusals: the capture above, and `raise-continuable` handed to a compiled procedure as a value. The rest are the interpreter's: `equal?` on circular structure, `read-char` returning strings, and the file procedures returning a procedure's exact integer as inexact. Both conformance suites pass with the standard library interpreted and compiled, inside `npm test` -- three of Chibi's only because its runner rescues a failure whose values agree once converted to JavaScript (R85); and passing them is not evidence of completeness, since neither tested `call-with-port`, which was missing. |

Constraint 4 has **two mechanisms, not one**, which is what every real toolchain ships:

- **Declining to optimize what is being debugged** -- shipped per procedure. While a program is
  being debugged, the closures run compiled that hold a breakpoint run as themselves again, and every
  one while a step is in progress or the program is paused (`debugger-interpretation` in
  `src/core/scheme/debugger.scm`, `Interpreter.interpretForDebugger`, `interpret-compiled-over!` in
  `src/core/scheme/library_system.scm`): its own and its libraries', which the registry's other
  programs share and get back once none of them is being debugged.
  The closures are recorded when they are made to run compiled, by the library registry current
  then, each with the environment it was compiled in. Whatever holds a closure holds the object
  switched, a program's data too. The equivalent of compiling at `-O0` while debugging. A
  shipped library restored from its table makes no closures (`libraryRestorer` in
  `src/compiler/prebuilt.js`), so its procedures stay compiled while a program is debugged, and a
  breakpoint inside one is reported as being in compiled code: the user's choice, since
  debugging compiled code in place, below, is what is to reach them. A library loaded from its
  source -- one without a table, or whose table is stale -- switches as before.
- **Debug info** -- source maps and emitted debug points, so compiled code can be stepped and
  inspected in place, without switching. This is what calling convention B was chosen for: one live
  Scheme frame is one JavaScript frame, so DevTools can show a Scheme stack. Its frames are named for
  their procedures and mapped to their places in the file or page script the code was read from
  (*Compiled code in a stack trace*), so a breakpoint set in a Scheme file stops there, and a step
  goes from a program's Scheme into its JavaScript and back, and from its JavaScript into its Scheme
  and back, without stopping in the system between: the bundle's own source map lists every source
  in it as ignore-listed (`rollup.config.js`), which DevTools skips unless its user asks otherwise.
  The tier compiles only a page's own code; the system's Scheme comes compiled in the prebuilt
  tables, inside the bundle, each mapped to its Scheme and ignore-listed, the bundle's map chained
  through theirs.

The first is not a lesser substitute for the second. Lowering beta-reduces immediately applied
lambdas into bindings, lifts nested procedures into factories, inlines primitives and boxes assigned
locals; a source map maps *locations*, and cannot resurrect a binding that no longer exists. So debug
info yields "optimized out" exactly where a user is most confused, and the interpreter yields the
real value.

### Running compiled code as its closures where it is debugged

The debugger pauses only between the interpreter's steps. Compiled code takes none, so a breakpoint
inside it could not fire. Worse, a breakpoint in an *interpreted* procedure that compiled code
called was reached in a synchronous nested run of the interpreter, which cannot wait: in the browser
REPL, a breakpoint in a procedure given to the compiled `map` was reached on every element and the
program stopped only when `map` returned. The first fix switched the whole program while it was
debugged, since it is the compiled library that makes the nested runs, and the whole program then ran
at the interpreter's speed.

Now such a run moves the compiled frames beneath it to the heap, as a continuation captured there
would, and the step is taken again, and paused at, by the run that finishes the move -- the
asynchronous loop's, which can wait (`beginStepAgain` in `unwind.js`, `Interpreter.step`). No
continuation is taken: the frames go on the stack as a move for a call too deep to make puts them,
with the nested run's own on top. So only what a breakpoint is in need run as its closure, and every
procedure while a step is in progress or the program is paused, since a step may go anywhere. A
program using the compiled library, debugged with a breakpoint in a procedure it does not reach,
runs in 0.15 s with only that procedure switched, where switching the whole program took 1.6 s.

- **What switches.** The pairs are switched through the frames that hold them -- in the program's
  global environment and in every library loaded in the current registry -- so the cells compiled
  code reads globals through follow, and compiled code still running calls the closures from its
  next call on. A registry's libraries are switched back once none of its programs is being
  debugged.
- **When.** `SchemeDebugRuntime.updateInterpretation`, on setting or removing a breakpoint, stepping,
  pausing, resuming, enabling or disabling, and at the start of each asynchronous run, which catches
  a library loaded during the session. An enabled runtime with nothing set costs nothing: the CLI
  REPL enables one at start-up.
- **What it gives.** Every breakpoint fires, the library's included, beneath compiled code too; a
  step goes into any procedure; `:bt` has every frame; every local is an interpreted binding, by its
  own name. In the CLI and the browser alike.
- **What it does not reach.** A procedure compiled with no closure to go back to --
  `tryCompileDefinition` compiles from the analyzed definition, and the REPL's `:break` still warns
  that a breakpoint there will not fire. A compiled procedure a program holds in a data structure,
  or has captured in a closure. A pause the program asks for itself, `(pause)`, inside a nested run:
  it is not a step the debugger stops at, so it is not taken again. A nested run that JavaScript
  other than compiled code started -- a callback the host calls -- cannot move what is beneath it,
  and a breakpoint there stops the program once that JavaScript returns, as without compiled code.

- **The system's own Scheme, opened to it.** Restored from its tables, a shipped library has no
  closures, and the compiler runs in a registry and on an interpreter of its own, its hooks called
  directly by the evaluator: none of it stops at a breakpoint or takes a step. With the system open
  to the debugger -- `--debug-system` in the CLI, `scheme-debug-system` in a page's URL, chosen as the
  process starts -- each shipped library loads from its source, the registry's own, its table
  installed over the closures it made, which run compiled until the debugger asks for them, as a
  program's do. The compiler loads so too, in its own registry, which is opened to the program's
  debugger (`open-registry-to-debugger!` in `library_system.scm`) so that its closures are switched
  with the program's; its interpreter joins the run in progress, as the library system's seed's does,
  so that a closure of the compiler running as itself runs in the program's run; and the evaluator
  applies the tier's `bound` and `due` in that run, as it applies any procedure
  (`applied-in-program` in `tier.scm`), where a direct call would be a nested run that cannot wait
  (R95). A breakpoint in `list.scm` fires and a step enters `map`; one in `driver.scm` fires while the
  tier compiles a program's procedure, and the compile finishes when the program resumes. The
  library system, the reader and the expander are not opened yet: something compiled has to read
  every other library's source, so they would be made a second time from theirs. The debugger's own
  Scheme never is, so that stepping never enters the code that steps. A one-line program starts in
  0.50 s in the mode, against 0.25 s.

| Context | Interpreted code | Compiled code |
|---|---|---|
| CLI REPL | the `:break` / `:step` / `:bt` debugger | runs as its closures where a breakpoint is, or everywhere while stepping |
| Browser | the REPL debugger, cooperative under `runAsync` | runs as its closures where a breakpoint is, or everywhere while stepping; in place through DevTools and source maps, the system skipped as ignore-listed |

## How this is verified

The gap first, since it is what to distrust: CI runs only on `main` and never loads the browser
tests. `compiler_plan.md` ranks closing it.

- **6,124 tests**, Node and browser, via `npm test`.
- **A differential fuzzer** (`tests/fuzz/`): a generator, written in Scheme, builds programs from a
  seed -- loops, closures, assignments, escapes, a continuation captured at a random site and
  re-entered twice, errors raised and caught or not, `dynamic-wind`, multiple values, higher-order
  calls through the library, recursion deep enough to move frames, alternating between the tiers --
  and says which procedures to compile. Each is run with everything interpreted and with the
  library and those procedures compiled, and the answers compared. 120 fixed seeds run in
  `npm test`; `node tests/fuzz/run_fuzz.js` runs as many more as wanted. Five bugs reintroduced into
  the capture, moving, boxing and liveness machinery were each found within the first 27 programs.
- **R7RS conformance, in both library configurations**: the chapter tests and Chibi's, 1,201 in
  all, run with the standard library interpreted and again with it installed from the prebuilt tables
  as a browser installs it, which is also checked to have happened (`compliance_tests.js`).
- **Whole-program correctness**: 41 canonical programs run end to end under *both* tiers and checked
  against expected results that came from Gambit — `npm run test:programs`, 8.2 s, inside `npm test`.
  This is the check that catches what unit tests structurally cannot: three compiler defects in one
  increment were found here and missed by 2,344 unit tests.
- **Cross-tier differential on the compiler's own source**: `npm run benchmark:self-host` lowers 993
  lambdas interpreted, compiled, and compiled-with-compiled-library, and refuses to report timings
  unless all three agree. The interpreted run is the reference semantics, so a disagreement means the
  tier changed the meaning of the compiler.
- **Workload classes are never blended.** Eight classes — call, fixnum, bignum, flonum, list, vector,
  string, continuation — reported separately, because there is no average Scheme program to weight
  them against and a single number is what hid an overfitting problem before. Ship rule: an
  optimization is worth shipping when it improves at least one class and regresses none.
- **Each code-generation decision also has a targeted benchmark**, `npm run benchmark:codegen`
  (`benchmarks/run_codegen.js`), timing the construct it changes in the shapes that decide its cost,
  in both tiers, with the tiers' answers compared. The suite is blind to a construct its programs do
  not use hot: `case` dispatch got up to 30x faster compiled without moving a class.
- **The self-host benchmark compares compilers, not macros.** It lowers lambdas from real programs,
  so a macro change changes its workload; a per-pass figure across one is not a speed change.

## Where the rest of the reasoning lives

Per-module rationale is in the module headers, which are edited with the code:

| | |
|---|---|
| `src/compiler/ir.scm` | the IR's shape; what the Scheme subset costs to write in |
| `src/compiler/emit.scm` | both forms of a procedure; statements as data |
| `src/compiler/lift.scm` | lifting, and `letrec` |
| `src/compiler/liveness.scm` | what a suspended frame saves |
| `src/compiler/inline.scm` | primitive expansions, tower-faithful |
| `src/compiler/lowering.js` | hosting the compiler's Scheme; the bootstrap in detail |
| `src/compiler/driver.scm` | what is compiled, what is declined and why, and the records the entry points return |
| `src/compiler/safety.scm` | the call-graph closure, and its measured trade-off |
| `src/compiler/tier.scm` | when a program's procedures are compiled, installing them, and the re-entry policy |
| `src/compiler/host.js` | what the compiler's Scheme takes from the interpreter's JavaScript, and why each is there |
| `src/compiler/prebuilt.js` | staleness, and why arity rather than names |
| `src/compiler/runtime.js` | the trampoline, stack room and moving frames, global cells, reporting a non-procedure, procedure marking |
