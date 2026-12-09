# Scheme-JS's interpreter: the foundations the compiler stands on

Research notes on Scheme-JS's interpreter and front end, as raw material for articles and papers.
Written against branch `compiler-investigation` at commit `4f6d37d` (dated 2026-10-18; read 2026-11-06),
**brought to HEAD `224bf8b`, 2026-12-08**. Sections 1–12 keep their numbers, which other documents
cite; each was revised where the code changed, and a passage that was superseded says what changed and
when. The largest change is P7.2 (2026-12-07), in §2: locals in slots, primitives applied in place, a
`let` made no procedure. Section 13 is new: the interpreter, expander, value and interop items of tasks
137–185 that fit no earlier section. The compiler that runs as a tier above this interpreter is
described in [design.md](design.md).

Citations: `[frames.js:614](../../src/core/interpreter/frames.js#L614)` is a line of code; `R6` is an
entry of [`docs/compiler_findings.md`](../compiler_findings.md); "task 45" a row of
[`docs/compiler_plan_completed.md`](../compiler_plan_completed.md); "P7.2" a milestone of
[`docs/new_compiler_optimizer_plan.md`](../new_compiler_optimizer_plan.md), whose row is in the same
completed file. References are cited by their keys in [references.bib](references.bib). Where a document
and the code disagree, the code is described and the disagreement listed at the end.

The interpreter is permanent: it is "the CSP-safe execution mode", "the reference semantics for
differential testing", "the maximum-fidelity debug tier" and "the compiler's own bootstrap"
([compiler_design.md:1846-1849](../compiler_design.md#L1846)). A port of its evaluator to Scheme was
built and closed unmerged (task 68), and its speed is 2–16% of a typical first run (task 140); it
remains JavaScript by decision. What made its speed matter again was the user: `--no-compile`, the REPL
and its debugger interpret everything, and P7.2 was built for them (§2).

---

## 1. A register machine under a trampoline

**Registers.** A run holds five registers in an array
([interpreter.js:426-437](../../src/core/interpreter/interpreter.js#L426);
[stepables_base.js:17-25](../../src/core/interpreter/stepables_base.js#L17)): `ANS` (0), the answer of
the last computation; `CTL` (1), the next node or frame to execute; `ENV` (2), the lexical environment;
`FSTACK` (3), the frame stack, which *is* the continuation; `THIS` (4), the JavaScript receiver of a
method call.

**Executables.** Everything `CTL` can hold extends `Executable`, which has a `source` span and a
`step(registers, interpreter)` method ([stepables_base.js](../../src/core/interpreter/stepables_base.js)).
There are two families: *nodes*, the program's code, made by the assembler from core forms
([ast_nodes.js](../../src/core/interpreter/ast_nodes.js): `LiteralNode`, `VariableNode`,
`LocalVariableNode`, `ScopedVariable`, `LibraryVariableNode`, `LibrarySetNode`, `LambdaNode`, `LetNode`,
`LetRecNode`, `IfNode`, `SetNode`, `DefineNode`, `TailAppNode`, `CallCCNode`, `BeginNode`, `ImportNode`,
`DefineLibraryNode`, `DefineSyntaxNode`, `DynamicWindInit`, `RestoreContinuation`,
`CallWithValuesNode`, `WithExceptionHandlerInit`, `RaiseNode`, `InvokeExceptionHandler`); and
*frames*, the rest of a computation, pushed on `FSTACK`
([frames.js](../../src/core/interpreter/frames.js): `LetFrame`, `LetRecFrame`, `IfFrame`, `SetFrame`,
`DefineFrame`, `BeginFrame`, `AppFrame`, `ApplyFrame`, `DebugExitFrame`, `DynamicWindSetupFrame`,
`WindFrame`, `RestoreValueFrame`, `CallWithValuesFrame`, `ExceptionHandlerFrame`,
`RaiseNonContinuableResumeFrame`, and for compiled code `CompiledFrame`, `MovedFrames`,
`CompiledEntryRemainder`). A factory module breaks the import cycle between nodes and frames
([frame_registry.js:1-7](../../src/core/interpreter/frame_registry.js#L1)).

**The trampoline** is `Interpreter.run`
([interpreter.js:426-639](../../src/core/interpreter/interpreter.js#L426)): `step` returns `true` to
continue with a new `CTL` (a tail transfer, which grows no JavaScript stack) or `false` when a value is
in `ANS`; then if `FSTACK` is empty the run returns the answer, and otherwise it pops the next frame
into `CTL`. Every application is a `TailAppNode`, whose step evaluates operands and applies; a
non-tail position is made non-tail by the frame its parent pushed. The machine therefore uses constant
JavaScript stack for any Scheme recursion depth; the stack it uses is the heap array `FSTACK`. An
asynchronous variant, `runAsync` ([interpreter.js:896](../../src/core/interpreter/interpreter.js#L896)),
yields to the event loop every 1,000 steps by default and waits while the debugger is paused.

**Lineage.** The project's citations document attributes the design to three sources
([core-interpreter-implementation-citations.md](../core-interpreter-implementation-citations.md);
PDFs in `docs/`, listed in [REFERENCES.md](../REFERENCES.md)):

- Joe Marshall, *A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted)*
  (`marshall2025method`): the register machine (`ans`, `ctl`, `env`), the master loop calling `Step`
  until it returns false, and a `true` return as a tail transfer.
  - **What it is.** A 2025 blog post on *Abstract Heresies* that Marshall wrote with an AI's help, not
    a paper ([bibliography.md](bibliography.md), correction 1).
  - **Misattributed phrases.** The phrases the citations document quotes as Marshall's ("three
    sacred registers", "Law 3: The Hop") come from its AI-written summary.
- Joe Marshall, *An Unexceptional Implementation of First-Class Continuations* (ILC 2009,
  `marshall2009unexceptional`; the PDF in `docs/` is a preprint with the shorter title): the boolean
  return protocol, the answer kept in a register rather than allocated, and a distinguished sentinel
  signalling a control change rather than an exception — which the compiler uses for capture
  ([design.md §3](design.md)).
- Pettyjohn, Clements, Marshall, Krishnamurthi and Felleisen, *Continuations from Generalized Stack
  Inspection* (ICFP 2005, `pettyjohn2005continuations`): frames as the defunctionalized representation
  of the continuation, capture as a snapshot of them, procedure fragmentation at call boundaries.

The difference from all three, as
[continuation_implementation_techniques.md:112-119](../continuation_implementation_techniques.md#L112)
puts it: the interpreter keeps an **explicit** frame stack always, so `call/cc` copies an array and
needs neither ANF conversion nor fragmentation; exceptions are used only to cross JavaScript
boundaries. Pettyjohn et al.'s technique — the native stack until a capture — is what the *compiler*
implements (design.md §3, §6).

R0 judged the model sound and its encoding the problem: "The register machine … with an explicit frame
stack and a trampoline is exactly the architecture the attached papers advocate … The *encoding* is the
problem, not the *model*." Its profile of `fib(25)`: `AppFrame.step` 23.2%, megamorphic dispatch in
`Interpreter.step` 12.0% (about 30 classes reach `ctl.step`, so V8 forms no inline cache), node steps
11.5%, the trampoline 6.9%, `Environment.lookup` 5.9%, `extendMany` 4.5% (R0).

## 2. What Stage 1 changed, and what P7.2 changed

### Stage 1 (2026-09)

- **Operands that cannot capture are evaluated in place** (R5). "A literal or a variable reference
  cannot capture a continuation", so there is nothing to suspend inside one; `TailAppNode.step` and
  `continueApplication` evaluate literal, variable and library-variable operands directly instead of
  pushing an `AppFrame` and bouncing through the trampoline
  ([frames.js:614-656](../../src/core/interpreter/frames.js#L614);
  [ast_nodes.js:552-600](../../src/core/interpreter/ast_nodes.js#L552)). Alone this took `fib` from
  268 ms to 141 ms and cut dispatches about 5x. It is switched off while the debugger is enabled,
  "since the debugger's breakpoint check happens per dispatch".
- **Frames are immutable** (R6). `AppFrame.step` builds a fresh frame per operand rather than advancing
  in place, because `call/cc` copies the frame *array* and shares the frames, so mutating one would let
  a continuation see operands evaluated after its capture; cloning at capture is ruled out because
  `dynamic-wind` finds the common ancestor of two stacks by frame *identity*
  ([frames.js:346-353](../../src/core/interpreter/frames.js#L346)).
- **No lexical addressing — then** (R4). Environments were a chain of `Map`s from renamed names to
  values; a lookup walked the chain, one hash probe per frame. Profiling after the other Stage 1 changes
  put all variable lookup at about 15%, worth about 1.17x if removed, so it was skipped. P7.2 built it
  (below) and measured more than R4 predicted; R4 is annotated with that since 2026-12-08.
- **The floor** (R7): the gap to Gambit's `gsi` closed from about 26x to about 8x; "the remaining ~55%
  is frame machinery that cannot be removed without changing the model". Changing the model is the
  compiler. P7.2 removed much of that machinery without changing the model (below); R7 is annotated
  with that since 2026-12-08.

### P7.2 (2026-12-07): locals in slots, primitives applied in place, a `let` made no procedure

Asked for by the user, closing task 125 (`d2f8d86`). A profile of ten canonical programs interpreted put
50–60% of their time in the trampoline's machinery, 5–23% in looking names up through frames that were
maps, and 3–6% in making closures (CHANGES.md, *P7.2*). Three changes, each chosen by a profile of the
last; the step after each is in the table below.

- **Primitives applied in place** (`applyInPlace`, [frames.js:875-985](../../src/core/interpreter/frames.js#L875)).
  R5 had stopped at operands that are literals or variables. Now an operand, or an `if`'s test
  ([ast_nodes.js:457](../../src/core/interpreter/ast_nodes.js#L457); `branchInPlace`,
  [frames.js:1038-1044](../../src/core/interpreter/frames.js#L1038)), that applies a *primitive* — a
  function marked `SCHEME_PRIMITIVE` and not compiled
  ([frames.js:919](../../src/core/interpreter/frames.js#L919)) — to literals, variables and other such
  applications is applied where its value is wanted, its first three operands held in locals so that
  most calls make no array. Through the trampoline, `(tak (- x 1) y z)` had cost four frames and a dozen
  steps to make one call. Nothing in such an application can capture a continuation, so this is what
  the trampoline would have done; the one difference is that a primitive that calls Scheme back sees,
  beneath its call, the frames on the stack without the applications still waiting, none of which is a
  wind's. Where it cannot finish — an operator that is not a primitive, an operand that is something
  else, a primitive answering with a pending call (`apply`, `call/cc`, `raise`) or with the unwind
  sentinel — it answers `LEFT`, and each waiting application puts its frame beneath what was left
  (`waitBeneath`, [frames.js:1021-1026](../../src/core/interpreter/frames.js#L1021)), so the stack is
  the one the trampoline would have built and "nothing is done twice". Not done while debugging.
- **Locals in slots** (`FrameShape`, [environment.js:272](../../src/core/interpreter/environment.js#L272);
  `LocalFrame`, [environment.js:306](../../src/core/interpreter/environment.js#L306); the assembler,
  [assembler.js:26-31](../../src/core/interpreter/assembler.js#L26)). A procedure's call and a `letrec`
  make a frame holding its variables in an array laid out once by the assembler: the parameters or the
  `letrec`'s names, then the names the body defines. Slot 0 is the procedure: a call's frame *is* the
  array its operator and operands were evaluated into (`enterFrame`,
  [frames.js:537-551](../../src/core/interpreter/frames.js#L537)), so binding the arguments makes
  nothing — which R6 allows, since no continuation holds that array. A reference to a variable of a
  frame around it is a `LocalVariableNode`, its frame's depth and its slot
  ([ast_nodes.js:102-135](../../src/core/interpreter/ast_nodes.js#L102)); any other is a
  `VariableNode` whose lookup by name starts past the frames that cannot bind it (`reference`,
  [assembler.js:163-172](../../src/core/interpreter/assembler.js#L163)). A slot whose definition has not
  yet run holds `UNBOUND` ([environment.js:10](../../src/core/interpreter/environment.js#L10)), and the
  name is then looked up around the frame, as a missing entry of a map was. Whatever reads a frame by
  name — `set!` and `define`, the debugger's `:eval` and its locals, compiled code reading a closure's
  variables — reads a frame of slots through `ownValue`, `hasOwn` and `setOwn`
  ([environment.js:327-346](../../src/core/interpreter/environment.js#L327)), and its `bindings` and
  `nameMap` are made from the slots when asked for. A body that imports, or holds a node the expander
  was handed whole, may bind names its shape lacks; its scope is marked *open*, a name it does not
  hold is looked for in it by name, and what such a binding adds is kept beside the slots (`extra`).
  A method call's receiver is the frame's `self` field
  ([frames.js:547](../../src/core/interpreter/frames.js#L547)) rather than a frame of its own.
- **A `let` makes no procedure** (`TailAppNode.step`,
  [ast_nodes.js:581-587](../../src/core/interpreter/ast_nodes.js#L581); `applyValues`,
  [frames.js:785-795](../../src/core/interpreter/frames.js#L785)). Counted, 72–90% of the closures
  `earley`, `conform`, `compiler` and `peval` made were `let`s — a lambda applied where it is written,
  each made with three functions and a dozen properties to be called once. The lambda node is now the
  operator's value, and is applied as itself, its frame made around the application's environment. The
  compiler does the same with such a `let` (design.md §13).

Measured, each program in a process of its own, two processes each, mean seconds, against `206835d`
(CHANGES.md, *P7.2*). Interpreted with the libraries compiled (`sjs-interp`):

| program | before | in place | slots | `let`s | ratio |
|---|---|---|---|---|---|
| `tak` | 3.35 | 1.86 | 1.37 | 1.36 | 2.46x |
| `deriv` | 2.91 | 2.10 | 1.86 | 1.86 | 1.57x |
| `nqueens` | 2.88 | 1.25 | 0.96 | 0.98 | 2.93x |
| `earley` | 4.22 | 3.39 | 1.69 | 1.37 | 3.08x |
| `peval` | 3.38 | 2.47 | 2.00 | 1.64 | 2.06x |
| `browse` | 3.37 | 1.89 | 1.46 | 1.25 | 2.70x |
| `fibfp` | 3.48 | 2.20 | 1.96 | 1.96 | 1.78x |
| `matrix` | 3.18 | 2.36 | 1.62 | 1.39 | 2.29x |
| `conform` | 3.07 | 3.11 | 2.45 | 2.18 | 1.41x |
| `compiler` | 3.43 | 2.96 | 2.30 | 2.03 | 1.69x |

With nothing compiled (`sjs-pure`, as `--no-compile` runs), 1.60x (`fibfp`) to 2.90x (`earley`).
`run_evaluator.js`'s kernels, best of five, ms: `fib 20` 16.3 → 8.8; `tak 18 12 6` 57.6 → 23.2; a named
`let` of 100,000 97.3 → 31.6; a list built and walked 48.8 → 28.2; two `let`s in a loop 264.5 → 67.9; a
closure that assigns 120.5 → 71.1. Task 68's evaluator written in Scheme and compiled went from 1.08x the
interpreter's time to 2.52x. In the ninth stocktake, run at `d2f8d86` (2026-12-07), interpreted was
1.4–2.8x faster in every class, and with nothing compiled Scheme-JS took 0.17–0.60 of BiwaScheme's time
by class (from 0.42–0.79) and 4.7–12.7 times Gambit's interpreter's (from 9.3–18.2), against the
stocktake before ([results.md](results.md) §4). R7's ~8x after Stage 1 was one figure for the benchmark
suite of the time, not a range by class.

**What this says about R4 and R7.** R4 put all variable lookup at about 15% and the gain from removing
it at about 1.17x; P7.2's profile put name lookup at 5–23%, and slots alone took `earley` from 3.39 to
1.69 s, 2.0x. R7 said the remaining frame machinery could not be removed without changing the model;
applying primitives in place removed much of it within the model, since it only declines to make frames
where nothing can capture. R4 had priced addressing at reworking `SyntacticEnv`, the environment
representation, `StateInspector` and the REPL's `:eval`; P7.2 left the expander alone, laid the slots out
in the assembler, and kept every reader by name working through `ownValue`. Both entries carry an
annotation dated 2026-12-08 that says so ([compiler_findings.md](../compiler_findings.md), R4 and R7);
no new R-number was made, since the contradiction is the annotation's.

**Not built.** The other half of what P7.2 named, a closure-threaded interpreter (Feeley and Lapalme,
`feeley1987closures`), in which each node is compiled to a JavaScript closure. After the three steps a
profile is the trampoline's own dispatch — stepping nodes, continuing applications, the register array —
which closures in place of nodes would keep, since a continuation is still taken by copying the frame
stack. Found on the way: making a closure under a name computed at run time
(`{ [name]: function … }[name]`, §11) was 8–13% of a profile after the second step; most of those
closures were `let`s, which the third step makes none of, and the names were kept.

**What still reads by name.** The frames outside every procedure — a library's or a program's global
environment, and the frame the REPL's debugger gives a procedure compiled code made when it runs it
interpreted again (`SharedFrame`, [environment.js:489](../../src/core/interpreter/environment.js#L489)),
whose variables the compiled code shares — are `Map`s, read by name; and a free name still ends at
JavaScript's `globalThis` (§11). The paths that enter a closure with no shape with a frame of `Map`
bindings remain ([frames.js:721-781](../../src/core/interpreter/frames.js#L721); `LetRecNode.step`,
[ast_nodes.js:400-413](../../src/core/interpreter/ast_nodes.js#L400)), though every `LambdaNode` and
`LetRecNode` the assembler makes carries a shape (discrepancy 12).

## 3. `call/cc`: capture and reinstatement

**Capture** ([ast_nodes.js:608-651](../../src/core/interpreter/ast_nodes.js#L608)). `CallCCNode.step`
finds the nearest `SentinelFrame` on `FSTACK` (the start of this run's own frames). If it is marked as
refusing captures, it raises (design.md §6); if it is marked `compiledBoundary`, compiled frames lie
beneath this run on the JavaScript stack and the capture must unwind through them (`beginCapture`,
throw `CaptureUnwind`; design.md §6). Otherwise it makes a continuation of the current stack
(`createContinuation`, [values.js:625-646](../../src/core/interpreter/values.js#L625)), which stores a
*copy* of the `FSTACK` array — `[...fstack]` — sharing the frames themselves, and, since P1.4, the winds
list in force (`winds`; §5); then it applies the receiver. A continuation is a callable JavaScript
function, so JavaScript can invoke it.

**Reinstatement** (`invokeContinuationFrom`, [frames.js:385-500](../../src/core/interpreter/frames.js#L385)):

1. Find the common ancestor of the current and target stacks by frame identity.
2. Collect the `WindFrame`s to leave (current stack above the ancestor, innermost first) and to enter
   (target stack above the ancestor, outermost first), and, since P1.4, the winds of the list in force
   to leave and of the continuation's list to enter, each thunk run with the list of its extent in force
   (`SetWindsNode`, [frames.js:439-454](../../src/core/interpreter/frames.js#L439),
   [505-519](../../src/core/interpreter/frames.js#L505)). Build a sequence of nodes — each leaving
   extent's after-thunk, each entering extent's before-thunk, then `RestoreContinuation(target, value)` —
   run through a `BeginFrame`.
3. **Within a run**: if the two stacks share everything up to this run's sentinel, the jump stays in
   this run — "a jump to one of its own continuations stays in it, and the run returns to the
   JavaScript that started it" ([frames.js:410-421](../../src/core/interpreter/frames.js#L410)).
4. **Across runs**: otherwise sentinel frames are filtered from the target stack and, if this run is
   nested, a `ContinuationUnwind` is thrown carrying the new registers; each enclosing `run` rethrows it
   until the outermost adopts the registers
   ([interpreter.js:530-583](../../src/core/interpreter/interpreter.js#L530)). A run whose own sentinel
   is in the target takes the jump itself instead of passing it out (task 86, R115: SRFI 135 failed to
   load because an escape in a run JavaScript started was thrown to the outermost run).
   `ContinuationUnwind` is a plain object, not an `Error`: as an `Error` it took a stack trace at every
   invocation, half of compiled `ctak`'s time (task 96, R139;
   [values.js:1066-1098](../../src/core/interpreter/values.js#L1066)).

Multiple values: a continuation invoked with several arguments delivers a `Values` object, as
`values` does ([values.js:609-613](../../src/core/interpreter/values.js#L609)).

## 4. Nested runs: where JavaScript and Scheme call each other

A Scheme procedure called from JavaScript runs in a *nested* run on the JavaScript stack.
`runWithSentinel` ([interpreter.js:676-692](../../src/core/interpreter/interpreter.js#L676)) starts a
run whose initial stack is the Scheme stack at the point Scheme last called out to JavaScript (the
parent context), topped by a `SentinelFrame`. When the run's own work is done the sentinel's step
throws `SentinelResult` with the answer, and the run returns it to JavaScript
([interpreter.js:119-216](../../src/core/interpreter/interpreter.js#L119)). The parent context comes
from `jsContextStack`, pushed each time the interpreter calls a JavaScript function — recorded by
reference and depth and copied only if asked for, since "every primitive application goes through
here, and the overwhelming majority of primitives never re-enter Scheme"
([interpreter.js:371-404](../../src/core/interpreter/interpreter.js#L371)). The parent context is what
lets a continuation captured inside a callback carry the `dynamic-wind` extents of the Scheme code
around the JavaScript call. A primitive applied in place (§2) pushes the same context, but the
applications still waiting on it are not on the stack it records
([frames.js:949-966](../../src/core/interpreter/frames.js#L949)).

A sentinel also records two facts for compiled code: `compiledBoundary`, that compiled code called
this run and can pass an unwind on; and `refusesCapture`, that an inline expansion of a redefined
primitive is beneath ([interpreter.js:158-176](../../src/core/interpreter/interpreter.js#L158)). A
continuation captured above a JavaScript caller that is not compiled code leaves that caller out and
"works as an escape" ([unwind.js:45-55](../../src/core/interpreter/unwind.js#L45)).

An interpreter may *join the run in progress* (`joinsRunInProgress`): the seed's, which runs the shared
libraries (§12), and, under `--debug-system`, the compiler's (task 62). A procedure of such an
interpreter, called from compiled code or JavaScript, runs on the interpreter whose run is innermost
(`callHost`, [interpreter.js:652-661](../../src/core/interpreter/interpreter.js#L652)), and a run it
starts while another interpreter's is in progress counts as nested in that one (`nestedInAnother`,
[interpreter.js:458-463](../../src/core/interpreter/interpreter.js#L458)). Task 137 found why (R178): a
shared procedure the program called ran on the seed's interpreter, which took a continuation the program
captured as its own and ran the rest of the program's form twice.

## 5. `dynamic-wind`

**Since P1.4 (`45835f5`, 2026-12-03), one mechanism in every configuration.** The winds in force are a
Scheme list of `(before . after)`, innermost first, which the runtime holds (`windList`,
[unwind.js:1266-1282](../../src/core/interpreter/unwind.js#L1266)), and `dynamic-wind` is Scheme over it
(`winds.scm`, [winds.scm:1-31](../../src/core/scheme/winds.scm#L1)), included in `(scheme core)`
([core.sld:10-11](../../src/core/scheme/core.sld#L10)): call the before-thunk, push the pair, call the
body, pop it, call the after-thunk, return the body's values. A continuation records the list as it is
captured (§3), and invoking one goes from the list in force to its own, running the after-thunks of the
winds it leaves and the before-thunks of those it enters (`travelTo` and `commonWinds`,
[unwind.js:1290-1329](../../src/core/interpreter/unwind.js#L1290); under the interpreter,
`invokeContinuationFrom`, §3). The interpreter has no part in an extent but that.

Before P1.4 a program compiled ahead of time used that list and the interpreter kept winds as frames on
its stack, so the tier declined every procedure naming `dynamic-wind`, `parameterize`, `guard`,
`with-exception-handler`, `raise` or `raise-continuable` (design.md §21). The six declines are gone:
`(scheme core)`, the expander, the reader, the library system and the compiler compile with none, and
`symbolic-rewriter` ran 4.03x faster under the tier, `event-loop` 3.17x (CHANGES.md, *P1.4*).

**What is left of the frames.** `DynamicWindInit` pushes a `DynamicWindSetupFrame` and calls the
before-thunk; the setup frame pushes a `WindFrame` and calls the body; returning through the `WindFrame`
pushes a `RestoreValueFrame` and calls the after-thunk
([ast_nodes.js:779-808](../../src/core/interpreter/ast_nodes.js#L779);
[frames.js:1107-1189](../../src/core/interpreter/frames.js#L1107)). Only the JavaScript primitive
`dynamic-wind` makes these ([control.js:96-103](../../src/core/primitives/control.js#L96)), and a
program does not reach it: run under `--no-compile` with no imports and with `(scheme base)`,
`(dynamic-wind 1 2 3)` raises `winds.scm`'s message, "dynamic-wind: expected procedure", not the
primitive's type error (checked 2026-12-08). The interpreter still honours `WindFrame`s wherever it
finds them, in a continuation's jump and in a raise (§6), and the comment over the winds says the
primitive "keeps an extent as a frame on its stack instead"
([unwind.js:1272-1276](../../src/core/interpreter/unwind.js#L1272)).

R218 records a design that read the older arrangement from two stale comments in `unwind.js`: P6.2's
plan took winds and handlers under the interpreter to be frames, so that an escape would leave its
extents by dropping a run's frames. They are Scheme over the lists in every configuration, and an escape
goes back to its region's winds itself (`leave-extents`, `handlers.scm`).

## 6. Exceptions

**Since P1.4, handlers are a list too.** The handlers in force are a Scheme list of
`(handler . winds)`, innermost first, each with the winds in force where it was installed
(`handlerList`, [unwind.js:1332-1348](../../src/core/interpreter/unwind.js#L1332)), and
`with-exception-handler`, `raise` and `raise-continuable` are Scheme over it, in `(scheme core)`
([handlers.scm](../../src/core/scheme/handlers.scm)). A handler is in force for an extent
`dynamic-wind` makes, so leaving the extent by any means puts the handlers outside it back. `raise`
leaves the extents between it and its handler, running their after-thunks (`leave-extents`), calls the
handler, and if the handler returns raises "non-continuable exception: handler returned";
`raise-continuable` calls the handler where it is, with the handlers outside it in force (R7RS 6.11).
`handlers.scm` installs its `raise` as the runtime's `errorRaiser`
([unwind.js:1366-1372](../../src/core/interpreter/unwind.js#L1366)).

**How the interpreter reaches it.** The primitives `raise`, `raise-continuable` and `error`
([raise.js:20-40](../../src/core/primitives/raise.js#L20)) still *return* a pending raise — a
`TailCall` whose function is a `RaiseNode` — for the interpreter to run (`pendingRaise`,
[ast_nodes.js:1056-1058](../../src/core/interpreter/ast_nodes.js#L1056)); a program's `raise` and
`raise-continuable` are `handlers.scm`'s, but its `error` is the primitive. A non-continuable `RaiseNode` hands its value to the Scheme `raise` whenever a handler has been
installed in `handlerList` above what the run started with (`hasHandlerAbove`,
[unwind.js:1357-1364](../../src/core/interpreter/unwind.js#L1357);
[ast_nodes.js:916-919](../../src/core/interpreter/ast_nodes.js#L916)). A JavaScript exception thrown
inside a run goes the same way, wrapped as a `SchemeError`
([interpreter.js:596-599](../../src/core/interpreter/interpreter.js#L596)), so `dynamic-wind`
after-thunks still run.

**What is left of the frames.** Otherwise the older mechanism, which the JavaScript primitive
`with-exception-handler` ([exception.js:30-36](../../src/core/primitives/exception.js#L30)) still
feeds and a program does not reach (§5): `WithExceptionHandlerInit` pushes an `ExceptionHandlerFrame`
([ast_nodes.js:867-889](../../src/core/interpreter/ast_nodes.js#L867)); `RaiseNode`
([ast_nodes.js:895-977](../../src/core/interpreter/ast_nodes.js#L895)) finds the handler in force on the
stack (`handlerInForce`, [ast_nodes.js:1003-1015](../../src/core/interpreter/ast_nodes.js#L1003)) and,
for `raise-continuable`, pushes a `HandlerCallFrame` and calls the handler where the raise is; for
`raise`, runs the after-thunks of the `WindFrame`s between, truncates the stack to the handler, and
`InvokeExceptionHandler` pushes a `NonContinuableFrame` and calls the handler
([ast_nodes.js:1138-1173](../../src/core/interpreter/ast_nodes.js#L1138)). A JavaScript exception with
no handler in `handlerList` but one on the stack is routed through such a `RaiseNode`
([interpreter.js:602-612](../../src/core/interpreter/interpreter.js#L602)). The debugger can pause on a
raise before handling (`shouldBreakOnException`). `guard` is a macro over `call/cc` and
`with-exception-handler` ([compiler_design.md:431-432](../compiler_design.md#L431)).

How compiled code raises — by throwing the pending raise to the nearest run, which performs it with the
same `RaiseNode` (`takeCompiledRaise`, [interpreter.js:590-594](../../src/core/interpreter/interpreter.js#L590))
— is in design.md §11.

## 7. Interpreted and compiled frames in one continuation

The interpreter knows about compiled code only through [`unwind.js`](../../src/core/interpreter/unwind.js),
and `unwind.js` knows nothing about the compiler: it asks the interpreter for its vocabulary through
hooks (`CAPTURE_HOOKS`, [frames.js:1470-1495](../../src/core/interpreter/frames.js#L1470);
`completeCapture`, [unwind.js:540](../../src/core/interpreter/unwind.js#L540)). The hand-off in each
direction:

**Interpreter → compiled code.** In `applyValues`, a callee marked `$compiled` is called through its raw
entry, with a compiled segment opened (stack room reset, frames allowed to move to the heap) and the
current stack pushed as JavaScript context
([frames.js:806-866](../../src/core/interpreter/frames.js#L806)). What comes back is a value, a
`TailCall` (made as the run's next step), or `UNWIND`, which `finishUnwind` takes up: the compiled
frames that saved themselves are spliced in as `CompiledFrame`s where the call sat, or, for a capture
made by compiled code with nothing else in the way, finished in a driver of the runtime's own (design.md
§6). Before applying, `continueApplication` checks a waiting closure's countdown and asks the tier to
compile it ([frames.js:669-677](../../src/core/interpreter/frames.js#L669)).

**Compiled code → interpreter.** Compiled code calls an interpreted closure through the closure's raw
entry, which starts a nested run with a sentinel marked `compiledBoundary` when the compiled caller can
pass an unwind on ([values.js:257-269](../../src/core/interpreter/values.js#L257);
[interpreter.js:676-692](../../src/core/interpreter/interpreter.js#L676)). If something in that run
captures, the run passes the unwind on rather than finishing it (`unwindsOut`), so the capture travels
outward through any number of alternations (task 30). A control primitive's pending expression that
compiled code meets — `(map with-exception-handler …)`, a compiled procedure applying `call/cc` — is
evaluated the same way, in a run nested in the run in progress (`runPendingExpression`,
[values.js:869-875](../../src/core/interpreter/values.js#L869); task 153, R179).

**Resuming a compiled frame.** A `CompiledFrame` on `FSTACK` holds a procedure's resumable form, the
block to resume at, and the saved locals; its step calls the resumable form with the value in `ANS`
([frames.js:1285-1370](../../src/core/interpreter/frames.js#L1285)). Frames moved to the heap because the
JavaScript stack got deep sit as one linked `MovedFrames`, whose step hands its innermost frame back to
the interpreter to run ([frames.js:1371-1428](../../src/core/interpreter/frames.js#L1371)).

**JavaScript → a compiled procedure.** `Interpreter.callCompiledEntry` calls the code directly and
starts a run only for what the code leaves unfinished, through `CompiledEntryRemainder`, "with the
stack the run started with … as it would have been at that point had the run made the call"
([interpreter.js:694-785](../../src/core/interpreter/interpreter.js#L694);
[frames.js:1081-1106](../../src/core/interpreter/frames.js#L1081)). Since R203 `callSchemeProcedure`
enters a compiled procedure given as many arguments as it has parameters the same way, where it had
started a run every call, about 400 ns more (§11).

**Identity.** A closure the tier compiles keeps its identity: it "runs compiled in place", unmarked as a
closure and answering with the compiled procedure's raw entry, and can be switched back by the debugger
or the re-entry policy (`runCompiled`, `runInterpreted`,
[values.js:341-376](../../src/core/interpreter/values.js#L341); task 83). Since P6.4 it also takes the
compiled procedure's entry on raw doubles, if it has one (design.md §32).

**Debugging across the boundary.** The debugger pauses only between interpreter steps. A pause wanted
inside a synchronous nested run that compiled code called cannot wait there, so the run moves the
compiled frames beneath it to the heap and the step is taken again, and paused at, by the run that
finishes the move (`beginStepAgain`, [unwind.js:453-469](../../src/core/interpreter/unwind.js#L453);
[interpreter.js:805-827](../../src/core/interpreter/interpreter.js#L805)).

## 8. The expander, in Scheme

**Where it is.** `(scheme-js expander)` ([expander.sld](../../src/core/scheme/expander.sld)), whose
procedures are in `expander.scm` (1,602 lines), `syntax_rules.scm` (605) and `explicit_renaming.scm`
(79). It replaced the JavaScript analyzer in four increments; the JavaScript analyzer,
`syntax_rules.js` and `marshal.js` were deleted "once the two agreed on 2,021,312 forms" (task 45). It
is written with `(scheme core)` and `(scheme control)` alone, so it can be loaded beside the library
system before any other library ([expander.sld:50-52](../../src/core/scheme/expander.sld#L50)).
JavaScript reaches it through doors that only call it: `analyze` expands to a core form and assembles
nodes ([expand.js](../../src/core/interpreter/expand.js); [assembler.js](../../src/core/interpreter/assembler.js)).
It keeps no state between forms; what a form's meaning depends on — scopes made so far, the library
being expanded, keywords bound, the process's macros — is in context tables reached through primitives
(`expander_support.js`) ([expander.sld:43-48](../../src/core/scheme/expander.sld#L43)).

**Core forms** ([expander.sld:11-39](../../src/core/scheme/expander.sld#L11)) are tagged lists:
`(lit datum)`, `(var name)`, `(library-var name env)`, `(scoped-var name scopes)`, `(if …)`,
`(seq forms)`, `(lambda params rest name body original-params original-rest)`,
`(letrec names inits body original-names)` with every init a lambda, `(set name value)`,
`(library-set name env value)`, `(define name value)`, `(app operator operands)`, `(import …)`,
`(define-library …)`, `(define-syntax name definition)`, and `(node executable)`. A form with a span
carries it as its first pair's `source` property. Both tiers consume these: the assembler makes nodes
that keep their core form — since P7.2 laying out each `lambda`'s and `letrec`'s frame of slots as it
goes (§2) — and the compiler lowers the core form (design.md §18), so "compiled and interpreted code
agree on the meaning of a program by construction".

**Hygiene.** Two mechanisms work together, as the code has them:

- **Renaming at binding.** "Locals are renamed as they are bound, each to a name no other local has --
  the name written and a number, `x_$12` -- so that what reaches the evaluator and the compiler binds
  every name once" ([expander.scm:8-11](../../src/core/scheme/expander.scm#L8); `rename`,
  [expander.scm:77](../../src/core/scheme/expander.scm#L77)). Syntactic environments are records of
  frames mapping identifiers to renamed names, with the macros of the innermost body or `let-syntax`
  ([expander.scm:84-108](../../src/core/scheme/expander.scm#L84)).
- **Identifiers marked with sets of scopes.** A macro-introduced identifier is a `SyntaxObject`, a name
  and a `Set` of integer scopes, interned so that equal identifiers are one object
  ([syntax_object.js:64-87](../../src/core/interpreter/syntax_object.js#L64),
  [158-260](../../src/core/interpreter/syntax_object.js#L158)). Each expansion makes a fresh scope and
  everything the template introduces is marked with it ("Hygiene is by marks, as Dybvig's",
  [syntax_rules.scm:20-31](../../src/core/scheme/syntax_rules.scm#L20)); marking flips the scope, adding
  it if absent and removing it if present, and an identifier whose scopes all cancel becomes a plain
  symbol again ([syntax_object.js:202-221](../../src/core/interpreter/syntax_object.js#L202)). Local
  lookup compares identifiers by `bound-identifier=?` — same name, same scopes
  (`env-lookup`, [expander.scm:194-222](../../src/core/scheme/expander.scm#L194)). Bindings found by
  name and scopes as a form runs use a registry that picks the binding whose scope set is the largest
  subset of the identifier's (`ScopeBindingRegistry.resolve`,
  [syntax_object.js:260-313](../../src/core/interpreter/syntax_object.js#L260)) — Flatt's "sets of
  scopes" resolution rule.

[hygiene.md](../hygiene.md) cites Flatt, "Binding as Sets of Scopes" (POPL 2016, `flatt2016binding`),
for the scope-set model and maximal-subset resolution; Dybvig, Hieb and Bruggeman (1993,
`dybvig1993syntactic`) for marks; Kohlbecker et al. (1986, `kohlbecker1986hygienic`) for hygiene itself;
and Clinger (1991, `clinger1991hygienic`) for explicit renaming.

**Expanding at scale (P4.5, 2026-12-05).** Measured first, the expander's environment was a constant
factor and `syntax-rules` the larger part of what expanding cost (R211). Two changes, together 1.33x on
expanding the canonical programs' forms (111.4 and 109.6 ms against 83.5 and 82.8, best of five):

- **A procedure's locals share one frame.** `env-extend` adds a binding to a *copy* of the frame it is
  given, the latest first, so a procedure's parameters and the locals of its `let`s, `letrec`s and body
  share the frame `env-child` made for it, and a lookup passes one frame for each procedure around it
  rather than one for each local; the frame is copied, never changed, so whoever held it still sees
  what it did (1.10x; [expander.scm:151-171](../../src/core/scheme/expander.scm#L151)). `env-lookup`
  looks a symbol up by `eq?` and passes a syntax object over the symbols bound, which it could never be
  `bound-identifier=?` to (1.07x on a `let*` of 512, 1.04x on the canonical programs). A hash for a
  frame above 12 bindings was not built (R211).
- **`syntax-rules` clauses are compiled at their first use.** "A clause is compiled the first time a
  use tries it: its pattern into a matcher, its template into a transcriber, each a tree of closures
  that does only what the use decides" ([syntax_rules.scm:7-18](../../src/core/scheme/syntax_rules.scm#L7);
  `compile-clause`, [syntax_rules.scm:238](../../src/core/scheme/syntax_rules.scm#L238)). What the macro
  alone decides — which items an ellipsis follows, which identifiers are literals or pattern variables
  and at what depth, what a template's identifier names where the macro was defined — is worked out
  once. Lazily, since most macros a library defines are never used by a given program; start-up is
  unchanged.

**Deep data (task 173, 2026-12-01).** The expander's walks over a body's forms and a quasiquoted list
(`expand-each`, [expander.scm:549](../../src/core/scheme/expander.scm#L549); `quasi`,
[1182](../../src/core/scheme/expander.scm#L1182); `list-items`, [1352](../../src/core/scheme/expander.scm#L1352))
became loops that gather results reversed and reverse them once. This found a bug: `quasi` built a
quasiquoted list as `cons` within `cons`, and the passes after expansion walked that nesting as deep, so
a list of about three thousand elements overflowed the JavaScript stack; one of more than 32 elements
is now built by flat calls of `list` and `append`.

**Library macros.** Each library has a scope of its own; a macro defined while the library loads also
marks what its templates introduce with the library's scope (`mark-introduced`,
[syntax_rules.scm:516](../../src/core/scheme/syntax_rules.scm#L516)), unless the identifier already
carries one. A free identifier carrying a library's scope is that library's binding wherever the macro
is used: outside the library it becomes `library-var` (or `library-set`), so a program that redefines
`eqv?` does not change what `case` does, as R7RS 4.3 requires (`library-binding-env`,
[expander.scm:444](../../src/core/scheme/expander.scm#L444); [hygiene.md:123-164](../hygiene.md#L123);
task 45, R69). Keywords are bound per library and program as they are imported, so renamed imports of
macros resolve to the right transformer (`operator-keyword`,
[expander.scm:338](../../src/core/scheme/expander.scm#L338)).

**Procedural macros.** `er-macro-transformer` implements Clinger's explicit renaming: `rename` marks an
identifier as a template's would be, and `compare` is `free-identifier=?` at the use site
([explicit_renaming.scm:1-16](../../src/core/scheme/explicit_renaming.scm#L1)). `define-macro` is
explicit renaming that renames nothing, for code from other Lisps. A procedural macro's procedure is
evaluated in the environment of the library or program that defines it, with no phase of its own, "as in
Chibi, Gauche and Guile: a library shares its procedures with its macros, and nothing is loaded twice"
(`defining-environment`, [expander.scm:273-284](../../src/core/scheme/expander.scm#L273)); rejected
were a fresh `(scheme base)` for every transformer and R6RS's `(import (for lib expand))`
([compiler_plan.md, *Decided*](../compiler_plan.md)).

**`letrec` as a core form.** When every init is a lambda, `letrec` is a `letrec` core form — "the `fix`
of Waddell, Sarkar and Dybvig, 'Fixing Letrec'" (HOSC 18(3–4), 2005, `waddell2005fixing`); otherwise
it is expanded by assignment ([expander.scm:993-1005](../../src/core/scheme/expander.scm#L993)). This
reversed an earlier expansion of `letrec` and `let` as library macros, which made every named-`let`
loop uncompilable and had led to a false conclusion that the compiler was "a control-flow optimizer"
(R39). R39 names the list-based `letrec` (credited to Petrofsky; it is Kiselyov's `letrec^^`,
[bibliography.md](bibliography.md), correction 4) as a portability technique "exactly what you do not
want inside the implementation of one", and states the rule left behind: "a macro may expand into core
forms, but it must not encode binding structure in runtime data". The compiler partitions such a group
into strongly connected components (P4.1, after Ghuloum and Dybvig, `ghuloum2009fixing`; design.md §27).

**Closed units.** Assigning an imported binding in a library, a program that begins with import
declarations, or an `environment` is a syntax error when the `set!` is expanded; an expression typed in a
paused frame may assign one and makes code compiled assuming it fall back (`expand-set`,
[expander.scm:1063-1119](../../src/core/scheme/expander.scm#L1063); design.md §17).

## 9. Source locations

The reader, `(scheme-js reader)` in Scheme ([reader.scm:1-25](../../src/core/scheme/reader.scm#L1);
task 63), gives each list and vector it reads from text a span `{filename, line, column, endLine,
endColumn}` as its `source` property, and a quote form the span of its quote mark; a variable or a
number alone has no span, and nothing `read` takes from a port carries one. Every `Cons` carries a
`source` field, `null` for pairs a program makes ([cons.js:13-21](../../src/core/interpreter/cons.js#L13));
removing the field was measured — `earley` 4–7% faster, `sboyer` 3–4% slower, nine other list programs
level — and not done (task 53). The expander gives each core form its span, and gives a macro's
expansion its use's span when it has none of its own (`with-use-span`,
[expander.scm:487](../../src/core/scheme/expander.scm#L487)); a `syntax-rules` expansion substitutes what
a pattern variable matched as the user wrote it, keeping its spans
([syntax_rules.scm:24-26](../../src/core/scheme/syntax_rules.scm#L24)); the assembler copies spans to
nodes, which the debugger's breakpoints and the compiler's source maps both read (design.md §19). Inline
page scripts, which a debugger cannot fetch, are kept by name (`source_texts.js`) and carried in a map's
`sourcesContent` ([compiler_design.md:176-179](../compiler_design.md#L176)).

**Reading a buffered port (P2.3, 2026-12-04).** A reader of a port whose text is all in memory — a
`StringInputPort` or a `FileInputPort` — scans the port's own string directly, a run of whitespace, a
comment or an atom at a time, and gives the port its new position when the datum is read; an unbuffered
port, standard input, is read a character at a time as before (`make-port-reader`,
[reader.scm:124-135](../../src/core/scheme/reader.scm#L124); `read-from-port`,
[reader.scm:952-967](../../src/core/scheme/reader.scm#L952)). In the paired runs against the code
before, `read1` ran 2.232x faster and `parsing` 1.33x (CHANGES.md, *P2.3*).

## 10. Numbers and the other value representations

**The numeric tower, as held since task 43**
([number_representation.js:1-25](../../src/core/interpreter/number_representation.js#L1)):

| kind | representation |
|---|---|
| exact integer, \|n\| ≤ 2^53 − 1 | a JavaScript `number` (never a `BigInt` in this range, so each exact integer has one representation and `===`, `Map` and hash tables see equal integers as one) |
| exact integer beyond | a `BigInt` |
| exact non-integer rational | a `Rational`; since P2.2 one whose reduced numerator and denominator are below 2^26 in magnitude holds them as JavaScript numbers (`_n`, `_d`), its `BigInt`s made only when asked for ([rational.js:33](../../src/core/primitives/rational.js#L33)) |
| inexact real, not integral (fractions, infinities, NaN) | a JavaScript `number` |
| inexact real, integral (3.0, -0.0, 1e300) | a `Flonum` box holding the double ([number_representation.js:35](../../src/core/interpreter/number_representation.js#L35)) |
| non-real complex | a `Complex` |

"So an integral number is exact, which is what JavaScript hands Scheme too"
([compiler_design.md:1337-1344](../compiler_design.md#L1337)). The `Flonum`s for -1024 to 1024 (not -0.0)
are made once and shared, so the commonest integral inexacts cost no allocation; R7RS leaves `eq?` on
numbers unspecified ([number_representation.js:57-85](../../src/core/interpreter/number_representation.js#L57)).
The tower's own code still computes in the older representation — exact integers as `BigInt`, inexact
reals as numbers — converting at entry and exit (`toTower`, `fromTower`,
[number_representation.js:103-128](../../src/core/interpreter/number_representation.js#L103)); a
primitive takes plain numbers directly and converts only otherwise.

**The decision and its alternatives.** In January 2026 a design discussion recommended keeping `BigInt`
for every exact integer, on the ground that JavaScript cannot tell exact 5 from inexact 5.0 without
wrappers whose allocation "negat[es] performance benefits"
([numeric_tower_discussion.md:8-31](../numeric_tower_discussion.md#L8)). Task 43 (decided 2026-10-05,
kept 2026-10-06) chose instead to box only the *integral* inexacts, "over boxing every inexact, which
would make every float operation allocate, and over keeping `BigInt`, which leaves fixnum loops at
`BigInt`'s floor, 12x a loop on numbers" (*Decided*, compiler_plan.md). Measured against the code
before it, compiled: fixnum 0.59x, vector 0.61x, flonum 0.79x, call 0.81x, list 0.82x of the earlier
time, bignum 1.22x; but `fibfp` 1.81x and `fft` 1.18x, whose integral inexacts cross calls and sit in
vectors as boxes; a CLI start 10–13 ms slower (task 43). R120 and R121 are what the representation
taught the compiler (design.md §14, §15). The compiler later held inexact reals as raw doubles inside a
procedure that only computes, a boxed one unboxed at its entry (P6.4, design.md §32).

**Numeric primitives since (P2.1, P2.2, tasks 164 and 166).** `min` and `max` became JavaScript
primitives over numbers (`extremaPrimitive`, [math.js:2283](../../src/core/primitives/math.js#L2283)),
replacing a Scheme definition that applied itself to rest lists: `(min a b) + (max a b)` 372.1 → 7.6 ns
compiled, 2.1x interpreted. Small rationals as above: rational `+` and `<` 207.3 → 49.2 ns. `odd?`,
`even?`, `zero?`, `positive?` and `negative?` became primitives too, answering a number with
JavaScript's own operations, a `Flonum` box included (tasks 164, 166). Each is a primitive that checks
its arguments and works on a whole number, the case *Scheme first* (CLAUDE.md) gives to JavaScript.

**Other values** ([Interoperability.md:9-28](../Interoperability.md#L9)): booleans are JavaScript
booleans, `'()` is `null`, vectors are JavaScript arrays, bytevectors `Uint8Array`, pairs `Cons`
objects, symbols interned `Symbol` objects.

- **Characters.** A character is a `Char`, one object per code point, so that `eq?` on characters is
  `eqv?` ([char_class.js:8-39](../../src/core/primitives/char_class.js#L8)), which the compiler
  exploits for `===` (design.md §15). Since P2.3 the 128 ASCII characters are made when the module loads
  and `makeChar` returns a character already made without constructing one to discard
  ([char_class.js:68-84](../../src/core/primitives/char_class.js#L68)).
- **Strings.** Literals, `symbol->string`'s results and strings from JavaScript are immutable JavaScript
  strings; every string a procedure newly allocates is a `SchemeString`, which holds a JavaScript string
  until first changed ([string_class.js:1-28](../../src/core/primitives/string_class.js#L1); task 49).
  R89 records why the earlier plan, a JavaScript string until changed, could not be built: a JavaScript
  string has no identity, so "one that may be changed must be an object from the moment it is made".
  Since P2.3 a changed string holds its UTF-16 code units in a `Uint16Array` (`codes`), falling back to
  an array of one-unit strings only when a character beyond the Basic Multilingual Plane changes its
  length ([string_class.js:62-93](../../src/core/primitives/string_class.js#L62)); and a range of a
  changed string is joined alone when it is under half the string, so a program that writes each token
  into a long buffer and takes it out with `substring` pays for the token, not the buffer (`slice`,
  [string_class.js:108-135](../../src/core/primitives/string_class.js#L108); `parsing`). With P2.3's
  other changes the string class ran 1.300x faster in the paired runs, `sjscompiler` 1.261x, and `hash-text`, with SRFI 152's searches and splits
  on JavaScript's own string operations, 6.10x (CHANGES.md, *P2.3*).
- **Promises (P1.3, 2026-12-03).** `(scheme lazy)` holds a promise as one record over a mutable pair,
  and `force` relinks a chain of `delay-force`s iteratively, SRFI 45's algorithm (van Tonder,
  `srfi45`; [lazy.scm:1-8](../../src/core/scheme/lazy.scm#L1), [36-49](../../src/core/scheme/lazy.scm#L36)).
  Forcing a cached promise 19.3 → 15.0 ns, a fresh one 54.6 → 53.6 ns, a 20-step chain 1,352.5 →
  1,396.5 ns, slower; `lazy-streams` under the tier used 48,209 KB of heap against 56,055. The bounded
  space it was for is not what a program gets: `lazy-streams` over 50,000 elements does not run in a
  64 MB heap, nor over 200,000 in 128 MB, and the cause has not been found (task 183, open,
  [compiler_plan.md](../compiler_plan.md)).

## 11. JavaScript interop

**A Scheme procedure is a JavaScript function** ([values.js:1-11](../../src/core/interpreter/values.js#L1)).
`createClosure` ([values.js:187-301](../../src/core/interpreter/values.js#L187)) makes an interpreted
closure a function, named by a computed property key rather than `Object.defineProperty`, which had left
every closure's properties in V8's dictionary mode (R110). It has three entries:

- its **plain call**, for JavaScript: arguments fitted to the parameters as a JavaScript function would
  take them (extra ones dropped, missing ones `undefined`) and converted with `jsToScheme`, run with a
  sentinel, the result converted out ([values.js:118-176](../../src/core/interpreter/values.js#L118)).
  Since P3.2 (2026-12-05) a procedure of up to three parameters and no rest parameter, interpreted or
  compiled, is a JavaScript function of that many parameters, so JavaScript's own binding does the
  fitting, no array of what was passed is made, and `length` reads 0–3; any other takes an array and
  fits it, its `length` 0. A call from JavaScript, compiled, 1.47–1.84x faster; interpreted, level
  (CHANGES.md, *P3.2*; R194; [Interoperability.md:130-152](../Interoperability.md#L130));
- `SCHEME_RAW_CALL`, for callers that hold Scheme values — the compiler tier — converting nothing and
  marking the run's sentinel as a boundary an unwind can cross ([values.js:44-59](../../src/core/interpreter/values.js#L44),
  [257-269](../../src/core/interpreter/values.js#L257));
- `SCHEME_RAW_METHOD_CALL`, the same but binding `this`, for method calls, `define-class` constructors
  and `super` calls ([values.js:61-75](../../src/core/interpreter/values.js#L61),
  [271-277](../../src/core/interpreter/values.js#L271)).

A compiled procedure presents the same plain call (`createCompiledProcedure`,
[values.js:440-470](../../src/core/interpreter/values.js#L440); design.md §4), so "every Scheme
procedure is called the same way from JavaScript, whatever its tier" (*Decided*, 2026-09-30, task 72).
Since task 142 a procedure compiled code made nested in another is its fast form alone, marked by its
lambda's descriptor (`CompiledLambda`, [values.js:533](../../src/core/interpreter/values.js#L533)), and
the function that faces JavaScript is made the first time it crosses and kept on it (`facingFunction`,
[values.js:571-599](../../src/core/interpreter/values.js#L571)).

**The public calls** ([Interoperability.md:180-257](../Interoperability.md#L180)): the plain call is
exactly `schemeToJsDeep(callSchemeProcedure(f, args.map(jsToScheme)))`. `callSchemeProcedure`
([values.js:878-930](../../src/core/interpreter/values.js#L878)) calls with Scheme values and returns a
Scheme value, running a closure or compiled procedure on the interpreter its environment belongs to, so
tail calls, deep recursion and continuations behave as in Scheme; a compiled procedure given as many
arguments as it has parameters is entered directly, a run started only if its code needs one (R203:
it had started a run every call, about 400 ns more). The evaluator's hooks into the compiler and
`lowering.js` use the same call, by decision: "the compiler's JavaScript calls Scheme through no
internal procedure, and whatever it uses an ordinary developer can use too" (*Decided*, 2026-10-01).
Going the other way, Scheme calling a JavaScript function converts arguments throughout with
`schemeToJsDeep` and the result one level with `jsToScheme`, in both tiers (`callForeign`,
[values.js:948-981](../../src/core/interpreter/values.js#L948)); so an integral number returned from
JavaScript is exact (task 47). What crosses is converted "as the call says, never by a setting": a
`js-auto-convert` parameter was removed rather than connected (task 81).

**Conversions at the boundary**: an exact integer beyond ±2^53 cannot be passed to JavaScript (it
throws), a `Flonum` passes as its double, a `SchemeString` as the JavaScript string it holds, a vector
as a new array of converted elements; lists pass as `Cons` pairs
([js_interop.js:26-255](../../src/core/interpreter/js_interop.js#L26);
[Interoperability.md:30-87](../Interoperability.md#L30)).

- **A value through unchanged (task 59).** `(js-opaque x)` wraps a Scheme value in a `JsOpaque`, which
  JavaScript can only hold and pass back; wherever a value enters Scheme the wrapper comes off, so the
  same string, the same exact integer past 2^53, comes back
  ([js_interop.js:213-252](../../src/core/interpreter/js_interop.js#L213);
  [Interoperability.md:88-106](../Interoperability.md#L88)).
- **Integers stored in properties.** A JavaScript number carries no exactness, so every Scheme-side
  store of an integral inexact into an object's property — a record's field, `js-set!`, `define-class`
  construction — notes it in a `WeakMap`, and every Scheme-side read consults the note
  (`noteSchemeStore`, `storedToScheme`, [js_interop.js:288-374](../../src/core/interpreter/js_interop.js#L288)).
  Since P1.2 (2026-12-03) a flag, `anyFlonumStored`, skips the `WeakMap` until Scheme has stored at least
  one such number ([js_interop.js:310-311](../../src/core/interpreter/js_interop.js#L310)): an integer
  record field read 18.3 → 6.9 ns, written 15.0 → 5.0 ns. Since task 157 `storedToScheme` decides an
  integer first, since compiled code calls it only for a field holding a number: an integer field's
  accessor 8.7 → 8.1 ns.

**`this`**: a method call's receiver is the `THIS` register. Since P7.2 the callee's frame holds it as
its `self` field ([frames.js:547](../../src/core/interpreter/frames.js#L547);
[environment.js:316-333](../../src/core/interpreter/environment.js#L316)), and a reference to `this` is
a `VariableNode` looked up from the innermost frame, since whichever call is a method call binds it
([assembler.js:164](../../src/core/interpreter/assembler.js#L164)); the path for a closure with no
shape binds it as a variable of a frame of its own ([frames.js:743](../../src/core/interpreter/frames.js#L743)).
Compiled code reads the same receiver from a cell (design.md §10).

**Globals**: a name bound nowhere in Scheme is looked up on `globalThis`
([environment.js:124-127](../../src/core/interpreter/environment.js#L124)), and `set!` of such a name
assigns it ([environment.js:185-193](../../src/core/interpreter/environment.js#L185)); the reader turns
`obj.prop` into `(js-ref obj "prop")` where dot notation is on ([reader.scm:5-9](../../src/core/scheme/reader.scm#L5)).

## 12. The library system, and its seed

The library system is Scheme, `(scheme-js library-system)` (1,442 lines; task 64): it parses
`define-library` and import sets, decides `cond-expand`, keeps registries of loaded libraries, loads and
imports libraries and builds their export tables, and keeps records of which closures were compiled
over which ([library_system.scm:1-24](../../src/core/scheme/library_system.scm#L1)). The host gives it a
file resolver, environments, the reader and the expander's tables; JavaScript keeps an API that only
calls it and converts ([library_registry.js:1-13](../../src/core/interpreter/library_registry.js#L1)).

**The seed.** The library system is a library written with `(scheme core)` and `(scheme control)`, and
it reads every other library with the reader and expands it with the expander, which are libraries too.
A seed loader in JavaScript, the bootstrap chosen on 2026-10-03 (task 64), loads six —
`(scheme-js special-forms)`, `(scheme core)`, `(scheme control)`, `(scheme-js reader)`,
`(scheme-js expander)`, `(scheme-js library-system)` — handling only `import` of already-loaded or
built-in libraries, `include`, `begin` and `export`
([library_seed.js:1-15](../../src/core/interpreter/library_seed.js#L1),
[79-80](../../src/core/interpreter/library_seed.js#L79)). Each is restored from its
prebuilt table — procedures bound from compiled code, other forms run as their core forms, a macro bound
pending until first use — without reading or expanding text; interpreted, the library system's loops
had taken a CLI start from 159 ms to 246 ms. A library whose table is stale is read from source, by the
seed's reader and expander once loaded and before them by a *pinned* seed of the reader's and
expander's libraries as core forms, which needs neither ([library_seed.js:17-33](../../src/core/interpreter/library_seed.js#L17)).
The seed runs on an interpreter of its own, which no program's debugger steps, so "a program that
defined a procedure the library system uses … must not change how its libraries load"
([library_seed.js:35-40](../../src/core/interpreter/library_seed.js#L35)). The alternatives the user
rejected for this bootstrap were a compiled seed image installed without running source, and a library
system written in the Scheme subset available before `(scheme core)` loads, "without `cond`, `case` or
records, rejected as not idiomatic" (*Decided*, 2026-10-03).

Since task 156 (2026-11-28) the seed makes the environments of `(scheme-js special-forms)`,
`(scheme core)` and `(scheme control)` as the library system makes any library's — closed, holding only
what each imports and defines, each import noted (`%environment-import!`,
[library_seed.js:366-380](../../src/core/interpreter/library_seed.js#L366)) — so the tier again takes
`case`'s `eqv?` for the primitive: `case` on symbols or characters compiled 1.28–3.07x faster.

**What a program sees** (task 85): a library, an `environment`, and a program that begins with import
declarations see what they import and nothing else; a program with none, and the REPLs, see everything.
The special forms are keywords a strict scope has only if it imports them
([hygiene.md:182-191](../hygiene.md#L182)). The same distinction is the compiler's closed/open rule
(design.md §17).

**Private registries, shared libraries.** A tool that runs Scheme on a program's behalf — the compiler,
the build — loads its libraries into a registry of its own (`withPrivateLibraries`), so a program's
redefinitions cannot change it and a build compiling `(scheme base)` sees it load
([compiler_design.md:1609-1614](../compiler_design.md#L1609)). Until task 137 a shipped library was, as a
result, made three times in one process — in the seed's, the compiler's and the program's registries —
from one table. Since task 137 each shipped library a registry restores from its table is
made once for the process, in the seed's environment, on the seed's interpreter, and shared by the
program's registry and the compiler's (`make-process-libraries`,
[library_system.scm:995](../../src/core/scheme/library_system.scm#L995);
[library_seed.js:42-48](../../src/core/interpreter/library_seed.js#L42)); a library loaded from source,
the compiler's own, and one choosing a primitive that answers for its interpreter stay a registry's
(R177). The list class moved from 1.10 to 1.04 of built ahead of time compiled up front, and from 1.17
to 1.11 under the tier. Sharing made a shared procedure run on the seed's interpreter, which took a
continuation the program captured as its own; such a call now runs on the program's interpreter
(R178; §4).

**Debugging the system's own Scheme (task 62).** With `--debug-system` in the CLI, or
`scheme-debug-system` in a page's URL, each shipped library loads from its source, its table installed
over the closures it made, and the compiler's registry is opened to the program's debugger, its
interpreter joining the program's run (§4): a breakpoint in `list.scm` fires, and a step enters `map`.
Found on the way: the tier had compiled nothing while a program was debugged, a rule that had outlived
its reason (R181).

## 13. Smaller changes since, by task

- **Control primitives as values (task 153).** `call/cc`, `dynamic-wind`, `call-with-values`,
  `with-exception-handler` and `eval` as primitives answer with an expression for the interpreter, which
  compiled code given one as a value could not run. It is now evaluated in a run nested in the run in
  progress, wherever compiled code, a driver or a primitive settling a tail call meets one (§7; R179).
- **`reverse` a JavaScript primitive (task 176).** One walk that conses as it goes and checks for a cycle
  with a second pointer at half speed ([list.js:146](../../src/core/primitives/list.js#L146)); the user
  decided that *Scheme first* admits it, as a primitive working on a whole list. `map` and its kin
  became loops that gather results reversed and reverse them once (task 173), because `map` may not
  change a list it has already returned when a continuation captured in its procedure is called again
  (R7RS 6.10). Filling in the last pair's tail instead (task 185) was built, measured and not kept
  (R223; design.md §36).
- **Errors of arity, the same in both tiers.** An interpreted closure called by Scheme with the wrong
  number of arguments signals the error compiled code signals; JavaScript's calls arrive fitted
  ([frames.js:697-705](../../src/core/interpreter/frames.js#L697)). `apply` and `call-with-values` of
  what is not a procedure likewise (tasks 177, 178).

---

## Doc/code discrepancies

1. **Hygiene: "pure marks", no renaming.** [hygiene.md:7](../hygiene.md#L7) says the implementation
   "keeps all original identifier names but attaches scope marks", "unlike traditional rename-based
   systems that use gensyms"; the expander renames every local to a unique `name_$n` as it is bound
   ([expander.scm:8-11](../../src/core/scheme/expander.scm#L8), [77](../../src/core/scheme/expander.scm#L77))
   and uses scopes to decide *which* binding an identifier names. The same document's pseudocode shows
   JavaScript functions `matchPattern()` and `transcribe()`; pattern matching and transcription are now
   Scheme in `syntax_rules.scm` (task 45), and since P4.5 compiled per clause at first use. It also
   describes resolution through `ScopeBindingRegistry` generally, while local references resolve through
   the expander's own frames by `bound-identifier=?` ([expander.scm:194-222](../../src/core/scheme/expander.scm#L194));
   the registry serves bindings found as forms run.
2. **"Four registers".** [core-interpreter-implementation.md:15](../core-interpreter-implementation.md#L15)
   says four and lists five (`THIS` is the fifth), as the code has.
3. **Where sentinels are filtered.** [core-interpreter-implementation.md:267-276](../core-interpreter-implementation.md#L267)
   says `call/cc` removes `SentinelFrame`s when it captures; `createContinuation` stores a copy with the
   sentinels ([values.js:635](../../src/core/interpreter/values.js#L635)), and they are filtered when a
   continuation is invoked across runs ([frames.js:470](../../src/core/interpreter/frames.js#L470),
   [481](../../src/core/interpreter/frames.js#L481)) — where the sentinel is also used to keep a jump
   within its run.
4. **The continuation-techniques comparison table** describes "This Implementation" as an explicit frame
   stack with exception unwind and "Normal Path Overhead: None"
   ([continuation_implementation_techniques.md:72-87](../continuation_implementation_techniques.md#L72));
   it predates the compiler, which uses the native stack with a sentinel test after every non-tail call
   (design.md §3, §6).
5. **`winders.js` is unused.** `computeWindActions` duplicates the wind logic of
   `invokeContinuationFrom` ([winders.js:25](../../src/core/interpreter/winders.js#L25)); nothing in
   `src/` calls it, only the barrel `ast.js` re-exports it and `tests/core/interpreter/winders_tests.js`
   tests it. The optimizer plan's §A4 still names it among the files of the evaluator's wind stack
   ([new_compiler_optimizer_plan.md:157](../new_compiler_optimizer_plan.md#L157)).
6. **A re-raising frame nothing makes.** `RaiseNonContinuableResumeFrame`'s comment says a handler
   returning from `raise` is implemented "as re-raise"
   ([frames.js:1249-1272](../../src/core/interpreter/frames.js#L1249)); nothing constructs one — its
   factory, `createRaiseNonContinuableResumeFrame` ([frame_registry.js:160](../../src/core/interpreter/frame_registry.js#L160)),
   has no caller. What runs is `InvokeExceptionHandler`'s `NonContinuableFrame`, which raises
   "non-continuable exception: handler returned"
   ([ast_nodes.js:1138-1173](../../src/core/interpreter/ast_nodes.js#L1138)), and since P1.4 a program's
   `raise` is `handlers.scm`'s, which raises the same message (§6).
7. **`numeric_tower_discussion.md`** recommends keeping `BigInt` for every exact integer; superseded by
   task 43, and the document is not annotated to say so.
8. **The reader's header on ports.** [reader.scm:19-21](../../src/core/scheme/reader.scm#L19) says a
   reader of a port "looks a character at a time"; since P2.3 one of a buffered port scans the port's
   string whole, and only an unbuffered port is read a character at a time
   ([reader.scm:124-135](../../src/core/scheme/reader.scm#L124)).
9. **"Those five".** [library_seed.js:9](../../src/core/interpreter/library_seed.js#L9) says the seed
   loads "those five" — the reader, the expander, `(scheme core)`, `(scheme control)` and the library
   system; it loads six, `(scheme-js special-forms)` first
   ([library_seed.js:79-80](../../src/core/interpreter/library_seed.js#L79)).
10. **The JavaScript `dynamic-wind` and `with-exception-handler` primitives** remain in the primitive
    table and still make frames ([control.js:96-103](../../src/core/primitives/control.js#L96);
    [exception.js:30-36](../../src/core/primitives/exception.js#L30)), though since P1.4 a program reaches
    `(scheme core)`'s Scheme ones (§5). The interpreter carries both mechanisms — `WindFrame`s and the
    winds list in a continuation's jump, the handler frames and the handler list in a raise.
11. **R4 and R7, contradicted by P7.2 -- annotated 2026-12-08.** R4's "worth ~1.17x" and R7's "cannot be
    removed without changing the model" now carry annotations in the findings log: P7.2's slots alone
    were 1.1–2.0x, and applying primitives in place removed frames within the model (§2). R7's floor
    stands in part: after P7.2 the profile is the trampoline's own dispatch.
12. **Paths for a closure with no shape.** `applyValues` enters a closure whose `shape` is null with a
    frame of `Map` bindings, `this` a frame of its own, and `LetRecNode.step` binds a `letrec` with none
    in a `Map` ([frames.js:721-781](../../src/core/interpreter/frames.js#L721);
    [ast_nodes.js:400-413](../../src/core/interpreter/ast_nodes.js#L400)). In `src/` nothing makes such a
    node: the assembler gives every `LambdaNode` and `LetRecNode` the shape of its frame
    ([assembler.js:283-299](../../src/core/interpreter/assembler.js#L283)), including for the closure
    the REPL's debugger makes again (`closureOver`, [assembler.js:121-127](../../src/core/interpreter/assembler.js#L121)).
    `LambdaNode`'s and `createClosure`'s comments still describe a shape that may be absent. Outside
    `src/`, one test makes a closure with no shape (`tests/core/interpreter/interpreter_tests.js`, a
    `createClosure` with a mock body), and checks only that it is a function.
