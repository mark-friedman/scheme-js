# Scheme-JS's interpreter: the foundations the compiler stands on

Research notes on Scheme-JS's interpreter and front end, as raw material for articles and papers.
Written against branch `compiler-investigation` at commit `4f6d37d` (dated 2026-10-18; read 2026-11-06). The compiler that
runs as a tier above this interpreter is described in [design.md](design.md).

Citations: `[frames.js:316](../../src/core/interpreter/frames.js#L316)` is a line of code; `R6` is an
entry of [`docs/compiler_findings.md`](../compiler_findings.md); "task 45" a row of
[`docs/compiler_plan_completed.md`](../compiler_plan_completed.md). Where a document and the code
disagree, the code is described and the disagreement listed at the end.

The interpreter is permanent: it is "the CSP-safe execution mode", "the reference semantics for
differential testing", "the maximum-fidelity debug tier" and "the compiler's own bootstrap"
([compiler_design.md:1135-1141](../compiler_design.md#L1135)). A port of its evaluator to Scheme was
built and closed unmerged (task 68), and its speed is 2–16% of a typical first run (task 140); it
remains JavaScript by decision.

---

## 1. A register machine under a trampoline

**Registers.** A run holds five registers in an array
([interpreter.js:352-368](../../src/core/interpreter/interpreter.js#L352);
[stepables_base.js](../../src/core/interpreter/stepables_base.js)): `ANS` (0), the answer of the last
computation; `CTL` (1), the next node or frame to execute; `ENV` (2), the lexical environment;
`FSTACK` (3), the frame stack, which *is* the continuation; `THIS` (4), the JavaScript receiver of a
method call.

**Executables.** Everything `CTL` can hold extends `Executable`, which has a `source` span and a
`step(registers, interpreter)` method ([stepables_base.js](../../src/core/interpreter/stepables_base.js)).
There are two families: *nodes*, the program's code, made by the assembler from core forms
([ast_nodes.js](../../src/core/interpreter/ast_nodes.js): `LiteralNode`, `VariableNode`,
`ScopedVariable`, `LibraryVariableNode`, `LibrarySetNode`, `LambdaNode`, `LetNode`, `LetRecNode`,
`IfNode`, `SetNode`, `DefineNode`, `TailAppNode`, `CallCCNode`, `BeginNode`, `ImportNode`,
`DefineLibraryNode`, `DefineSyntaxNode`, `DynamicWindInit`, `RestoreContinuation`,
`CallWithValuesNode`, `WithExceptionHandlerInit`, `RaiseNode`, `InvokeExceptionHandler`); and
*frames*, the rest of a computation, pushed on `FSTACK`
([frames.js](../../src/core/interpreter/frames.js): `LetFrame`, `LetRecFrame`, `IfFrame`, `SetFrame`,
`DefineFrame`, `BeginFrame`, `AppFrame`, `DebugExitFrame`, `DynamicWindSetupFrame`, `WindFrame`,
`RestoreValueFrame`, `CallWithValuesFrame`, `ExceptionHandlerFrame`, `RaiseNonContinuableResumeFrame`,
and for compiled code `CompiledFrame`, `MovedFrames`, `CompiledEntryRemainder`). A factory module
breaks the import cycle between nodes and frames
([frame_registry.js:1-7](../../src/core/interpreter/frame_registry.js#L1)).

**The trampoline** is `Interpreter.run`
([interpreter.js:343-519](../../src/core/interpreter/interpreter.js#L343)): `step` returns `true` to
continue with a new `CTL` (a tail transfer, which grows no JavaScript stack) or `false` when a value is
in `ANS`; then if `FSTACK` is empty the run returns the answer, and otherwise it pops the next frame
into `CTL`. Every application is a `TailAppNode`, whose step evaluates operands and applies; a
non-tail position is made non-tail by the frame its parent pushed. The machine therefore uses constant
JavaScript stack for any Scheme recursion depth; the stack it uses is the heap array `FSTACK`. An
asynchronous variant, `runAsync` ([interpreter.js:723](../../src/core/interpreter/interpreter.js#L723)),
yields to the event loop every 1,000 steps and waits while the debugger is paused.

**Lineage.** The project's citations document attributes the design to three papers
([core-interpreter-implementation-citations.md](../core-interpreter-implementation-citations.md);
PDFs in `docs/`, listed in [REFERENCES.md](../REFERENCES.md)):

- Joe Marshall, *A Method for Implementing First-Class Continuations on the JVM and CLR (AI assisted)*:
  the register machine (`ans`, `ctl`, `env`), the master loop calling `Step` until it returns false,
  and a `true` return as a tail transfer.
  - **What it is.** A 2025 blog post on *Abstract Heresies* that Marshall wrote with an AI's help, not
    a paper ([bibliography.md](bibliography.md), correction 1).
  - **Misattributed phrases.** The phrases the citations document quotes as Marshall's ("three
    sacred registers", "Law 3: The Hop") come from its AI-written summary.
- Joe Marshall, *An Unexceptional Implementation of First-Class Continuations* (ILC 2009; the PDF in
  `docs/` is a preprint with the shorter title): the boolean return
  protocol, the answer kept in a register rather than allocated, and a distinguished sentinel
  signalling a control change rather than an exception — which the compiler uses for capture
  ([design.md §3](design.md)).
- Pettyjohn, Clements, Marshall, Krishnamurthi, Felleisen, *Continuations from Generalized Stack
  Inspection* (ICFP 2005): frames as the defunctionalized representation of the continuation, capture
  as a snapshot of them, procedure fragmentation at call boundaries.

The difference from all three, as [continuation_implementation_techniques.md:108-119](../continuation_implementation_techniques.md#L108)
puts it: the interpreter keeps an **explicit** frame stack always, so `call/cc` copies an array and
needs neither ANF conversion nor fragmentation; exceptions are used only to cross JavaScript
boundaries. Pettyjohn et al.'s technique — the native stack until a capture — is what the *compiler*
implements (design.md §3, §6).

R0 judged the model sound and its encoding the problem: "The register machine … with an explicit frame
stack and a trampoline is exactly the architecture the attached papers advocate … The *encoding* is the
problem, not the *model*." Its profile of `fib(25)`: `AppFrame.step` 23.2%, megamorphic dispatch in
`Interpreter.step` 12.0% (about 30 classes reach `ctl.step`, so V8 forms no inline cache), node steps
11.5%, the trampoline 6.9%, `Environment.lookup` 5.9%, `extendMany` 4.5% (R0).

## 2. What Stage 1 changed, and what it could not

- **Operands that cannot capture are evaluated in place** (R5). "A literal or a variable reference
  cannot capture a continuation", so there is nothing to suspend inside one; `TailAppNode.step` and
  `continueApplication` evaluate literal, variable and library-variable operands directly instead of
  pushing an `AppFrame` and bouncing through the trampoline
  ([frames.js:492-528](../../src/core/interpreter/frames.js#L492);
  [ast_nodes.js:476-505](../../src/core/interpreter/ast_nodes.js#L476)). Alone this took `fib` from
  268 ms to 141 ms and cut dispatches about 5x. It is switched off while the debugger is enabled,
  "since the debugger's breakpoint check happens per dispatch".
- **Frames are immutable** (R6). `AppFrame.step` builds a fresh frame per operand rather than advancing
  in place, because `call/cc` copies the frame *array* and shares the frames, so mutating one would let
  a continuation see operands evaluated after its capture; cloning at capture is ruled out because
  `dynamic-wind` finds the common ancestor of two stacks by frame *identity*
  ([frames.js:335-342](../../src/core/interpreter/frames.js#L335)).
- **No lexical addressing** (R4). Environments are a chain of `Map`s from renamed names to values
  ([environment.js:7-130](../../src/core/interpreter/environment.js#L7)); a lookup walks the chain, one
  hash probe per frame, and falls back to JavaScript's `globalThis`, which is how a Scheme program reads
  JavaScript globals. Profiling after the other Stage 1 changes put all variable lookup at about 15%,
  worth about 1.17x if removed, so it was skipped. The `nameMap` from written to renamed names, needed
  only by the debugger's `:eval`, is allocated lazily.
- **The floor** (R7): the gap to Gambit's `gsi` closed from about 26x to about 8x; "the remaining ~55%
  is frame machinery that cannot be removed without changing the model". Changing the model is the
  compiler.

## 3. `call/cc`: capture and reinstatement

**Capture** ([ast_nodes.js:516-559](../../src/core/interpreter/ast_nodes.js#L516)). `CallCCNode.step`
finds the nearest `SentinelFrame` on `FSTACK` (the start of this run's own frames). If it is marked as
refusing captures, it raises (design.md §6); if it is marked `compiledBoundary`, compiled frames lie
beneath this run on the JavaScript stack and the capture must unwind through them (`beginCapture`,
throw `CaptureUnwind`; design.md §6). Otherwise it makes a continuation of the current stack
(`createContinuation`, [values.js:416-436](../../src/core/interpreter/values.js#L416)), which stores a
*copy* of the `FSTACK` array — `[...fstack]` — sharing the frames themselves, and applies the receiver.
A continuation is a callable JavaScript function, so JavaScript can invoke it.

**Reinstatement** (`invokeContinuationFrom`, [frames.js:374-472](../../src/core/interpreter/frames.js#L374)):

1. Find the common ancestor of the current and target stacks by frame identity.
2. Collect the `WindFrame`s to leave (current stack above the ancestor, innermost first) and to enter
   (target stack above the ancestor, outermost first), and build a sequence of nodes: each leaving
   frame's after-thunk, each entering frame's before-thunk, then `RestoreContinuation(target, value)`,
   run through a `BeginFrame`.
3. **Within a run**: if the two stacks share everything up to this run's sentinel, the jump stays in
   this run — "a jump to one of its own continuations stays in it, and the run returns to the
   JavaScript that started it" ([frames.js:399-410](../../src/core/interpreter/frames.js#L399)).
4. **Across runs**: otherwise sentinel frames are filtered from the target stack and, if this run is
   nested (`interpreter.depth > 1`), a `ContinuationUnwind` is thrown carrying the new registers; each
   enclosing `run` rethrows it until the outermost adopts the registers
   ([interpreter.js:427-476](../../src/core/interpreter/interpreter.js#L427)). A run whose own sentinel
   is in the target takes the jump itself instead of passing it out (task 86, R115: SRFI 135 failed to
   load because an escape in a run JavaScript started was thrown to the outermost run).
   `ContinuationUnwind` is a plain object, not an `Error`: as an `Error` it took a stack trace at every
   invocation, half of compiled `ctak`'s time (task 96, R139;
   [values.js:754-776](../../src/core/interpreter/values.js#L754)).

Multiple values: a continuation invoked with several arguments delivers a `Values` object, as
`values` does ([values.js:396-405](../../src/core/interpreter/values.js#L396)).

## 4. Nested runs: where JavaScript and Scheme call each other

A Scheme procedure called from JavaScript runs in a *nested* run on the JavaScript stack.
`runWithSentinel` ([interpreter.js:538-555](../../src/core/interpreter/interpreter.js#L538)) starts a
run whose initial stack is the Scheme stack at the point Scheme last called out to JavaScript (the
parent context), topped by a `SentinelFrame`. When the run's own work is done the sentinel's step
throws `SentinelResult` with the answer, and the run returns it to JavaScript
([interpreter.js:98-193](../../src/core/interpreter/interpreter.js#L98)). The parent context comes
from `jsContextStack`, pushed each time the interpreter calls a JavaScript function — recorded by
reference and depth and copied only if asked for, since "every primitive application goes through
here, and the overwhelming majority of primitives never re-enter Scheme"
([interpreter.js:297-331](../../src/core/interpreter/interpreter.js#L297)). The parent context is what
lets a continuation captured inside a callback carry the `dynamic-wind` extents of the Scheme code
around the JavaScript call.

A sentinel also records two facts for compiled code: `compiledBoundary`, that compiled code called
this run and can pass an unwind on; and `refusesCapture`, that an inline expansion of a redefined
primitive is beneath ([interpreter.js:136-158](../../src/core/interpreter/interpreter.js#L136)). A
continuation captured above a JavaScript caller that is not compiled code leaves that caller out and
"works as an escape" ([unwind.js:45-55](../../src/core/interpreter/unwind.js#L45)).

## 5. `dynamic-wind`

`DynamicWindInit` pushes a `DynamicWindSetupFrame` and calls the before-thunk; when it returns, the
setup frame pushes a `WindFrame` holding before and after and calls the body thunk; returning through
the `WindFrame` pushes a `RestoreValueFrame` and calls the after-thunk, then restores the body's value
([ast_nodes.js:687-710](../../src/core/interpreter/ast_nodes.js#L687);
[frames.js:750-822](../../src/core/interpreter/frames.js#L750)). A continuation jump runs the thunks of
the `WindFrame`s between the two stacks (§3); a raise runs the after-thunks between it and its handler
(§6). Because winds are frames, a continuation's winds are simply the `WindFrame`s on its stack.

Without an interpreter — a program compiled ahead of time — winds are instead a list the runtime keeps,
`windList`, with `dynamic-wind` written in Scheme over it (`(scheme-js winds)`), and a continuation
records the list when captured (`travelTo`, [unwind.js:965-1037](../../src/core/interpreter/unwind.js#L965);
design.md §23). Under the interpreter that list stays empty.

## 6. Exceptions

`with-exception-handler` is `WithExceptionHandlerInit`, which pushes an `ExceptionHandlerFrame` and
calls the thunk ([ast_nodes.js:775-797](../../src/core/interpreter/ast_nodes.js#L775)). `RaiseNode`
([ast_nodes.js:803-880](../../src/core/interpreter/ast_nodes.js#L803)) finds the handler in force
(`handlerInForce`, [ast_nodes.js:906-918](../../src/core/interpreter/ast_nodes.js#L906)) and:

- for `raise-continuable`, pushes a `HandlerCallFrame` — while the handler runs, it and the handlers
  inside it are not in force — and calls the handler where the raise is, its value the raise's (R7RS
  6.11);
- for `raise`, runs the after-thunks of the `WindFrame`s between the raise and the handler, truncates
  the stack to the handler, and `InvokeExceptionHandler` pops the handler frame, pushes a
  `NonContinuableFrame` (which raises "non-continuable exception: handler returned" if the handler
  returns) and calls the handler.

`raise`, `raise-continuable` and `error` are primitives that *return* a pending raise — a `TailCall`
whose function is a `RaiseNode` — for the interpreter to run (`pendingRaise`,
[ast_nodes.js:944-960](../../src/core/interpreter/ast_nodes.js#L944)). A JavaScript exception thrown
inside a run is routed to a Scheme handler if one is in force, wrapped as a `SchemeError`, through a
`RaiseNode`, so `dynamic-wind` after-thunks still run
([interpreter.js:490-500](../../src/core/interpreter/interpreter.js#L490)). The debugger can pause on a
raise before handling (`shouldBreakOnException`). `guard` is a macro over `call/cc` and
`with-exception-handler` ([compiler_design.md:1026-1028](../compiler_design.md#L1026)).

How compiled code raises — by throwing the pending raise to the nearest run, which performs it with the
same `RaiseNode` — is in design.md §11.

## 7. Interpreted and compiled frames in one continuation

The interpreter knows about compiled code only through [`unwind.js`](../../src/core/interpreter/unwind.js),
and `unwind.js` knows nothing about the compiler: it asks the interpreter for its vocabulary through
hooks (`CAPTURE_HOOKS`, [frames.js:1053-1088](../../src/core/interpreter/frames.js#L1053);
[unwind.js:444-485](../../src/core/interpreter/unwind.js#L444)). The hand-off in each direction:

**Interpreter → compiled code.** In `continueApplication`, a callee marked `$compiled` is called
through its raw entry, with a compiled segment opened (stack room reset, frames allowed to move to the
heap) and the current stack pushed as JavaScript context
([frames.js:629-690](../../src/core/interpreter/frames.js#L629)). What comes back is a value, a
`TailCall` (made as the run's next step), or `UNWIND`, which `finishUnwind` takes up: the compiled
frames that saved themselves are spliced in as `CompiledFrame`s where the call sat, or, for a capture
made by compiled code with nothing else in the way, finished in a driver of the runtime's own (design.md
§6). The same function first checks a waiting closure's countdown and asks the tier to compile it
([frames.js:533-541](../../src/core/interpreter/frames.js#L533)).

**Compiled code → interpreter.** Compiled code calls an interpreted closure through the closure's raw
entry, which starts a nested run with a sentinel marked `compiledBoundary` when the compiled caller can
pass an unwind on ([values.js:193-206](../../src/core/interpreter/values.js#L193);
[interpreter.js:538-555](../../src/core/interpreter/interpreter.js#L538)). If something in that run
captures, the run passes the unwind on rather than finishing it (`unwindsOut`), so the capture travels
outward through any number of alternations (task 30).

**Resuming a compiled frame.** A `CompiledFrame` on `FSTACK` holds a procedure's resumable form, the
block to resume at, and the saved locals; its step calls the resumable form with the value in `ANS`
([frames.js:922-985](../../src/core/interpreter/frames.js#L922)). Frames moved to the heap because the
JavaScript stack got deep sit as one linked `MovedFrames`, whose step hands its innermost frame back to
the interpreter to run ([frames.js:989-1053](../../src/core/interpreter/frames.js#L989)).

**JavaScript → a compiled procedure.** `Interpreter.callCompiledEntry` calls the code directly and
starts a run only for what the code leaves unfinished, through `CompiledEntryRemainder`, "with the
stack the run started with … as it would have been at that point had the run made the call"
([interpreter.js:555-597](../../src/core/interpreter/interpreter.js#L555);
[frames.js:714-740](../../src/core/interpreter/frames.js#L714)).

**Identity.** A closure the tier compiles keeps its identity: it "runs compiled in place", unmarked as a
closure and answering with the compiled procedure's raw entry, and can be switched back by the debugger
or the re-entry policy (`runCompiled`, `runInterpreted`,
[values.js:260-304](../../src/core/interpreter/values.js#L260); task 83).

**Debugging across the boundary.** The debugger pauses only between interpreter steps. A pause wanted
inside a synchronous nested run that compiled code called cannot wait there, so the run moves the
compiled frames beneath it to the heap and the step is taken again, and paused at, by the run that
finishes the move (`beginStepAgain`, [unwind.js:399-424](../../src/core/interpreter/unwind.js#L399);
[interpreter.js:632-651](../../src/core/interpreter/interpreter.js#L632)).

## 8. The expander, in Scheme

**Where it is.** `(scheme-js expander)` ([expander.sld](../../src/core/scheme/expander.sld)), whose
procedures are in `expander.scm` (1,400 lines), `syntax_rules.scm` (454) and `explicit_renaming.scm`
(79). It replaced the JavaScript analyzer in four increments; the JavaScript analyzer,
`syntax_rules.js` and `marshal.js` were deleted "once the two agreed on 2,021,312 forms" (task 45). It
is written with `(scheme core)` and `(scheme control)` alone, so it can be loaded beside the library
system before any other library ([expander.sld:50-52](../../src/core/scheme/expander.sld#L50)).
JavaScript reaches it through doors that only call it: `analyze` expands to a core form and assembles
nodes ([expand.js](../../src/core/interpreter/expand.js); [assembler.js](../../src/core/interpreter/assembler.js)).
It keeps no state between forms; what a form's meaning depends on — scopes made so far, the library
being expanded, keywords bound, the process's macros — is in context tables reached through primitives
(`expander_support.js`) ([expander.sld:43-48](../../src/core/scheme/expander.sld#L43)).

**Core forms** ([expander.sld:11-41](../../src/core/scheme/expander.sld#L11)) are tagged lists:
`(lit datum)`, `(var name)`, `(library-var name env)`, `(scoped-var name scopes)`, `(if …)`,
`(seq forms)`, `(lambda params rest name body original-params original-rest)`,
`(letrec names inits body original-names)` with every init a lambda, `(set name value)`,
`(library-set name env value)`, `(define name value)`, `(app operator operands)`, `(import …)`,
`(define-library …)`, `(define-syntax name definition)`, and `(node executable)`. A form with a span
carries it as its first pair's `source` property. Both tiers consume these: the assembler makes nodes
that keep their core form, and the compiler lowers the core form (design.md §18), so "compiled and
interpreted code agree on the meaning of a program by construction".

**Hygiene.** Two mechanisms work together, as the code has them:

- **Renaming at binding.** "Locals are renamed as they are bound, each to a name no other local has --
  the name written and a number, `x_$12` -- so that what reaches the evaluator and the compiler binds
  every name once" ([expander.scm:8-11](../../src/core/scheme/expander.scm#L8); `rename`,
  [expander.scm:77](../../src/core/scheme/expander.scm#L77)). Syntactic environments are records of
  frames mapping identifiers to renamed names, with the macros of the innermost body or `let-syntax`
  ([expander.scm:84-106](../../src/core/scheme/expander.scm#L84)).
- **Identifiers marked with sets of scopes.** A macro-introduced identifier is a `SyntaxObject`, a name
  and a `Set` of integer scopes, interned so that equal identifiers are one object
  ([syntax_object.js:75-96](../../src/core/interpreter/syntax_object.js#L75),
  [177-283](../../src/core/interpreter/syntax_object.js#L177)). Each expansion makes a fresh scope and
  everything the template introduces is marked with it ("Hygiene is by marks, as Dybvig's",
  [syntax_rules.scm:7-17](../../src/core/scheme/syntax_rules.scm#L7)); marking flips the scope, adding
  it if absent and removing it if present, and an identifier whose scopes all cancel becomes a plain
  symbol again ([syntax_object.js:218-238](../../src/core/interpreter/syntax_object.js#L218)). Local
  lookup compares identifiers by `bound-identifier=?` — same name, same scopes
  ([expander.scm:189-203](../../src/core/scheme/expander.scm#L189), [58](../../src/core/scheme/expander.scm#L58)).
  Bindings found by name and scopes as a form runs use a registry that picks the binding whose scope set
  is the largest subset of the identifier's (`ScopeBindingRegistry.resolve`,
  [syntax_object.js:284-330](../../src/core/interpreter/syntax_object.js#L284)) — Flatt's "sets of
  scopes" resolution rule.

[hygiene.md](../hygiene.md) cites Flatt, "Binding as Sets of Scopes" (POPL 2016), for the scope-set
model and maximal-subset resolution; Dybvig, Hieb and Bruggeman (1993) for marks; Kohlbecker et al.
(1986) for hygiene itself; and Clinger (1991) for explicit renaming.

**Library macros.** Each library has a scope of its own; a macro defined while the library loads also
marks what its templates introduce with the library's scope (`mark-introduced`,
[syntax_rules.scm:364](../../src/core/scheme/syntax_rules.scm#L364)), unless the identifier already
carries one. A free identifier carrying a library's scope is that library's binding wherever the macro
is used: outside the library it becomes `library-var` (or `library-set`), so a program that redefines
`eqv?` does not change what `case` does, as R7RS 4.3 requires (`library-binding-env`,
[expander.scm:396](../../src/core/scheme/expander.scm#L396); [hygiene.md:123-164](../hygiene.md#L123);
task 45, R69). Keywords are bound per library and program as they are imported, so renamed imports of
macros resolve to the right transformer (`operator-keyword`,
[expander.scm:319](../../src/core/scheme/expander.scm#L319)).

**Procedural macros.** `er-macro-transformer` implements Clinger's explicit renaming: `rename` marks an
identifier as a template's would be, and `compare` is `free-identifier=?` at the use site
([explicit_renaming.scm:1-20](../../src/core/scheme/explicit_renaming.scm#L1)). `define-macro` is
explicit renaming that renames nothing, for code from other Lisps. A procedural macro's procedure is
evaluated in the environment of the library or program that defines it, with no phase of its own, "as in
Chibi, Gauche and Guile: a library shares its procedures with its macros, and nothing is loaded twice"
([expander.scm:254-265](../../src/core/scheme/expander.scm#L254)); rejected were a fresh `(scheme base)`
for every transformer and R6RS's `(import (for lib expand))` ([compiler_plan.md, *Decided*](../compiler_plan.md)).

**`letrec` as a core form.** When every init is a lambda, `letrec` is a `letrec` core form — "the `fix`
of Waddell, Sarkar and Dybvig, 'Fixing Letrec'"; otherwise it is expanded by assignment
([expander.scm:929-959](../../src/core/scheme/expander.scm#L929)). This reversed an earlier expansion of
`letrec` and `let` as library macros, which made every named-`let` loop uncompilable and had led to a
false conclusion that the compiler was "a control-flow optimizer" (R39). R39 names the list-based
`letrec` (credited to Petrofsky; it is Kiselyov's `letrec^^`, [bibliography.md](bibliography.md),
correction 4) as a portability technique "exactly what you do not want inside the implementation
of one", and states the rule left behind: "a macro may expand into core forms, but it must not encode
binding structure in runtime data".

**Closed units.** Assigning an imported binding in a library, a program that begins with import
declarations, or an `environment` is a syntax error when the `set!` is expanded; an expression typed in a
paused frame may assign one and makes code compiled assuming it fall back (`expand-set`,
[expander.scm:1000-1056](../../src/core/scheme/expander.scm#L1000); design.md §17).

## 9. Source locations

The reader, `(scheme-js reader)` in Scheme ([reader.scm:1-25](../../src/core/scheme/reader.scm#L1);
task 63), gives each list and vector it reads a span `{filename, line, column, endLine, endColumn}` as
its `source` property, and a quote form the span of its quote mark; a variable or a number alone has no
span. Every `Cons` carries a `source` field, `null` for pairs a program makes
([cons.js:13-21](../../src/core/interpreter/cons.js#L13)); removing the field was measured — `earley`
4–7% faster, `sboyer` 3–4% slower, nine other list programs level — and not done (task 53). The expander gives each core
form its span, and gives a macro's expansion its use's span when it has none of its own (`with-use-span`,
[expander.scm:439](../../src/core/scheme/expander.scm#L439)); the assembler copies spans to nodes, which
the debugger's breakpoints and the compiler's source maps both read (design.md §19). Inline page
scripts, which a debugger cannot fetch, are kept by name (`source_texts.js`) and carried in a map's
`sourcesContent` ([compiler_design.md:168-171](../compiler_design.md#L168)).

## 10. Numbers and the other value representations

**The numeric tower, as held since task 43**
([number_representation.js:1-25](../../src/core/interpreter/number_representation.js#L1)):

| kind | representation |
|---|---|
| exact integer, \|n\| ≤ 2^53 − 1 | a JavaScript `number` (never a `BigInt` in this range, so each exact integer has one representation and `===`, `Map` and hash tables see equal integers as one) |
| exact integer beyond | a `BigInt` |
| exact non-integer rational | a `Rational` |
| inexact real, not integral (fractions, infinities, NaN) | a JavaScript `number` |
| inexact real, integral (3.0, -0.0, 1e300) | a `Flonum` box holding the double ([number_representation.js:30-40](../../src/core/interpreter/number_representation.js#L30)) |
| non-real complex | a `Complex` |

"So an integral number is exact, which is what JavaScript hands Scheme too"
([compiler_design.md:682-689](../compiler_design.md#L682)). The `Flonum`s for -1024 to 1024 (not -0.0)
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
taught the compiler (design.md §14, §15).

**Other values** ([Interoperability.md:9-28](../Interoperability.md#L9)): booleans are JavaScript
booleans, `'()` is `null`, vectors are JavaScript arrays, bytevectors `Uint8Array`, pairs `Cons`
objects, symbols interned `Symbol` objects. A character is a `Char`, one object per code point, so that
`eq?` on characters is `eqv?` ([char_class.js:9-21](../../src/core/primitives/char_class.js#L9)), which
the compiler exploits for `===` (design.md §15). Strings: literals, `symbol->string`'s results and
strings from JavaScript are immutable JavaScript strings; every string a procedure newly allocates is a
`SchemeString`, which holds a JavaScript string until first changed and splits into code units only then
([string_class.js:1-25](../../src/core/primitives/string_class.js#L1); task 49). R89 records why the
earlier plan, a JavaScript string until changed, could not be built: a JavaScript string has no
identity, so "one that may be changed must be an object from the moment it is made".

## 11. JavaScript interop

**A Scheme procedure is a JavaScript function** ([values.js:1-11](../../src/core/interpreter/values.js#L1)).
`createClosure` ([values.js:172-245](../../src/core/interpreter/values.js#L172)) makes an interpreted
closure a function, named by a computed property key rather than `Object.defineProperty`, which had left
every closure's properties in V8's dictionary mode (R110). It has three entries:

- its **plain call**, for JavaScript: arguments fitted to the parameters as a JavaScript function would
  take them (extra ones dropped, missing ones `undefined`) and converted with `jsToScheme`, run with a
  sentinel, the result converted out with `schemeToJsDeep` ([values.js:115-136](../../src/core/interpreter/values.js#L115));
- `SCHEME_RAW_CALL`, for callers that hold Scheme values — the compiler tier — converting nothing and
  marking the run's sentinel as a boundary an unwind can cross ([values.js:40-56](../../src/core/interpreter/values.js#L40));
- `SCHEME_RAW_METHOD_CALL`, the same but binding `this`, for method calls, `define-class` constructors
  and `super` calls ([values.js:58-72](../../src/core/interpreter/values.js#L58)).

A compiled procedure presents the same plain call (design.md §4), so "every Scheme procedure is called
the same way from JavaScript, whatever its tier" (*Decided*, 2026-09-30, task 72).

**The public calls** ([Interoperability.md:154-219](../Interoperability.md#L154)): the plain call is
exactly `schemeToJsDeep(callSchemeProcedure(f, args.map(jsToScheme)))`. `callSchemeProcedure`
([values.js:614-653](../../src/core/interpreter/values.js#L614)) calls with Scheme values and returns a
Scheme value, running a closure or compiled procedure on the interpreter its environment belongs to, so
tail calls, deep recursion and continuations behave as in Scheme; the evaluator's hooks into the
compiler and `lowering.js` use the same call, by decision: "the compiler's JavaScript calls Scheme through
no internal procedure, and whatever it uses an ordinary developer can use too" (*Decided*, 2026-10-01).
Going the other way, Scheme calling a JavaScript function converts arguments throughout with
`schemeToJsDeep` and the result one level with `jsToScheme`, in both tiers (`callForeign`,
[values.js:673-698](../../src/core/interpreter/values.js#L673)); so an integral number returned from
JavaScript is exact (task 47). What crosses is converted "as the call says, never by a setting": a
`js-auto-convert` parameter was removed rather than connected (task 81).

**Conversions at the boundary**: an exact integer beyond ±2^53 cannot be passed to JavaScript (it
throws), a `Flonum` passes as its double, a `SchemeString` as the JavaScript string it holds, a vector
as a new array of converted elements; lists pass as `Cons` pairs
([js_interop.js:39-166](../../src/core/interpreter/js_interop.js#L39);
[Interoperability.md:30-56](../Interoperability.md#L30)).

**`this`**: a method call's receiver is the `THIS` register, bound as the variable `this` in the
callee's environment for each application while it runs ([frames.js:579-584](../../src/core/interpreter/frames.js#L579));
compiled code reads the same receiver from a cell (design.md §10).

**Globals**: a name bound nowhere in Scheme is looked up on `globalThis`
([environment.js:111-114](../../src/core/interpreter/environment.js#L111)), and `set!` of such a name
assigns it ([environment.js:140-147](../../src/core/interpreter/environment.js#L140)); the reader turns
`obj.prop` into `(js-ref obj "prop")` where dot notation is on ([reader.scm:5-9](../../src/core/scheme/reader.scm#L5)).

## 12. The library system, and its seed

The library system is Scheme, `(scheme-js library-system)` (1,192 lines; task 64): it parses
`define-library` and import sets, decides `cond-expand`, keeps registries of loaded libraries, loads and
imports libraries and builds their export tables, and keeps records of which closures were compiled
over which ([library_system.scm:1-24](../../src/core/scheme/library_system.scm#L1)). The host gives it a
file resolver, environments, the reader and the expander's tables; JavaScript keeps an API that only
calls it and converts ([library_registry.js:1-13](../../src/core/interpreter/library_registry.js#L1)).

**The seed.** The library system is a library written with `(scheme core)` and `(scheme control)`, and
it reads every other library with the reader and expands it with the expander, which are libraries too.
A seed loader in JavaScript, the bootstrap chosen on 2026-10-03 (task 64), loads those six —
`(scheme-js special-forms)`, `(scheme core)`, `(scheme control)`, `(scheme-js reader)`,
`(scheme-js expander)`, `(scheme-js library-system)` — handling only `import` of already-loaded or
built-in libraries, `include`, `begin` and `export`
([library_seed.js:1-16](../../src/core/interpreter/library_seed.js#L1),
[70-71](../../src/core/interpreter/library_seed.js#L70)). Each is restored from its
prebuilt table — procedures bound from compiled code, other forms run as their core forms, a macro bound
pending until first use — without reading or expanding text; interpreted, the library system's loops
had taken a CLI start from 159 ms to 246 ms. A library whose table is stale is read from source, by the
seed's reader and expander once loaded and before them by a *pinned* seed of the reader's and
expander's libraries as core forms, which needs neither ([library_seed.js:17-33](../../src/core/interpreter/library_seed.js#L17)).
The seed runs on an interpreter of its own, registered nowhere, so "a program that defined a procedure
the library system uses … must not change how its libraries load"
([library_seed.js:35-40](../../src/core/interpreter/library_seed.js#L35)). The alternatives the user
rejected for this bootstrap were a compiled seed image installed without running source, and a library
system written in the Scheme subset available before `(scheme core)` loads, "without `cond`, `case` or
records, rejected as not idiomatic" (*Decided*, 2026-10-03).

**What a program sees** (task 85): a library, an `environment`, and a program that begins with import
declarations see what they import and nothing else; a program with none, and the REPLs, see everything.
The special forms are keywords a strict scope has only if it imports them
([hygiene.md:182-191](../hygiene.md#L182)). The same distinction is the compiler's closed/open rule
(design.md §17).

**Private registries.** A tool that runs Scheme on a program's behalf — the compiler, the build — loads
its libraries into a registry of its own (`withPrivateLibraries`), so a program's redefinitions cannot
change it and a build compiling `(scheme base)` sees it load
([compiler_design.md:910-914](../compiler_design.md#L910)). A shipped library is, as a result, made
three times in one process — in the seed's, the compiler's and the program's registries — from one
table; V8 then does not specialize its optimized code to each closure context, which costs the
in-process libraries (R163, task 137, open).

---

## Doc/code discrepancies

1. **Hygiene: "pure marks", no renaming.** [hygiene.md:7](../hygiene.md#L7) says the implementation
   "keeps all original identifier names but attaches scope marks", "unlike traditional rename-based
   systems that use gensyms"; the expander renames every local to a unique `name_$n` as it is bound
   ([expander.scm:8-11](../../src/core/scheme/expander.scm#L8), [77](../../src/core/scheme/expander.scm#L77))
   and uses scopes to decide *which* binding an identifier names. The same document's pseudocode shows
   JavaScript functions `matchPattern()` and `transcribe()`; pattern matching and transcription are now
   Scheme in `syntax_rules.scm` (task 45). It also describes resolution through `ScopeBindingRegistry`
   generally, while local references resolve through the expander's own frames by
   `bound-identifier=?` ([expander.scm:189-203](../../src/core/scheme/expander.scm#L189)); the registry
   serves bindings found as forms run.
2. **"Four registers".** [core-interpreter-implementation.md:15](../core-interpreter-implementation.md#L15)
   says four and lists five (`THIS` is the fifth), as the code has.
3. **Where sentinels are filtered.** [core-interpreter-implementation.md:267-276](../core-interpreter-implementation.md#L267)
   says `call/cc` removes `SentinelFrame`s when it captures; `createContinuation` stores a copy with the
   sentinels ([values.js:428](../../src/core/interpreter/values.js#L428)), and they are filtered when a
   continuation is invoked across runs ([frames.js:442](../../src/core/interpreter/frames.js#L442),
   [453](../../src/core/interpreter/frames.js#L453)) — where the sentinel is also used to keep a jump
   within its run.
4. **The continuation-techniques comparison table** describes "This Implementation" as an explicit frame
   stack with exception unwind and "Normal Path Overhead: None"
   ([continuation_implementation_techniques.md:72-87](../continuation_implementation_techniques.md#L72));
   it predates the compiler, which uses the native stack with a sentinel test after every non-tail call
   (design.md §3, §6).
5. **`winders.js` is unused.** `computeWindActions` duplicates the wind logic of
   `invokeContinuationFrom` ([winders.js:13-30](../../src/core/interpreter/winders.js#L13)); nothing in
   `src/` calls it, only the barrel `ast.js` re-exports it.
6. **Two frames for a returning non-continuable handler.** `RaiseNonContinuableResumeFrame`'s comment says
   a handler returning from `raise` is implemented "as re-raise"
   ([frames.js:892-912](../../src/core/interpreter/frames.js#L892)); `InvokeExceptionHandler` pushes a
   `NonContinuableFrame` that raises "non-continuable exception: handler returned"
   ([ast_nodes.js:1021-1061](../../src/core/interpreter/ast_nodes.js#L1021)). Which runs in practice was
   not traced.
7. **`numeric_tower_discussion.md`** recommends keeping `BigInt` for every exact integer; superseded by
   task 43, and the document is not annotated to say so.
