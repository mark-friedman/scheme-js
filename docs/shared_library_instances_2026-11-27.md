# Library instances shared by the process: a design, 2026-11-27

Task 137, written up for a decision before any of it was built. It answers the question left open
when the task was audited on 2026-10-17: which library instances belong to the process, and what the
compiler and the system's own Scheme would then share with a program -- record types, parameters,
ports.

**Decided and built, 2026-11-27.** The user took the rule below, the warning on the error port current
when the compiler started, and building it now (*Decisions*). Building it found two things this
design missed: the rule as built has one clause more, and a shared procedure runs on the program's
interpreter when the program calls it (*What the build found*). Measured against the tree before it
in `benchmarks/results/shared-libraries-2026-11-27/`.

## The problem, as measured

A library procedure restored from its prebuilt table is a closure of a function in the table's module:
the table holds, for each library, code that is given the library's environment and makes its
procedures in it. Every registry that restores the library calls that code again, so each function
gets one closure more. In a process running a program with the tier attached, `(scheme core)`'s 133
procedures are made three times:

| registry | who loads it | made with | `(scheme core)` | SRFI 1, 151, 152 |
|---|---|---|---|---|
| the seed's | the library system, as it starts (`library_seed.js`) | an interpreter and global environment of its own | yes | no |
| the compiler's | the compiler, as it starts, inside `withPrivateLibraries` (`lowering.js`) | an interpreter of its own | yes | yes |
| the program's | the program's `import` (`currentLibraryRegistry`) | the first importing program's environment | yes | if imported |

V8 specializes a function's optimized code to its closure's context only while the function has one
closure; with three, what the code reads from the closure -- the runtime, the global cells, the stack
-- is loaded at each use rather than folded in. That, and not what the system's own Scheme taught V8
about the procedures, is why compiled code calling into the libraries runs slower in-process than
built ahead of time (R163; `benchmarks/results/library-closures-2026-10-17/`):

- `sjscompiler`, an iteration past the 40th: 27.9 ms built, 33.2 compiled up front. A build given two
  closures more of each procedure, thrown away, 32.6 -- the whole gap. Feedback cleared just before
  the timed run, 32.9: what the system's Scheme left in V8's feedback is about 1%.
- The program given a second instance of the table module, so functions of its own: the list class
  1.05x under the tier (`equal` 1.28x, `peval` 1.11x, `sjscompiler` 1.08x); `run_tier.js`'s corpus 20%
  faster and test files 12%; with the compiler given its own too, the canonical set 2% more.
- That remedy costs a parse of the 6.5 MB module for each copy, 65 ms of a CLI program's start-up
  then (0.35 s to 0.415), and has no form in a page, whose bundle holds the tables once.

Sharing one instance among the three registries gives every function one closure, for the program
and the compiler both, and costs nothing at start-up: it saves the compiler restoring libraries the
process already has.

## Why it was not a contained change

Audited 2026-10-17, sharing procedure by procedure -- binding the program's names to the seed's
procedures -- was wrong: each registry runs some of a library's forms itself, and those forms make
state. `parameterize`, expanded in the program, bound the program's dynamic environment while the
shared procedures read the seed's, and 78 tests failed. Sharing library by library raised three
questions, which this design answers:

1. Which libraries are the process's, rather than a registry's.
2. How a library the compiler loads inside its private registry can outlive that registry, whose
   entries in the expander's tables keyed by scope go when it is left.
3. What the compiler and the system then share with programs: record types, parameters and ports.

## The rule: a library restored from the shipped table, from its text as shipped, is the process's

A library is the process's exactly when a registry would restore it from the shipped libraries'
table (`compiled_libraries.js`) because its files' text is the text the table was built from: the
restorer's own test (`restoring` in `library_system.scm`, `libraryRestorer` in `prebuilt.js`). The
first registry to restore it makes the process's instance; every other registry that would restore
it from the same table and the same text registers that instance instead of making another.

What the rule leaves each registry's own, as now:

- **A library loaded from source**: one being edited, whose table is stale; one a program defines;
  one whose resolver finds other text under a shipped library's name, a program's own `(srfi 1)`
  say. Its text is not the shipped text, so it is not the shipped library.
- **A registry with no restorer**: the build steps that compile the libraries
  (`generate_compiled_libraries.scm`), which must see each library load from source to compile it,
  and the tests that load libraries privately.
- **The compiler's own library**, `(scheme-js compiler)`, restored from the compiler's table rather
  than the libraries': its state -- the failures it has warned of, its weak tables, the parameter
  `generating-ahead?` -- is the tier's, and a build step importing the library (from the CLI, with
  the tier attached) must not share it. A build step `parameterize`s `generating-ahead?` while it
  generates; shared, the tier compiling the build step's own procedures inside that extent would
  generate them as for a build, with no way back to the interpreter.

### The mechanism

- **A store of the process's libraries**, held by the library system as the store of programs being
  debugged is (`make-debugged-programs`), keyed by library and table fingerprint. `load-library`
  consults it when the registry would restore a library and the registry shares; it registers the
  instance found, or makes one and enters it. Scheme, in `library_system.scm`.
- **Made in the seed's environment.** A library's environment is made inside its loader's base
  environment, and the interpreter of that environment's program is the one `callSchemeProcedure`
  and the save-and-resume protocol reach for the library's procedures (`interpreterOf`). Today a
  shared registry's library sits in whichever program imported it first. The process's libraries
  would sit in the seed's environment, on the seed's interpreter, which no program's debugger
  steps and no program's top level reaches: whoever loads first, the instance is the same.
- **The seed's own libraries enter the store** as the library system starts -- `(scheme core)` and
  `(scheme control)` with the reader, the expander and the library system -- when they were restored
  from current tables. A seed library loaded from source, while one is being edited, is not entered,
  so a program then loads its own, as now.
- **Which registries share**: the program's (the registry outside any private one) and the
  compiler's private registry. `withPrivateLibraries` gains an option to share, which only
  `lowering.js` passes; every other private registry keeps its libraries to itself.
- **The expander's tables keyed by scope** need nothing new. A library first restored inside the
  compiler's private registry has its scope's entry removed when that registry is left; every macro
  the library exports already holds its library and puts the entry back when it expands where the
  entry has gone (`%reregister-library!`, called from `syntax_rules.scm` and
  `explicit_renaming.scm`), which is how a program uses another registry's macros today.
- **Debugging is unchanged.** A program being debugged runs its libraries' closures as closures
  (`interpret-compiled-over!`), and a restored library has none: its procedures are bound from
  compiled code. A library run from source, and so debuggable, is a registry's own under the rule.
- **A program's definitions cannot reach a shared library.** A program defining or importing over a
  name it imported makes a binding in its own environment (`%environment-forget-import!`); the
  library's procedures read the bindings of the library's environment. This is what makes sharing
  with the compiler safe where `lowering.js` now says it is not: "the program may have redefined a
  procedure of `(scheme base)`" changes the program's binding, never `(scheme core)`'s.

## What becomes shared

Programs in one process already share every library in the registry, and with it its state: a page
running two scripts, the REPL and what it loads. What is new is that the system's Scheme (the
reader, the expander, the library system, the debugger's libraries) and the compiler share it with
them. The libraries with state, from their top-level forms:

| library | state | shared, it means |
|---|---|---|
| `(scheme core)` | the dynamic environment `parameterize` binds (`*param-dynamic-env-box*` in `parameter.scm`) | one dynamic environment for the process: the system's and the compiler's parameters bound in it beside the program's. A parameter is found by its own cell, so a binding of one never reads as another; a lookup walks past the bindings of the extent it runs in, a few at most. |
| `(scheme core)` | the current ports' cells (`ports.scm`) | the system's and the compiler's `current-output-port` and `current-error-port` are the program's, and a program's `parameterize` of them reaches the system's Scheme running in its extent. Of the compiler's Scheme only one procedure writes, `compiler-failed` in `driver.scm`, its warning that it failed on a procedure, to `(current-error-port)` (see *Decisions*). The reader, the expander and the library system write nothing. |
| `(scheme core)` | the record type `equal-class`, private to `equal?` | nothing visible |
| `(scheme-js expander)` | two parameters, `realizing-in` and `assignments-checked?` | bound in the one dynamic environment; a program importing the expander would see the system's instance, as it would any shared library |
| SRFI 128 | the record type `<comparator>`; the default comparators registered (`comparator-register-default!`) | one comparator type and one registry for the process; the compiler and the system import neither |
| SRFI 125 | the record type `<hash-table>` | one type for the process |
| `(scheme-js devtools)` | its display mode | one setting for the process, as now for its programs |
| SRFI 1, 151, 152; `(scheme control)`, `(scheme base)` and the libraries re-exporting `(scheme core)` | none | -- |

Asynchrony is the one place a shared dynamic environment is observable beyond this: a program that
`parameterize`s across a wait -- a promise awaited inside the extent -- leaves its bindings in place
while other Scheme runs. Other programs see them now; the compiler and the system would too. It is
the same defect as now, with more parties to it, and its remedy, a dynamic environment saved and
restored around each wait, is its own task.

## What it should gain, and cost

- **Gain**: at least what the program's own copy gained -- under the tier the corpus about 20% and
  the test files about 12%, the list class 1.05x -- and what the compiler's own copy added to the
  canonical set, about 2%, less the 1% or so that mixed feedback cost (R163). Those were measured on
  `e02a31d`; the compiler has changed much since, so they are a guide, to be measured again.
- **Start-up**: none added. The compiler starts without restoring `(scheme core)`, SRFI 1, 151 and
  152 again, and the first program to import `(scheme base)` finds `(scheme core)` restored already.
- **Memory**: one environment and one set of closures for each shared library rather than two or
  three.
- **Risk**: a library whose state is meant to be a registry's that the rule makes the process's. The
  table above is every library with top-level state; none of them is.

## Alternatives

- **The program's own copy of the table module** (R163's remedy). Measured, but it costs a parse of the
  table at each start, and a page cannot import a module twice, so a page would need the tables twice
  in its bundle. Split by library, with Node's compile cache now on, about 16 ms of a CLI start; the
  page still apart.
- **Sharing procedure by procedure.** Wrong, as audited: it shares a library's procedures without the
  state its forms made.
- **Leaving it.** In-process compiled code keeps its 1.05-1.2x distance from the build.

## The work, if chosen

1. **Tests first.** In Scheme where they observe Scheme: a program's `map` is the compiler's; a
   library the program loads from other text, or one a private registry without sharing loads, is
   its own; a program defining `map` changes neither the compiler's nor another program's; a
   `parameterize` in a program binds what the system's Scheme reads in its extent, and nothing after.
   In JavaScript where only JavaScript can see it: the registries' instances, `withPrivateLibraries`,
   the seed's hand-over.
2. **`library_system.scm`**: the store, `load-library` consulting it, a registry's flag to share.
3. **`library_seed.js`**: the seed's restored libraries handed to the store, by calling the library
   system -- JavaScript that starts Scheme, and only calls it.
4. **`library_registry.js`, `lowering.js`**: the option to share, passed by the compiler only.
5. **`prebuilt.js`**: the restorer says which table and fingerprint it restores from, so the store can
   tell the libraries' table from the compiler's.
6. **The compiler's warning port**, as decided below.
7. **Measured** as R163 was, against the tree before: `sjscompiler`'s iterations at equal counts,
   built, up front and under the tier; `run_tier.js --set all`; the canonical suite under the tier
   and up front; a CLI start and the compiler's start.

The JavaScript changed is the registry's door and the seed's start-up; the logic is Scheme.

## What the build found

The table of libraries with state above was complete, and its last line -- "none of them is" a
library whose state is meant to be a registry's -- was right of state and wrong of the primitives. A
few primitives answer for the interpreter that made them, whose global environment they hold
(`getControlPrimitives` in `src/core/primitives/control.js`): `interaction-environment` returns it,
`%import-environment` imports into an environment of that interpreter's, `null-environment` returns
it. A library made among the process's imports the seed's `(scheme primitives)`, so `(scheme repl)`,
shared, would have answered every program's `(interaction-environment)` with the seed's global
environment, and `(scheme eval)`'s `environment` would have made its environments on the seed's
interpreter. A test written first showed it: with the clause below disabled, the program's
`(interaction-environment)` was not its own.

So the rule has a clause more: **a library that chooses one of those primitives -- an import set of
`(scheme primitives)` with filters that keeps one -- is a registry's own, and so is every library
that imports it** (`interpreter-primitives` and `chooses-interpreter-primitive?` in
`library_system.scm`). That is `(scheme repl)` and `(scheme eval)`, and through them `(scheme load)`
and `(scheme r5rs)`. A library that imports `(scheme primitives)` whole, unfiltered, is one of the
system's, which take the primitives whole and use none of these; one that uses a primitive names it.

The second was found by the runs that timed the task, not by a test (R178). A closure keeps the
interpreter that made it, and its raw entry and plain call, how compiled code and JavaScript call
it, start a run of that interpreter. The procedures a library's table leaves interpreted --
`param-dynamic-bind`, and every other that names `dynamic-wind`, an exception handler or
`parameterize` -- were closures of the seed's interpreter, so `with-output-to-file`, compiled,
called `param-dynamic-bind` in a run of the seed's own, nested in the program's. A continuation the
program took, invoked from the thunk, was taken by that run, the seed's interpreter's outermost, as
its own: the rest of the program's form ran there, and again in the program's run. And the thunk ran
where the program's debugger does not look. Shared compiled procedures that JavaScript called did
the same. So **a procedure of the seed's interpreter, called by compiled code or JavaScript as a
procedure is called while another interpreter's run is in progress, runs on that interpreter**, as
it did when each program made its own (`joinsRunInProgress` and `callHost` in
`src/core/interpreter/interpreter.js`). The system's own calls into its Scheme, by
`callSchemeProcedure`, stay on the seed's interpreter, which no program's debugger steps, but a run
of it started during another interpreter's run is nested in that one (`nestedInAnother`).

As built, the rest is as designed:

- The restorer answers `(declaration table bind . items)`: the table object names which table
  restores a library, and the process's libraries hold the shipped libraries' tables in an `eq`
  store, so the compiler's own table, or a test's, is never the process's.
- A library is the process's only if every library it imports is, as the registry loading it loads
  them: so while `(scheme core)` is being edited, and loaded from its source, a program's `(scheme
  base)` -- whose own table is current -- is the program's own and imports the edited core, rather
  than a shipped one importing the shipped core.
- The process's libraries are a library registry of their own, holding the seed's primitives, made
  by the seed with its global environment and an evaluator on its interpreter; the seed's restored
  libraries are entered as it loads them (`enter-process-library!`).
- Each registry's load hook is called with a library it registers, made or found, so that each
  host's bookkeeping -- what a page's table installed, the closures a registry's debugger may run as
  themselves -- is as it was. Installing a table over closures an earlier installing made run
  compiled counts them installed (`INSTALLED` in `src/compiler/prebuilt.js`).
- The harnesses that stand for a page's registry -- `run_tier.js`, the tiered Scheme tests, the
  conformance suite with compiled libraries, `withBenchmarkInterpreter` -- share too, as a page's
  registry does; every other private registry keeps its libraries to itself.

## Decisions

1. **The rule.** Libraries restored from the shipped libraries' table, by their shipped text, are the
   process's; the compiler's own library and everything loaded from source stay a registry's. Or
   another line: only the seed's libraries, say, which would leave SRFI 1, 151 and 152 twice.
2. **The compiler's warning.** Shared, `compiler-failed` writes to the program's current error port,
   so a program capturing its errors with `parameterize` captures the warning too. Recommended: keep
   today's behaviour, the warning going to the error port current when the compiler started -- the
   console's -- read once as the compiler loads.
3. **Whether to build it now**, ahead of 152, 88, 150 and the rest, or after them.

Taken 2026-11-27: the rule as stated; the warning on the error port current when the compiler
started (`compiler-warning-port` in `src/compiler/driver.scm`, a parameter of the compiler's own,
which its tests bind); built now, after 152.
