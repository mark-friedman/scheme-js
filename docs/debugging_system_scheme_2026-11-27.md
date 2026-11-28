# Debugging the system's own Scheme: a design, 2026-11-27

Task 62, written up for a decision before any of it is built. Asked for 2026-09-29, for debugging the
interpreter and the compiler themselves: a mode in which the system's own Scheme -- the shipped
libraries, the library system and expander, the compiler -- appears in a program's stack traces and
can be stepped into, as the program's own code can.

## How the system's Scheme stays out of a program's debugger today

Four things keep it out, each on purpose:

1. **The shipped libraries have nothing to step.** Each is restored from its prebuilt table, its
   source never read: its procedures are compiled code with no closure under them (R82 needs one to
   run a procedure as a closure while debugging) and no source spans. Since 137 they are the process's,
   made once on the library system's seed's interpreter; called by the program they run on its
   interpreter (`joinsRunInProgress`, R178), but as compiled code, which takes no step the debugger
   can stop at.
2. **The library system, the reader, the expander and the debugger run on the seed's interpreter**,
   which has no debug runtime; the system's calls into its Scheme (`callSchemeProcedure`) stay there,
   so no program's debugger steps the debugger's own hooks, which once recursed without end (R178).
3. **The compiler runs on an interpreter and in a registry of its own** (`lowering.js`), and the
   evaluator calls the tier's hooks directly (74). Applied through the program's interpreter instead,
   the tier's Scheme runs where the program's debugger can pause it (R95) -- which 74 avoided, and
   which this mode wants.
4. **The debugger pauses only where a node has a source span** (`shouldPause`), and only the
   program's sources are registered with it.

## The mode

Chosen as the system starts -- a CLI flag, a page's option -- so that off it costs nothing: every
choice below is made at load, and the code a program runs with the mode off is today's.

**(a) The shipped libraries from their source, compiled over their closures.** In the mode a
registry reads each shipped library from its bundled source, with spans naming its file
(`scheme-js:///src/core/scheme/list.scm`), runs it, and installs its table over the closures it made,
as a program's code is compiled over its closures since 34. They run compiled until the debugger asks
for closures -- those holding a breakpoint, or all while it steps (`interpretForDebugger`) -- and are
registered with the debugger as sources. Under 137's rule a library read from its source is the
registry's own, so in the mode nothing is shared: the program's libraries are its interpreter's, as
before 137.

**(b) The compiler too.** Its library likewise from its source, compiled over its closures, and the
tier's hooks applied through the program's interpreter rather than called directly, so the compiler's
code runs where the program's debugger steps (R95). The compiler's own interpreter and registry stay,
for its state; only where its calls run moves.

**(c) The library system, the reader and the expander, second.** They read every other library's
source, so something compiled has to start first. In the mode they would start from their tables, as
now, and then be made again from their source, as closures with spans, for the program's registry to
use from then on. That is a second seed beside the first, and the most work of the three; it can
follow (a) and (b), which serve most of what debugging the system asks for.

**(d) The debugger stays out.** Its own Scheme is never read from source, even in the mode: it stays
restored from its table on the seed's interpreter, so stepping never enters the code that steps.

## What it costs, to be measured

- **Start-up in the mode**: reading and expanding every shipped library's source, and the compiler's,
  where today the tables are restored. The suite's configuration that reads the libraries from source
  is the nearest measure there is; the CLI's start in the mode, and a page's, are to be timed.
- **A program debugged in the mode**: no slower to step than one debugged outside it, when the
  program does not enter the system's code.
- **Off**: nothing, since the choice is made at load; the suites run off, and one test file runs on.

## Tests

- In the mode, a breakpoint in `list.scm`'s `map` fires when the program calls `map`; a step into a
  call of `map` enters it; the stack shows `map`'s frame with its file.
- In the mode, a breakpoint in the compiler's `driver.scm` fires when the tier compiles a procedure of
  the program; resuming finishes the compile and the program runs on, compiled.
- The debugger's own hooks are never stepped, in the mode or out of it.
- Off, the libraries are the process's and restored from their tables, as now.

## Decisions for the user

1. **Scope of the first step**: (a) and (b), the libraries and the compiler (recommended), with (c)
   after; or (a) alone; or all three at once.
2. **How the mode is chosen**: `--debug-system` for the CLI and an option a page sets before the
   system loads (recommended); or a REPL command, which would have to reload the system.
3. **What a step does in the mode**: enters the system's code like any other (recommended, since that
   is what the mode is for); or only a breakpoint set in a system file stops there, steps passing over
   the system's code as now.
4. **Chrome's DevTools**: whether the mode also compiles the system's code with source maps and
   scopes for DevTools (`--devtools`), as a program's is, or serves the Scheme debugger alone at first
   (recommended: the Scheme debugger first).
5. **When to build it.**

Taken 2026-11-27: the first step is (a) and (b), the libraries and the compiler; chosen by
`--debug-system` and a page's option; a step enters the system's code; the Scheme debugger first,
DevTools after. Built after 59 and 150's remaining gaps.

## Built, 2026-11-27

The first step, (a) and (b), as decided: `--debug-system` in the CLI, `scheme-debug-system` in a page's
URL. Where it differs from the design above:

- **Spans name a library's files as it includes them** -- `list.scm`, `driver.scm` -- as a library
  loaded from source always has, rather than `scheme-js:///src/core/scheme/list.scm`; a breakpoint
  is set by that name.
- **The switching reaches the compiler's registry** by opening it to the programs' debuggers
  (`open-registry-to-debugger!` in `library_system.scm`): the debugger switches only the records of
  the registry it is made in, and the compiler's closures are in its own.
- **The tier compiles while only breakpoints are set.** It compiled nothing while a program was
  debugged, so a breakpoint in `driver.scm` could never fire during a tier compile; that rule had
  outlived its reason (R181), and the tier now waits only while the debugger runs every closure as
  itself. This holds with the mode off too.
- **The hooks are applied in the program's run** as a frame of its trampoline -- `bound` with its
  value nothing after, `due` with the call it was due at applied after, not counted again -- since a
  nested run of the program's interpreter would sit on the JavaScript stack beneath the evaluator's
  step, where the debugger cannot wait.

A one-line program starts in 0.50 s in the mode, against 0.25 s. Tests:
`tests/functional/cli_debug_system_tests.js`. Left: (c), the library system, reader and expander, and
the mode for DevTools (task 155).
