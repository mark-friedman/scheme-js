# Scheme Interpreter Architecture

R7RS-Small Scheme in JavaScript: minimal JS runtime, maximal Scheme libraries.

## Two-Tier Model

```
┌─────────────────────────────────────────────────────┐
│                   User Code                          │
├─────────────────────────────────────────────────────┤
│              R7RS Libraries (Scheme)                 │
│   (scheme base) (scheme write) (scheme read) ...    │
├─────────────────────────────────────────────────────┤
│              JavaScript Runtime                      │
│   Interpreter • Primitives • Library Loader          │
└─────────────────────────────────────────────────────┘
```

## The compiler's bootstrap

The compiler tier is itself Scheme -- the library `(scheme-js compiler)`,
`src/compiler/compiler.sld` and the files it includes -- so the system compiles part of
itself. The chain has three links and terminates in the interpreter, which needs no
compiler at all:

```
interpreter loads (scheme-js compiler) from source   (slow, but needs nothing)
   -> compiles every library the bundle ships        -> src/packaging/compiled_libraries.js
   -> compiles the compiler's own library            -> src/packaging/compiled_compiler.js
```

Both steps run at build time (`npm run prebuild`), so nothing calls `new Function` at run
time and a page under a strict Content-Security-Policy gets compiled libraries and a
compiled compiler. Each table is installed into its library's environment as the library
loads (`installLibraryTable`), after checking a fingerprint of the library's `.sld` and
the files it includes; a table whose sources have moved on installs nothing -- a stale
build costs speed, never correctness.

The middle link is not an optimization of the last one. Lowering calls `memq` and `assq`
on every scope lookup, and those are themselves Scheme: compiling the compiler against an
interpreted library is worth 1.5x, against a compiled one 25x. `npm run
benchmark:self-host` measures all three configurations and checks that they agree about
every answer.

The compiler loads its library into a registry of its own (`withPrivateLibraries`), so
its library, and the tier's state it holds, is never the program's. The shipped libraries
it imports -- `(scheme base)`, SRFI 1, 151 and 152 -- are the process's: one instance of
each shipped library restored from its table, made in the library system's seed's
environment and shared by the program's registry, the compiler's and the seed (*The
process's libraries*, below).

### Two bundle files

Because every shipped library arrives compiled from its table, a page runs no compiler to
get compiled libraries. So the compiler is not in `dist/scheme.js`: it is
`dist/scheme_compiler.js`, split out by rollup from the dynamic import in `loadCompiler`
(`src/packaging/scheme_compiler.js`), which the bundle fetches after it has started, to
compile the page's own code as it runs (`src/compiler/tier.scm`, attached by `src/compiler/tiering.js`).

## JavaScript Runtime Components

| Component | Purpose |
|-----------|---------|
| `interpreter.js` | Trampoline execution loop |
| `stepables_base.js` | Register constants + `Executable` base class |
| `ast_nodes.js` | AST node classes (Literal, If, Lambda...), and the pending raise compiled code throws for the interpreter to perform |
| `frames.js` | Continuation frame classes |
| `reader.js` | S-expression parser |
| `expand.js` | The door into the expander, `(scheme-js expander)`: `analyze`, a form into the evaluator's node |
| `assembler.js` | The evaluator's door: a core form, as the expander makes it, into nodes; the shape of each procedure's and `letrec`'s frame of slots, and each local reference's depth and slot in it |
| `library_registry.js` | The library system's door from JavaScript: the current registry, and the API calling the Scheme |
| `library_seed.js` | Loads the library system (Scheme) at first use, apart from programs, installs its prebuilt tables, and makes the process's libraries |
| `source_texts.js` | The text of code read under a name nothing could fetch it by -- a page's inline script -- for source maps |
| `library_loader.js` | Loading, defining and importing libraries from JavaScript, through the Scheme; fetching an asynchronous resolver's files first |
| `number_representation.js` | How a number is held: an exact integer a JavaScript number in the safe range and a `BigInt` beyond it, an inexact real a number unless its value is an integer, when it is a `Flonum` box; the arithmetic the primitives and compiled code share on numbers held so, and the conversions to the numeric tower's own representation, `BigInt` exact and number inexact, which `math.js` computes in |
| `primitives/` | Native procedures |
| `primitives/io/` | Port system, Reader execution, Printer |

## Features Implemented in JS Core

| Feature | Description |
|---------|-------------|
| Trampoline | TCO via register machine |
| `call/cc` | First-class continuations |
| `dynamic-wind` | Before/after thunk protocol |
| Multiple Values | `values` / `call-with-values` |
| Hygienic Macros | Mark/rename algorithm |
| Exceptions | Handler stack, `raise`, `guard` |
| Parameters | `make-parameter`, `parameterize` |
| Library Loader | R7RS module system |
| Debugger | Breakpoints, Stepping, Inspection |


## Directory Structure

```text
/
├── repl.js                         # Node.js entry point: turns on Node's compile cache, then imports cli.js, so the CLI's modules compile from V8's cache after the first run
├── cli.js                          # The CLI: the REPL, running a program and --build; a program it runs has the process's standard ports, imports the compiler as any library, and -I names library directories
├── rollup.config.js                # Rollup bundling configuration
├── .agent/rules/rules.md           # The project's rules; AGENTS.md and CLAUDE.md link here
├── .claude/                        # Claude Code project settings
│   ├── settings.json               # Committed hooks (settings.local.json stays personal)
│   └── hooks/scheme_first.sh       # Reminds the agent what may be JavaScript when an edit adds a JS function under src/
├── .github/                        # CI/CD Workflows
│   └── workflows/
│       └── ci.yml                  # GitHub Actions CI (Tests + Benchmarks)
├── benchmarks/                     # Performance Benchmarks
│   ├── run_benchmarks.js           # Numeric-tower benchmark runner
│   ├── save_baseline.js            # Create/update baseline
│   ├── compare_baseline.js         # Compare current vs baseline
│   ├── baseline.json               # Recorded baseline metrics
│   ├── *.scm                       # Numeric-tower benchmark definitions
│   ├── run_standard.js             # Standard suite runner (call/tail/alloc/call-cc)
│   ├── count_steps.js              # Deterministic evaluator step counts
│   ├── profile.js                  # CPU profiler (inspector API)
│   ├── compare_implementations.js  # Same programs under Gambit and Racket
│   ├── baseline_standard.json      # Stage 0 baseline for the compiler effort
│   ├── run_compiled.js             # Compiler tier vs interpreter, standard suite
│   ├── profile_compiled.js         # CPU profiler for the compiler tier
│   ├── summarize_profile.js        # Self time in a node --cpu-prof profile over a timed run, by function and by origin:
│   │                               #   the collector, runtime files, and an ahead build's units
│   ├── run_macro.js                # Transfer test: the project's own .scm test files
│   ├── compare_macro.js            # That workload under Gambit and Racket
│   ├── run_r7rs.js                 # Canonical suite, both tiers, by workload class
│   ├── run_ahead.js                # Canonical suite built with --build and run as one file, beside the tier at its calibrated counts
│   ├── run_ahead_startup.js        # Small programs as one file against today: size, and start-up under Node and on a page
│   ├── run_bundle.js               # Canonical suite through the page's entry, source modules against dist/scheme.js, in Node and Chrome
│   ├── compare_r7rs.js             # Canonical suite across columns: our configurations, main's interpreter, and Gambit, Racket,
│   │                               #   Chez, Petite, Chibi, Guile, Kawa, BiwaScheme, LIPS, plain JS; every run recorded as JSON lines
│   ├── results/                    # Comparisons kept: every run's record (.jsonl), the report (.md) and a page of charts (.html), by date
│   │                               #   stocktakes.json indexes every stocktake's records, for the reports' and pages' Scheme-JS over time
│   │                               #   An experiment's records in a directory of its own, with its patch and scripts (ceiling-2026-10-15/)
│   ├── decline_reasons.js          # Why the tier declines procedures: this repository's Scheme, or --corpus
│   ├── run_escapes.js              # The capture policy on escapes: interpreted, default, captures compiled
│   ├── corpus/                     # Real R7RS code, for decline_reasons.js --corpus and run_tier.js --set corpus
│   │   ├── manifest.json           # SRFI repositories at a commit, Snow-Fort packages at a version and SHA-256; each one's test programs
│   │   ├── fetch.js                # Downloads the manifest into downloads/, checking each archive
│   │   ├── wrappers/               # Libraries of ours over a source's code that is not one (srfi-48.sld over SRFI 48's reference file)
│   │   └── downloads/              # Not committed: other people's code, under their licenses
│   ├── run_self_host.scm           # The compiler lowering its own corpus, three ways: a Scheme program
│   ├── run_evaluator.js            # Task 68's ceiling: the evaluator written in Scheme to the interpreter's design, against the interpreter
│   ├── run_evaluator.scm           # That evaluator in Scheme, and its driver
│   ├── evaluator/                  # kernels.scm, the programs both run; interpreted.scm, their driver on the interpreter
│   ├── run_hash_tables.js          # SRFI 125 tables and record reads under the tier
│   ├── run_codegen.js              # Targeted: one construct per code-generation decision, both tiers
│   ├── run_tier.js                 # Programs as a page runs them, the tier's compiling counted: canonical, test files, corpus, page; the policy settable
│   ├── run_interop.scm             # The interop axis: each crossing between Scheme and JavaScript, both tiers and plain JavaScript; a Scheme program
│   ├── run_startup.js              # The start-up axis: the CLI, a fresh process phase by phase, a page in headless Chrome
│   ├── startup/                    # probe.js, one start phase by phase; page.html, a page as pages are written
│   ├── run_debugger.js             # The debugger-on axis: kernels under four states of the debugger, both tiers
│   ├── run_coverage.js             # How fitted each suite is to the compiler's inline expansions (R20's measures)
│   ├── run_fast.js                 # 3-tier fast differential benchmark runner (--preset quick / task / phase) with count caching and zero-diff skipping
│   ├── run_modern.js               # Modern R7RS/SRFI benchmark suite (hash tables, lazy streams, modular ADTs, symbolic rewriting, values)
│   ├── run_host_js.js              # Host JS interop and callback benchmark suite against plain JavaScript
│   ├── modern/                     # Modern idiomatic Scheme benchmark programs and multi-library ADT modules (libs/)
│   ├── host_js/                    # DOM-scene and event-loop benchmarks, each in Scheme and plain JavaScript
│   ├── tier_programs/              # Synthetic programs in the shapes of a page's code, for run_tier.js --set page
│   │   ├── events.scm              # Handlers made once by a setup procedure, then called by a stream of events
│   │   ├── messages.scm            # A model updated by messages through a dispatch table; selectors made once
│   │   └── render.scm              # A page rendered from its data a few times: many small templates
│   ├── record_progress.js          # Regenerates docs/performance_progress.md
│   ├── lib/
│   │   ├── harness.js              # A run as the REPL runs a program, the standard libraries imported, each in a registry of its own; timing
│   │   ├── fast_harness_logic.js   # Pure logic for run_fast.js: preset filtering, paired worker scheduling, adaptive early stopping
│   │   ├── counts_cache.js         # Persistent calibrated repetition count cache for run_fast.js
│   │   ├── r7rs_hasher.js          # AOT source hashing for differential zero-diff skipping
│   │   ├── fast_worker.js          # Paired A/B worker process for run_fast.js
│   │   ├── modern_worker.js        # Worker process for run_modern.js
│   │   ├── modern_env.js           # Environment helper for modern-scheme benchmarks
│   │   ├── host_js_worker.js       # Worker process for run_host_js.js
│   │   ├── benchmark_interpreter.js # The benchmark interpreter, built as a page builds one; no Node, so it runs in other engines' shells too
│   │   ├── r7rs_protocol.js        # Canonical-suite protocol, apart from any interpreter: assembling, input, result line, calibration
│   │   ├── r7rs_harness.js         # One program under this branch, in a mode: nothing compiled, interpreted, tier, up front
│   │   ├── r7rs_program_run.js     # An assembled program run as a user's, interpreted or tiered, with its checks; no Node
│   │   ├── r7rs_worker.js          # One measurement per child process, under a budget
│   │   ├── r7rs_main_worker.js     # One measurement under main's interpreter, loaded from a copy of its tree
│   │   ├── main_snapshot.js        # A branch's tree extracted once, by commit, for r7rs_main_worker.js
│   │   ├── r7rs_columns.js         # compare_r7rs.js's columns: how each configuration or Scheme builds, runs, and tells its clock
│   │   ├── r7rs_shell_columns.js   # The Schemes on JavaScript on V8, SpiderMonkey and JavaScriptCore: --columns engines
│   │   ├── js_shell_host.js        # What an engine's shell lacks of the host the programs expect: console, UTF-8, files after Node's fs, a Node to look like
│   │   ├── r7rs_browser_columns.js # The same Schemes in Chrome, Firefox and Safari: --columns browsers, browser-calibration
│   │   ├── r7rs_browser_page.js    # A run's page: a shell's print, readFile, writeFile, quit and load, and when the run has ended
│   │   ├── r7rs_browser_server.js  # Serves the runs' pages and files on the loopback address, cross-origin isolated
│   │   ├── r7rs_browser_service.js # The thread that opens each run in a fresh page, by r7rs_chrome.js, Puppeteer or safaridriver, and waits for it
│   │   ├── r7rs_chrome.js          # Chrome started as a user's is, each page opened over its protocol with nothing attached
│   │   ├── r7rs_shell_driver.mjs   # Runs one program interpreted or tiered in a shell, through r7rs_program_run.js
│   │   ├── r7rs_shell_embedded.mjs # Runs one program under BiwaScheme or LIPS in a shell, from their ES module builds
│   │   ├── r7rs_hoot_driver.mjs    # Runs one program Hoot compiled to WebAssembly, under Node or in a shell, through Hoot's runtime
│   │   ├── bundle_worker.js        # One benchmark through the page's entry, source or bundled, in a process of its own
│   │   ├── r7rs_compare.js         # Cross-implementation arithmetic: per-class ratios, medians, a saved run's records
│   │   ├── corpus_libraries.js     # The corpus's libraries and test programs, and a resolver over them and the bundle
│   │   ├── coverage.js             # Calls counted by name, the share inlined, and the test runner's environment
│   │   ├── step_counts.js          # Deterministic dispatch counting
│   │   └── progress_report.js      # Progress-document rendering
│   ├── programs/                   # Portable R7RS benchmark programs (Stage 0)
│   │   ├── manifest.js             # Sizes, expected results, categories
│   │   └── *.scm                   # fib, tak, oddeven, nqueens, ctak,
│   │                               #   contfib, btsearch, threads, threads10
│   │                               # NOTE: overfitted -- see benchmarks/r7rs/README.md
│   └── r7rs/                       # Canonical Gabriel/Gambit/Larceny suite (vendored)
│       ├── plain_js_kernels.js     # Runs the plain JavaScript versions of its programs
│       ├── plain_js/               # Those versions, faithful translations: README.md (the rules),
│       │                           #   scheme.js (pairs, symbols, a reader), one file a program
│       ├── README.md               # Provenance, protocol, sizing, blocked programs
│       ├── UPSTREAM_COMMIT         # Pinned ecraven/r7rs-benchmarks revision
│       ├── manifest.js             # Workload class, sizes, status per program
│       ├── src/*.scm               # 52 programs, verbatim, plus common.scm and upstream's preludes and
│       │                           #   postludes for Gambit, Racket, Petite Chez, Chibi and Guile; and
│       │                           #   sjscompiler.scm, ours, made by sjscompiler/make.scm; and the five
│       │                           #   modern programs (manifest suite 'modern'), benchmarks/modern/'s in the suite's form
│       ├── preludes/               # Preludes of ours, for the Schemes without one of upstream's here: BiwaScheme, LIPS, Kawa, Hoot
│       ├── sjscompiler/            # This implementation's compiler as a program of the suite
│       │   ├── make.scm            # Makes it from src/compiler/, its corpus and expected answer, and each Scheme's glue
│       │   ├── host.scm            # Stand-ins for what the compiler takes from the JavaScript host: weak tables, properties
│       │   └── driver.scm          # The benchmark around the compiler: compile the corpus, check what it generated
│       ├── glue/<program>/         # What a program needs that R7RS-small lacks, for each Scheme, inserted after its
│       │                           #   imports; and a Scheme's own prelude for it, where the column's cannot take it
│       ├── references.json         # Other people's code the glue copies from, pinned: SRFI 151's reference implementation
│       ├── fetch_references.js     # Fetches it into downloads/, which git ignores
│       └── inputs/*                # Canonical inputs and data files, verbatim; sjscompiler's corpus; the modern programs' sizes
├── experiments/                    # Throwaway prototypes, not production code
│   └── stage2a/                    # Calling-convention bake-off (see compiler_design.md)
│       ├── frontend.js             # Shared front end: Scheme subset -> normalized tree
│       ├── runtime.js              # Shared values and primitives for both backends
│       ├── backend_a.js            # Convention A: explicit frame stack + trampoline
│       ├── backend_b.js            # Convention B: native JS stack + unwind capture
│       ├── backend_b_resume.js     # Convention B's resumable twins
│       ├── stack_machine.js        # Convention A's explicit stack
│       ├── run.js / summary.js     # Correctness and timing
│       └── stack_shape.js          # What a debugger's call stack would show
├── scripts/                        # Build and audit tooling
│   ├── generate_bundled_libraries.js # Inlines .sld/.scm sources for the browser
│   ├── generate_compiled_libraries.scm # Compiles every shipped library at build time: a Scheme program, run from the CLI
│   ├── generate_compiled_compiler.scm # Compiles the compiler's own library at build time: a Scheme program
│   ├── pin_seed.scm                # Writes the pinned seed: the reader's and the expander's libraries as core forms (npm run pin:seed)
│   ├── lib/ahead.sld               # (scheme-js ahead): the build of a program compiled ahead of time (node repl.js --build)
│   ├── lib/ahead.scm               # Its procedures: top-level forms as items, where each name is bound, what is reached, refusals, the table
│   ├── lib/prebuild.sld            # (scheme-js prebuild): what those build steps share, found with -I scripts/lib
│   ├── lib/prebuild.scm            # Its procedures: the libraries' files, the forms loading runs, a library's table, reports
│   ├── lib/table-writer.sld        # (scheme-js table-writer): writes a module of prebuilt tables, one per library
│   ├── lib/table_writer.scm        # Its procedures: constants as JavaScript, entries, tables, the module
│   ├── audit_r7rs.js               # R7RS-small conformance audit
│   ├── language_balance.scm        # Lines of Scheme and JavaScript a change adds under src/ (npm run audit:languages)
│   └── r7rs_identifiers.js         # Required-identifier reference list
├── src/
│   ├── packaging/                  # Bundling and distribution logic
│   │   ├── scheme_entry.js         # Core bundle entry point; installs library tables
│   │   ├── scheme_compiler.js      # The compiler, as loadCompiler() fetches it after start-up
│   │   ├── scheme_repl_wc.js       # Web Component entry point
│   │   ├── html_adapter.js         # HTML script tag adapter
│   │   ├── ahead_bundle.js         # A program compiled ahead of time and its runtime as one ES module, with rollup (node repl.js --build), and its source map
│   │   ├── bundled_libraries.js    # GENERATED: library sources, for the browser
│   │   ├── compiler_sources.js     # GENERATED: the compiler library's sources
│   │   ├── compiled_libraries.js   # GENERATED: each shipped library, compiled; its other forms as core forms and its define-library form, as JSON
│   │   ├── compiled_libraries.js.map # GENERATED: its source map, placing its code in the libraries' Scheme, ignore-listed
│   │   ├── compiled_compiler.js    # GENERATED: the compiler's library, compiled
│   │   ├── compiled_compiler.js.map # GENERATED: its source map, placing its code in the compiler's Scheme
│   │   └── pinned_seed.js          # GENERATED on purpose, not by the build: what the seed reads and expands with when its tables are stale
│   │
│   └── core/                       # The Core (JS Interpreter + Scheme subset)
│       ├── interpreter/            # JavaScript Interpreter
│       │   ├── index.js            # EXPORT: createInterpreter()
│       │   ├── interpreter.js      # Trampoline execution loop
│       │   ├── stepables.js        # Barrel file (re-exports all stepables)
│       │   ├── stepables_base.js   # Base class + register constants
│       │   ├── ast_nodes.js        # AST node classes (Literal, If, Lambda...)
│       │   ├── frames.js           # Continuation frame classes, incl. CompiledFrame
│       │   ├── unwind.js           # Capturing a continuation across compiled code, and moving deep compiled frames to the heap, through nested runs; the driver that finishes compiled code's captures itself; the winds and handlers a program compiled ahead of time keeps, travelling the winds as a continuation is invoked, and handing a handler what JavaScript throws; the stack's record compiled code reads, of its room and of whether a call answered with more than a value; escapes to a region saved to the heap, found by its token
│       │   ├── stack_capacity.js   # How much of the JavaScript stack compiled frames may take, measured on the engine as the runtime loads
│       │   ├── ast.js              # Legacy barrel file
│       │   ├── frame_registry.js   # Frame factory functions
│       │   ├── winders.js          # Dynamic-wind utilities
│       │   ├── environment.js      # Environment: frames of maps, and a procedure's or a letrec's frame of slots (LocalFrame) laid out by its FrameShape
│       │   ├── primitive_bindings.js # Whether a primitive's name was ever rebound
│       │   ├── errors.js           # SchemeError class
│       │   ├── values.js           # Closure, Continuation, TailCall (made by pendingCall), Values; calling a procedure with Scheme values
│       │   ├── cons.js             # Cons cells + list utilities
│       │   ├── symbol.js           # Symbol interning
│       │   ├── reader.js           # Re-exports reader/: parse, the number parser
│       │   ├── expression_utils.js # The REPLs' doors into the reader: complete or not, the delimiting parentheses, their match
│       │   ├── printer.js          # prettyPrint: the REPLs' door into the printer (printer.scm), a value as they show it
│       │   ├── reader/             # The reader's door, and the number parser; the reader is (scheme-js reader)
│       │   │   ├── index.js        # parse(): the door into (scheme-js reader), on the library system's interpreter
│       │   │   └── number_parser.js # Number syntax with R7RS prefixes: string->number's core
│       │   ├── expand.js           # The door into (scheme-js expander): analyze(), a form into the evaluator's node
│       │   ├── assembler.js        # A core form into the evaluator's nodes; local references as a frame's depth and slot
│       │   ├── syntax_object.js    # SyntaxObject, the identifier; scopes; datum walks marking scopes; ScopeBindingRegistry
│       │   ├── macro_registry.js   # The macros defined by name for the process
│       │   ├── type_check.js       # Type checking utilities for primitives
│       │   ├── number_representation.js # How a number is held -- exact integers as numbers or BigInts, inexact integers boxed (Flonum) -- and the arithmetic on numbers held so
│       │   ├── library_loader.js   # Loading, defining and importing libraries, through the Scheme + barrel (re-exports)
│       │   ├── library_registry.js # The library system's door from JavaScript: the current registry, the API
│       │   ├── source_texts.js     # The text of an inline script, kept for the source maps of what is compiled from it
│       │   └── library_seed.js     # Loads the library system at first use, on an interpreter of its own, compiled
│       ├── primitives/             # Native procedures (+, cons, etc.)
│       │   ├── index.js            # Creates global environment
│       │   ├── math.js             # Arithmetic and numeric operations
│       │   ├── list.js             # List operations (cons, car, cdr, etc.)
│       │   ├── string.js           # String operations
│       │   ├── string_class.js     # SchemeString: a string that may be changed, holding a JS string until it is
│       │   ├── vector.js           # Vector operations
│       │   ├── control.js          # map, call/cc, eval, dynamic-wind
│       │   ├── apply.js            # apply, procedure? and %values->list, which compiled code needs without the interpreter
│       │   ├── char.js             # Character predicates and operations
│       │   ├── complex.js          # Complex number support
│       │   ├── rational.js         # Rational number support
│       │   ├── process_context.js  # exit, command-line, etc.
│       │   ├── time.js             # current-second, current-jiffy
│       │   ├── bytevector.js       # Bytevector operations (R7RS §6.9)
│       │   ├── class.js            # define-class support
│       │   ├── winds.js            # %winds, %set-winds!: the winds the runtime keeps, which (scheme-js winds) reads and sets
│       │   ├── handlers.js         # %handlers, %set-handlers!, %set-error-raiser!: the handlers the runtime keeps, which (scheme-js handlers) reads and sets
│       │   ├── io/                 # Port system and I/O primitives
│       │   │   ├── index.js        # Barrel export
│       │   │   ├── ports.js        # Port base classes
│       │   │   ├── primitives.js   # Scheme binding definitions: the port primitives, with `features` and `%read`, which reach the library system and the reader
│       │   │   ├── port_primitives.js # The port primitives, which compiled code running with no interpreter needs too
│       │   │   ├── file_port.js    # File ports
│       │   │   ├── string_port.js  # String ports
│       │   │   ├── stdin_port.js   # The port over standard input (Node.js), read synchronously
│       │   │   ├── stdout_port.js  # The ports over standard output and error (Node.js), written synchronously
│       │   │   ├── console_port.js # Console ports
│       │   │   ├── bytevector_port.js # Bytevector ports
│       │   │   ├── printer.js      # The printer's door: its text for JavaScript (writeString, the REPLs'), and what only JavaScript can say of a value
│       │   │   └── printer_primitives.js # What only JavaScript can say of a value, for the printer's Scheme, without the doors
│       │   ├── eq.js               # Equality predicates (eq?, eqv?, boolean=?)
│       │   ├── record.js           # define-record-type support, and a record's type and fields for Scheme that looks inside any record
│       │   ├── exception.js        # Handlers: what the interpreter performs
│       │   ├── raise.js            # raise, raise-continuable and error: pending raises, without the interpreter; %raise-unhandled, a raise no Scheme handler takes
│       │   ├── error_object.js     # What an error object is: error-object? and the rest, without the interpreter
│       │   ├── interop.js          # JavaScript interop utilities
│       │   ├── async.js            # Async primitives (delay-resolve, etc.)
│       │   ├── library.js          # What the library system needs of the host: resolver, reader, environments, keyword tables
│       │   ├── reader_support.js   # What (scheme-js reader) needs: read errors, literal strings, the datum-label note, whole-text scans
│       │   ├── expander_support.js # What (scheme-js expander) needs: identifiers, scopes, the keyword tables, a procedural macro's evaluation
│       │   └── gc.js               # GC-related utilities
│       │
│       └── scheme/                 # Core Scheme subset (base library)
│           ├── base.sld            # (scheme base) library declaration
│           ├── core.sld            # (scheme core) library declaration
│           ├── control.sld         # (scheme control) library declaration
│           ├── cxr.sld             # (scheme cxr) library declaration
│           ├── char.sld            # (scheme char) library declaration
│           ├── write.sld           # (scheme write) library declaration
│           ├── read.sld            # (scheme read) library declaration
│           ├── file.sld            # (scheme file) library declaration
│           ├── repl.sld            # (scheme repl) library declaration
│           ├── complex.sld         # (scheme complex) library declaration
│           ├── inexact.sld         # (scheme inexact) library declaration
│           ├── eval.sld            # (scheme eval) library declaration
│           ├── lazy.sld            # (scheme lazy) library declaration
│           ├── process-context.sld # (scheme process-context)
│           ├── time.sld            # (scheme time) library declaration
│           ├── macros.scm          # Core macros: and, let, letrec, cond; syntax-error, include, include-ci
│           ├── equality.scm        # Deep equality: equal?
│           ├── cxr.scm             # All 28 cxr accessors
│           ├── numbers.scm         # Variadic comparisons, predicates, min/max
│           ├── list.scm            # map, for-each, memq, assq, length, etc.
│           ├── library-system.sld  # (scheme-js library-system): the library system
│           ├── library_system.scm  # define-library, import sets, cond-expand, registries, loading, importing, the process's libraries, closures run compiled for a debugger
│           ├── debugger.sld        # (scheme-js debugger): the debugger's logic, loaded beside the library system
│           ├── debugger.scm        # breakpoints, the calls a program is in, stepping, exceptions, the REPL's commands
│           ├── reader.sld          # (scheme-js reader): text into data, with spans
│           ├── reader.scm          # a character-level recursive descent; dot notation, object literals, directives, datum labels
│           ├── expander.sld        # (scheme-js expander): forms into core forms, which it lists
│           ├── expander.scm        # environments, keywords, the special forms, bodies, quasiquote, define-syntax and define-macro
│           ├── syntax_rules.scm    # syntax-rules: each clause compiled at its first use into a matcher and a transcriber; hygiene by marks
│           ├── explicit_renaming.scm # er-macro-transformer: rename and compare; define-macro is one
│           ├── special-forms.sld   # (scheme-js special-forms): the special forms, as keywords a library imports
│           ├── control.scm         # when, unless, or, let*, do, case, guard
│           ├── parameter.scm       # make-parameter, parameterize
│           ├── winds.sld           # (scheme-js winds): dynamic-wind for a program compiled ahead of time
│           ├── winds.scm           # dynamic-wind over the runtime's list of winds
│           ├── handlers.sld        # (scheme-js handlers): with-exception-handler, raise, raise-continuable for a program compiled ahead of time
│           ├── handlers.scm        # the handlers over the runtime's list of them
│           ├── ports.scm           # The current ports, reading and writing them, call-with-port, the file procedures
│           ├── printer.scm         # write, display, write-shared, write-simple: a datum's text, datum labels; the REPLs' text
│           └── repl.scm            # REPL utilities
│
│   └── compiler/              # Scheme -> JavaScript compiler tier (Stage 2b)
│      ├── index.js           # EXPORT: tryCompileDefinition(), tryCompileExpression(), compileProgram(); hands each to driver.scm
│      ├── compiler.sld       # (scheme-js compiler): its imports, files and entry points
│      ├── cp0.scm            # Calls rewritten as their callee's code, where the globals are known: library procedures (cxr, map, filter, fold and others given a lambda), and the unit's own small procedures
│      ├── escape.scm         # Which `call/cc`s are used only to escape, compiled as regions an escape returns to rather than as captures
│      ├── ir.scm             # Analyzed AST -> IR, in Scheme
│      ├── emit.scm           # IR -> JavaScript, in Scheme: both forms of a procedure, the resumable one made when first needed where the tier compiles
│      ├── complex.scm        # Loops on inexact complex numbers: a loop's complex variable, used only for its parts and in +, - and * with another, rewritten as two raw doubles for the loop's copy on raw doubles
│      ├── writes.scm         # Loops that write vectors: a loop's body rewritten for its copy on raw doubles, each element it computes with read as a double before the iteration's first write, reads moved above writes only where their indices differ, tested on entry
│      ├── raw.scm            # Procedures on raw doubles: a procedure that only computes, on inexact reals, given a second entry whose inexact values are JavaScript numbers, called by its fast form and by other such entries
│      ├── lift.scm           # Which nested procedures are emitted once, at top level
│      ├── liveness.scm       # Which locals a suspended frame saves: over the fast form's structured statements, and over the resumable form's blocks
│      ├── sourcemap.scm      # Source maps: each line of generated code to the Scheme it came from, and the scopes' encoding
│      ├── scopes.scm         # Source map scopes, for DevTools: the Scheme's scopes and variables, and what reads each in the generated code
│      ├── inline.scm         # Inline expansions for primitives, tower-faithful
│      ├── driver.scm         # What to compile, and each reason not: definitions, expressions, closures, environments, programs
│      ├── safety.scm         # The opt-in rule declining what a capture could unwind through
│      ├── tier.scm           # A program's own code compiled as it runs: when, installing it, switching re-entered ones back
│      ├── host.js            # (scheme-js compiler host): new Function, the interpreter's structures, weak tables
│      ├── ahead.js           # Running a program compiled ahead of time: the primitives it carries, its units' environments, its items
│      ├── build_host.js      # (scheme-js compiler build), the CLI's only: private registries, loading, expanding a library or a program, installing generated code
│      ├── lowering.js        # Door into the compiler's Scheme: starts its library, hands out its entry points
│      ├── prebuilt.js        # Installing each library's code compiled at build time, fingerprinted; restoring it, its data decoded from JSON
│      ├── tiering.js         # Attaching the tier: makes its record, whose Scheme procedures the interpreter calls
│      ├── runtime.js         # Settling what a call answers with, stack room and flush, global cells, vector helpers, non-procedure report, procedure marking, the call that makes a resumable form late
│      └── runtime_object.js  # The runtime as generated code is given it: a copy, which V8 reads fast where a bundler's namespace it does not
│
│   └── debug/                  # The debugger's doors and backends; its logic is (scheme-js debugger)
│      ├── index.js            # Barrel export
│      ├── scheme_debug_runtime.js # The evaluator's hooks, each a call into (scheme-js debugger); the paused run's promise
│      ├── debug_backend.js    # Abstract backend interface
│      ├── repl_debug_backend.js # REPL-specific backend adapter
│      ├── repl_debug_commands.js # Hands :commands, and any line while paused, to the Scheme; evaluates :eval in a frame
│      └── instrumentation.js  # Deterministic evaluator step counting
│
│   └── extras/                     # Extension libraries (non-R7RS)
│       ├── primitives/             # JavaScript primitives for extensions
│       │   ├── interop.js          # JS interop: js-eval, js-ref, js-set!
│       │   ├── promise.js          # Promise interop primitives
│       │   ├── hash_table.js       # Map-backed store under SRFI 125; native hash functions
│       │   ├── devtools.js         # DevTools' custom formatter: registering it, the paused frame, JsonML; a procedure's and a record's reflection
│       │   └── bitwise.js          # the operators under SRFI 151: on numbers to 2^53, BigInt past it
│       └── scheme/                 # Scheme library files
│           ├── procedural-macros.sld # (scheme-js procedural-macros): er-macro-transformer, define-macro
│           ├── promise.sld         # (scheme-js promise) library declaration
│           ├── promise.scm         # Promise utilities and macros
│           ├── devtools.sld        # (scheme-js devtools): DevTools draws Scheme's values as Scheme
│           ├── devtools.scm        # Its formatter: which values are Scheme's to draw, by where the program is paused; headers and bodies
│           ├── 125.sld             # (srfi 125) hash tables
│           ├── hash_table.scm      # SRFI 125 implementation
│           ├── 128.sld             # (srfi 128) comparators
│           ├── comparator.scm      # SRFI 128 implementation
│           ├── 1.sld               # (srfi 1) lists
│           ├── list_lib.scm        # SRFI 1 implementation; the compiler imports (srfi 1)
│           ├── 2.sld               # (srfi 2) and-let*
│           ├── and_let.scm         # SRFI 2 implementation (syntax-rules)
│           ├── 26.sld              # (srfi 26) cut and cute
│           ├── cut.scm             # SRFI 26 implementation (syntax-rules)
│           ├── 133.sld             # (srfi 133) vectors
│           ├── vector_lib.scm      # SRFI 133 implementation
│           ├── 151.sld             # (srfi 151) bitwise operations
│           ├── bitwise.scm         # SRFI 151 implementation; the compiler's liveness sets are its bits
│           ├── 152.sld             # (srfi 152) strings
│           ├── string_lib.scm      # SRFI 152 implementation; the compiler imports (srfi 152)
│           ├── 241.sld             # (srfi 241) match pattern matcher
│           └── match.scm           # SRFI 241 implementation (er-macro-transformer)
│
│   ├── harness/                    # Test infrastructure
│   │   ├── helpers.js              # Test utilities (run, assert, createTestLogger)
│   │   ├── runner.js               # Test runner logic
│   │   ├── standard_library.js     # The standard library interpreted at top level
│   │   ├── cli_process.js          # Runs `repl.js` in a child process, for the CLI's tests
│   │   ├── page_libraries.js       # Libraries loaded as a page loads them, shipped ones restored from their tables: for run_tier.js, the tiered tests, the compiled conformance run
│   │   ├── compiler_failures.js    # The compiler's own failures, taken for the suite, the canonical harness and run_tier.js to fail on
│   │   └── scheme_test.scm         # Scheme test harness
│   │
│   ├── test_manifest.js            # Central registry of all test files
│   ├── run_all.js                  # Node.js test runner entry (Unit + Functional)
│   ├── run_scheme_tests.js         # Node.js Scheme test runner CLI
│   ├── run_scheme_tests_lib.js     # Shared Scheme test runner logic
│   ├── run_compiler_scheme_tests_lib.js # Runs compiler/ tests in the compiler library's environment
│   ├── run_tiered_scheme_tests_lib.js # Runs tiers/ tests twice, set up as a page is, libraries restored: program interpreted, then compiled by the tier
│   ├── compiler/                   # Scheme tests of the compiler's own Scheme
│   ├── tiers/                      # Scheme tests whose code runs in both tiers: JavaScript calling Scheme, when the tier compiles, arity errors, continuations
│   ├── test_bundle.js              # Integration tests for bundled artifact
│   ├── test_script.scm             # Scheme script test for HTML adapter
│   │
│   ├── core/                       # Tests for src/core/
│   │   ├── interpreter/            # Tests for interpreter modules
│   │   │   ├── unit_tests.js
│   │   │   ├── reader/             # Reader submodule tests
│   │   │   ├── reader_tests.js
│   │   │   ├── expression_utils_tests.js # The browser REPL's input: complete or not, matching parentheses
│   │   │   ├── nodes_tests.js      # AST node behavior tests
│   │   │   ├── frames_tests.js     # Continuation frame tests
│   │   │   ├── primitives_tests.js
│   │   │   ├── winders_tests.js
│   │   │   ├── syntax_object_tests.js # Hygiene and scope tests
│   │   │   ├── data_tests.js
│   │   │   ├── error_tests.js
│   │   │   ├── interpreter_tests.js # Top-level interpreter logic
│   │   │   └── state_isolation_tests.js # Multi-context isolation tests
│   │   │
│   │   ├── primitives/             # Tests for primitives
│   │   │   └── io/                 # I/O unit tests
│   │   │       ├── string_port_tests.js
│   │   │       ├── file_port_tests.js
│   │   │       ├── stdin_port_tests.js # Reads split across characters and line endings; waiting for input
│   │   │       ├── stdout_port_tests.js # When a buffered write reaches its descriptor; waiting for room in a pipe
│   │   │       ├── console_port_tests.js
│   │   │       ├── bytevector_port_tests.js
│   │   │       └── printer_tests.js
│   │   │
│   │   └── scheme/                 # Scheme-based tests
│   │       ├── test.scm            # Scheme test harness
│   │       ├── primitive_tests.scm # Core primitives
│   │       ├── boot_tests.scm      # Environment bootstrap
│   │       ├── tco_tests.scm       # Tail call optimization
│   │       ├── dynamic_wind_tests.scm
│   │       ├── exception_tests.scm
│   │       ├── hygiene_tests.scm    # Basic hygiene
│   │       ├── macro_hygiene_tests.scm # Advanced hygiene suite
│   │       ├── library_macro_tests.scm # A library's macros reach its own bindings; libraries' macros of one name kept apart
│   │       ├── closed_world_tests.scm # A library, or a program with imports, may not assign what it imports
│   │       ├── keyword_rename_tests.scm # Syntactic keywords renamed and prefixed on import and export
│   │       ├── syntax_rules_vector_tests.scm # Vector patterns and templates
│   │       ├── syntax_rules_compiled_tests.scm # Compiled syntax-rules clauses: every pattern and template shape, the errors, a procedure's locals in one frame
│   │       ├── datum_label_literal_tests.scm # Shared and circular literals through macros; equal? on cycles
│   │       ├── parameter_tests.scm
│   │       ├── number_tests.scm     # Numeric tower (r7rs)
│   │       ├── list_tests.scm       # List library (r7rs)
│   │       ├── record_tests.scm     # Record types
│   │       ├── eval_tests.scm       # eval and environment
│   │       ├── repl_tests.scm
│   │       ├── cond_expand_tests.scm # cond-expand expression tests
│   │       └── compliance/         # R7RS conformance tests
│   │           ├── compliance_suite.js     # Runs a suite, library interpreted or compiled
│   │           ├── compliance_tests.js     # Both suites, both configurations, in npm test
│   │           ├── compliance_cli.js       # Command-line runs (--compiled, file filters)
│   │           ├── run_chibi_tests.js      # Node.js runner for Chibi
│   │           ├── run_chapter_tests.js    # Node.js runner for chapters
│   │           ├── chibi_ui.html           # Browser UI for Chibi suite (?compiled)
│   │           ├── chapter_ui.html         # Browser UI for chapter tests (?compiled)
│   │           ├── chapter_3.scm           # Basic concepts tests
│   │           ├── chapter_4.scm           # Expressions tests
│   │           ├── chapter_5.scm           # Program structure tests
│   │           ├── chapter_6.scm           # Standard procedures tests
│   │           └── chibi_revised/          # Chibi's tests by section, as Chibi wrote them; test-equal.scm gives Chibi's test forms
│   │               └── sections/           # Individual section files
│   │
│   ├── devtools/                   # Debugging Scheme and JavaScript together in DevTools, by driving its own front end in a headless Chrome (Node only, through Puppeteer)
│   │   ├── devtools_driver.js      # What the tests ask of DevTools' front end: breakpoints in a source, steps, where a pause is shown, the locals it lists, the scopes it resolves from a map, what is ignore-listed
│   │   ├── stepping_tests.js       # Stepping between Scheme and JavaScript, never pausing in the system's code, and through code that calls nothing; every procedure compiled before its first call, by the page's URL or the console: over the modules, and over a bundle built for it
│   │   └── fixtures/               # A page whose Scheme and JavaScript call each other, Scheme whose lines call nothing, a page whose Scheme is in its own scripts, and a program built ahead of time
│   │
│   ├── fuzz/                       # Differential fuzzer: generated programs, both tiers
│   │   ├── program_generator.scm       # Builds a program, and what to compile, from a seed
│   │   ├── fuzz_harness.js             # Runs a program interpreted and compiled
│   │   ├── differential_fuzz_tests.js  # 120 fixed seeds, in npm test
│   │   └── run_fuzz.js                 # Longer runs from the command line
│   │
│   ├── functional/                 # Cross-cutting integration tests
│   │   ├── core_tests.js
│   │   ├── interop_tests.js
│   │   ├── macro_tests.js
│   │   ├── hygiene_tests.js
│   │   ├── io_tests.js
│   │   ├── cli_stdin_tests.js      # `node repl.js` programs reading piped input; the REPL unaffected
│   │   ├── cli_stdout_tests.js     # What they write: when, in what order, and to which stream
│   │   ├── cli_repl_input_tests.js # The interactive REPL continuing an expression over lines
│   │   ├── cli_repl_debug_tests.js # The interactive REPL paused, then resumed or aborted, and answering after
│   │   ├── cli_debug_system_tests.js # `--debug-system`: breakpoints and steps in the shipped libraries and the compiler
│   │   ├── cli_build_tests.js      # What a build step run from the CLI is given: -I, the compiler's library, the build's doors
│   │   ├── string_tests.js
│   │   ├── string_interop_tests.js # Mutable strings at the JavaScript boundary, both tiers
│   │   ├── vector_tests.js
│   │   ├── char_tests.js
│   │   ├── tiering_tests.js        # When the tier compiles a program's procedures, and what it leaves
│   │   ├── tiered_interop_tests.js # The interop suites the tier compiles code from, again with it attached
│   │   ├── capture_policy_tests.js # Captures compiled; re-entered procedures switched back to closures
│   │   ├── native_unwind_tests.js  # Which unwinds the driver finishes, which it takes by a jump, which go to the interpreter
│   │   ├── runtime_separation_tests.js # What compiled code needs as it runs, bundled with none of the interpreter or library system (Node only)
│   │   ├── ahead_program_tests.js  # Programs built ahead of time with the CLI and run with no interpreter, and those refused (Node only)
│   │   ├── web_repl_debug_tests.js # The browser REPL typed at while a program is paused (browser only)
│   │   └── ...
│   │
│   ├── integration/                # Library system tests
│   │   ├── library_loader_tests.js
│   │   └── cond_expand_library_tests.js # cond-expand in libraries
│   │
│   └── unit/                       # Unit tests of tools around the interpreter
│       ├── repl_debug_commands_tests.js # The REPLs' debug commands
│       ├── repl_parens_tests.js    # The browser REPL colouring and indenting by delimiter parentheses
│       ├── r7rs_compare_tests.js   # The benchmark harness's arithmetic
│       ├── r7rs_protocol_tests.js  # Assembling the canonical suite's runs for each Scheme, glue included (Node only)
│       ├── sjscompiler_tests.js    # The suite's program made of the compiler is current, with glue for every column (Node only)
│       ├── summarize_profile_tests.js # The profile summary's window and an ahead build's units (Node only)
│       ├── record_code_tests.js    # Each record type's procedures made from text, and the same without code generation
│       └── page_libraries_tests.js # Loading libraries as a page does: restored, stale, not shipped
│
├── docs/
│   ├── core-interpreter-implementation.md               # Execution model details
│   ├── Interoperability.md         # JS/Scheme interop design
│   ├── hygeine.md                  # Macro hygiene notes
│   ├── macro_debugging.md          # Macro troubleshooting guide
│   ├── architecture.md             # High-level architecture
│   ├── corpus_decline_results.md   # Why the compiler tier declines procedures in real R7RS code
│   ├── REFERENCES.md               # Academic references
│   └── research/                   # Material for articles and papers on the compiler: ideas, novelty, influences, related work, verified bibliography (references.bib), method, results; sources/ holds the evidence
│
└── web/
    ├── ui.html                     # Browser REPL + test runner
    ├── main.js                     # Browser entry point
    └── repl.js                     # REPL UI logic; colours and indents by the reader's delimiter parentheses
```

### Key Principles

1. **Two-Tier Model**: JavaScript provides the core; Scheme provides libraries.
2. **`src/core/`**: Everything needed to run basic Scheme (JS interpreter + core Scheme subset).
3. **`src/lib/`**: (Future) Additional R7RS libraries built on-top of the core.
4. **Tests mirror source**: `tests/core/` tests `src/core/`.
5. **Split Stepables**: AST nodes in `ast_nodes.js`, frames in `frames.js`, shared base in `stepables_base.js`.
6. **The library system is Scheme**: `(scheme-js library-system)` parses libraries, keeps the registries, loads and imports libraries, and keeps the closures run compiled for a debugger to run as themselves. Its seed (`library_seed.js`) loads it, with `(scheme core)` and `(scheme control)`, from the bundled sources onto an interpreter of its own, apart from every program, installing their prebuilt tables so that it runs compiled; `library_registry.js` and `library_loader.js` are the JavaScript API, which calls it; `primitives/library.js` is what it needs of the host. A library's environment, and one `environment` makes, holds its imports and nothing else (R7RS 5.6.1): it has no parent (`makeScopedEnvironment` in `primitives/library.js`), the primitives reach it through `(scheme primitives)`, which exports every one, and a macro is found by name only where something imported it. A name bound nowhere still falls back to JavaScript's globals, as it does in a program. A program -- a CLI file, `-e` code, a page's script -- that begins with `import` declarations runs in such an environment too: the CLI and the page start-up ask `programEnvironment` (`library_loader.js`), which takes the program apart with the library system's `program-parts`, for the environment and the forms to run there, and run each with `runProgramForm`, under the environment's scope. A program with none runs in the interaction environment, which sees everything. The library system reads every library's files with the reader, `(scheme-js reader)`, and expands every form with the expander, `(scheme-js expander)`, both of which the seed loads before it; a library whose prebuilt table is current is loaded with no file read and no form expanded, the table holding its `define-library` form and its top-level forms as compiled procedures and core forms -- a macro's definition as one that binds it pending, its transformer made the first time it is used -- and the seed reads and expands its own libraries, when their tables are stale, with the pinned seed (`src/packaging/pinned_seed.js`), the reader's and the expander's libraries as core forms.

   **The process's libraries.** A shipped library restored from its table, from the text the table was built from, is the process's (`process-library` in `library_system.scm`): made once, in the seed's environment, on its interpreter, and registered by every registry that shares -- the program's (`currentLibraryRegistry`), the compiler's private one, and a harness's that stands for a page's (`withPrivateLibraries` with `share`). Each of its procedures then has one closure, which V8 specializes its optimized code to. The seed's own libraries, restored, are the first of them. A registry's own are a library loaded from source (edited, defined by a program, or other text under a shipped name), one restored from another table (the compiler's own library), one that imports either, and one that chooses a primitive answering for the interpreter that made it -- `(scheme repl)`, `(scheme eval)` -- and what imports that. Shared libraries share their state: one dynamic environment, the current ports, record types; a program's redefinition of an imported name is a binding of its own, which the library never reads. Their procedures are the seed's interpreter's, but one that compiled code or JavaScript calls as a procedure, while a program's run is in progress, runs on the program's interpreter, as it did when each program made its own (`joinsRunInProgress` and `callHost` in `interpreter.js`): so a continuation the program took, invoked from inside it, is taken by the program's run, and the program's debugger sees what it calls. The system's own calls into its Scheme stay on the seed's interpreter; one made during a program's run is nested in it (`nestedInAnother`).
7. **The expander is Scheme**: `(scheme-js expander)` turns a form into a core form, a tagged list `expander.sld` lists, which `assembler.js` turns into the evaluator's nodes; `expand.js` is the door, `analyze`. It is one of the library system's seed libraries, loaded on its interpreter, and reaches the tables a form's meaning depends on -- scopes, the keywords bound in each library and at the top level, the macros defined for the process -- through `primitives/expander_support.js`, as the library system does. Its `syntax-rules` is `syntax_rules.scm`; identifiers are `SyntaxObject`s (`syntax_object.js`), a value representation.
8. **Minimal Bootstrap**: Scheme libraries define what's needed to load `(scheme base)`.
9. **Self-hosting where it pays**: the compiler's lowering pass is Scheme, and the
   interpreter is what bootstraps it — so the tier's own performance is the
   project's performance, and no second language is needed to build the first.

## Related Documentation

- [core-interpreter-implementation.md](core-interpreter-implementation.md) — Execution model details
- [hygiene.md](hygiene.md) — Macro hygiene algorithm (pure marks)
- [macro_debugging.md](macro_debugging.md) — Troubleshooting common macro issues
- [ROADMAP.md](../ROADMAP.md) — Implementation progress
