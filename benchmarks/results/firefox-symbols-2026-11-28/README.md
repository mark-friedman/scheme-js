# Firefox's native frames named, 2026-11-28

Task 150's last gap: programs that make many closures and pairs, built ahead of time, take 2.0-4.0
times Chrome's time in Firefox. The profiles of 2026-11-27 (`../firefox-profiles-2026-11-27/`) put
Firefox's excess in the first lines of procedures that make a closure, and left its native frames
as addresses. Here they are named, from Mozilla's Breakpad symbol file for the XUL of the very
Firefox profiled (160.0.1, macOS arm64), fetched from its symbol server by the debug ID the
profile gives XUL (`fetch_symbols.sh`; 171 MB compressed, not committed). Commit `c33e1f5`, Chrome
158, an Apple M1 Pro.

## What the prologues were doing

`deriv` built ahead of time, 2,000,000 iterations, profiled in Firefox at 1 ms:

| innermost JavaScript frame | samples | in native code above it |
|---|---|---|
| `$mk$fn16` (`map`'s loop, made for each list) | 463 | 70%: `ArgumentsObject::finishInlineForIonPure`, `finishPure<CopyInlinedArgs>`, `CopyInlinedArgs::copyActualArgs`, `MaybeForwardToCallObject`, `NativeObject::growSlotsPure` |

Not the environment the closure captures, as guessed, but an `arguments` object, made on every
call. Every compiled procedure begins by testing how many arguments it was given,
`if (arguments.length !== 1) R.wrongArity(...)`, and SpiderMonkey makes the object for it, inlined
or not; V8 never does. And the program ran sloppy: built ahead of time it is an ES module, strict,
but the shells and browsers of the comparison load it as a classic script, as a page's `<script>`
without `type="module"` does, where `arguments` is aliased to the parameters and dearer still
(`MaybeForwardToCallObject`). The tier's code has been strict since its frames outgrew their stack
room in sloppy code (`instantiate` in `src/compiler/host.js`), and the libraries' tables are
modules; only the program built ahead of time, loaded as a script, was not.

## The arity test, in isolation

`arity.js`: `map`'s loop over a list of eight, the closure made afresh for each list, each form of
the test in a process of its own, the median of three, ns a list; the script is sloppy but for the
form marked strict:

| form | SpiderMonkey | V8 | JavaScriptCore |
|---|---|---|---|
| `arguments.length` tested and passed on (as compiled) | 115.7 | 61.1 | 45.6 |
| the same, strict (as the tier compiles) | 103.7 | 61.1 | 45.3 |
| `arguments.length` read once into a constant | 116.5 | 61.3 | 45.5 |
| `arguments.length` tested, not passed on | 115.8 | 61.1 | 45.7 |
| a rest parameter for any beyond, `arguments.length` read only when the parameter is undefined | 113.9 | 60.9 | 45.5 |
| a rest parameter for any beyond, too few not caught | 86.5 | 61.3 | 44.9 |
| every argument in a rest parameter, its length tested | 89.4 | 61.3 | 47.4 |
| the last parameter and any after it in a rest parameter | 89.7 | 61.2 | 47.3 |
| the count passed in a variable every caller sets | 88.8 | 62.9 | 45.0 |
| no test | 82.4 | 61.4 | 45.3 |

Any mention of `arguments` costs SpiderMonkey, even on a path never taken. A rest parameter
recovers most of it there, level on V8 in isolation and 4% dearer on JavaScriptCore.

## In whole programs

The five programs of the gap built ahead of time, then rewritten by hand: with the directive
`'use strict';` at the top, and that with each procedure of fixed arity taking its last parameter
in a rest parameter (`function (a, ...$last)`, its length tested). Seconds, each the same in two
runs within 2%:

| program | Chrome: as built / strict / strict, rest | Firefox: as built / strict / strict, rest |
|---|---|---|
| `deriv`, 2,000,000 | 1.31 / 1.25 / 1.25 | 3.70 / 3.51 / 3.14 |
| `graphs`, 600 | 1.51 / 1.37 / 1.42 | 5.35 / 4.55 / 3.90 |
| `lattice`, 35,000 | 1.40 / 1.33 / 1.35 | 4.20 / 3.54 / 2.97 |
| `maze`, 5,000 | 1.43 / 1.39 / 1.40 | 3.50 / 3.46 / 3.51 |
| `cpstak`, 1,000 | 1.28 / 1.24 / did not finish | 5.03 / 3.71 / 2.95 |

- **Strict: taken.** Faster in both browsers, 1.03-1.10 times in Chrome and 1.01-1.36 in Firefox. A
  build now opens with the directive (`banner` in `src/packaging/ahead_bundle.js`), so it is strict
  however it is loaded; as a module, as a user runs it with `node` or `<script type="module">`, it
  is what it was, byte for byte but that line, and its source map the same, a line later.
- **The rest parameter: not taken.** Firefox 1.12-1.26 times faster again on four of the five, but
  Chrome 1.00-1.04 slower (`graphs`), and `cpstak` in Chrome ran for five minutes without finishing,
  where every other build ran it in 1.3 s; not diagnosed, but sloppy `arguments` once made frames
  larger than the stack room each procedure reserves, and a rest array may do the same. Under the
  rule that V8 decides, a cost in Chrome beyond the noise does not land.

Without the test at all (sloppy, the checks deleted), `deriv` in Firefox is 3.04 s, so strict it
still takes 1.15 times as long as with no test, and `arguments`, in any form that reads it, is that
cost.
What would remove it without a rest array is the caller passing the count, as Gambit's JavaScript
does: every call of a procedure's raw entry, from compiled code and from every path of the runtime
and the interpreter that makes one, setting it. In isolation that is 88.8 ns on SpiderMonkey and
3% dearer on V8 (62.9 ns against 61.4).

## Files

- `fetch_symbols.sh`: fetches the symbol file, `zsh fetch_symbols.sh <dir>`, and checks its hash.
- `native_frames.mjs`: a Gecko profile's busiest thread with its native frames named from the
  symbol file, `node native_frames.mjs <profile.json> <XUL.sym.gz> [top N]`: leaf frames, native
  functions anywhere on the stack, and what runs above each busy JavaScript function.
- `arity.js`: the forms of the arity test, `sm arity.js <form>`, `node arity.js <form>`,
  `jsc arity.js -- <form>`.
- The builds and the profiles were made with `../firefox-profiles-2026-11-27/build.mjs` and
  `profile_page.mjs`.
