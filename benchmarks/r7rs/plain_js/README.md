# The suite's programs in plain JavaScript

Each file here is one program of `../src/` translated faithfully into plain JavaScript: the same
algorithm on the same data, as a JavaScript programmer would write it. `../plain_js_kernels.js` runs
them as the `plain-js` column of `benchmarks/compare_r7rs.js`.

## What they measure

How far each configuration of ours is from the same program written in JavaScript, on the same
engine. Against a native compiler, part of the gap is the engine's own: a JavaScript frame, an
object's header, an engine's checks. A faithful translation pays those too, so the gap to it is
what our compiling costs and what Scheme's semantics cost that JavaScript's skip -- integers that
grow past 2^53, exactness, the numeric tower, safe primitives, proper tail calls, continuations.

It is not what a JavaScript programmer would write from scratch: one would use arrays where the
Scheme uses lists, and that measures something else. Where the two differ, a translation keeps the
Scheme's data.

## The rules

**Procedures.** Every procedure of the Scheme program is a JavaScript function, with the same name
in camel case, the same parameters and the same structure. One defined inside another stays inside
it. A `lambda` is an arrow function where it is written.

**Loops.** A procedure's tail call of itself is a jump back to its start. Scheme's tail calls do
not grow the stack, and of a call to the same function JavaScript can say that with a loop, so a
translation does: a `do`, a named `let` whose body is the loop, and a procedure whose every call of
itself is a tail call are loops, and a procedure that also calls itself otherwise is a loop around
its body, its tail calls of itself `continue` and its other calls of itself calls. The new values
are computed from the old before any is assigned, and a closure that captures one of them and
outlives the pass is given that pass's own copy, as each Scheme call binds its own. A named `let`
called again only from a closure it makes is a function. A tail call to another procedure stays a
call: JavaScript has no proper tail calls, so a translation runs where those stay shallow, and one
that does not at the suite's canonical sizes says so in its file. A frame the Scheme's tail call
would have released can also keep data alive that the Scheme lets go: where it would keep what
the Scheme runs in constant space, the translation lets go of it too, and says so where it does.

**Data.**
- A pair is `PlainScheme.Pair` (`car`, `cdr`), the empty list `null`. Lists are built in the order
  the Scheme builds them, never as arrays. `(list a b c)` is `cons(a, cons(b, cons(c, null)))`.
- A symbol is the one `Sym` of its name (`intern`), so `eq?` is `===`.
- `#t` and `#f` are `true` and `false`. Only `#f` is false in Scheme, so a test of a value that may
  be something other than a boolean compares it with `false` (`x !== false`), not with
  JavaScript's truthiness.
- Exact integers and flonums are JavaScript numbers, with no overflow check: the programs
  translated here stay within 2^53. `quotient` is `Math.trunc(a / b)`, `remainder` `a % b`,
  `modulo` `((a % b) + b) % b`. Exactness is dropped. A program whose integers grow past 2^53 by
  design (`pi`, `chudnovsky`) holds those as `BigInt`s, as a JavaScript programmer would, and
  values that stay small as numbers, as every Scheme holds them as fixnums: converted with
  `BigInt` where they enter arithmetic with a big one.
- A character is a one-character string, a string a JavaScript string; a string the program
  changes (`string-set!`, `string-fill!`) is an array of one-character strings. A string made from
  such an array or from a list of characters (`substring`, `string-copy`, `list->string`) is its
  characters appended with `+=` in a loop: `slice` and `join` add an array and a generic builtin
  that the Scheme's one copy does not pay.
- A vector is an array; `(make-vector n x)` is `new Array(n).fill(x)` and `(make-vector n)`
  `new Array(n).fill(undefined)`, filled as the Scheme's is, never a holey array. A bytevector is a
  `Uint8Array`.
- A record type is a class with the same fields, its predicate `instanceof`.
- A hash table is a `Map`: keys an `eq?`, `eqv?` or `string=?` table compares are its keys
  directly; an `equal?` table of compound keys keys a `Map` by a hash of the key, its entries
  buckets searched with `equal`.
- A promise is an object holding a thunk or its value in SRFI 45's three states, as this
  implementation's `(scheme lazy)` holds it: a `delay` is one promise, a `delay-force` one, and
  `force` iterates, sharing a promise's box with the promise it became, in constant space.
- Multiple values are an object of named fields returned and taken apart: `return { q, r }`,
  `const { q, r } = f()`. An array would be taken apart through V8's iterator protocol, 17-20%
  dearer in `values-pipeline`.
- Unspecified values are `undefined`.

**Control.**
- A continuation used only to escape (`call/cc` whose continuation is called only while the
  `call/cc` is running) is a thrown object of its own, caught where `call/cc` was called.
- `raise` and `error` throw; `guard` is `try`/`catch`; `parameterize` sets a variable and restores
  it in `finally`; `dynamic-wind` is `try`/`finally`.
- `match` (SRFI 241) tests its clauses in order, each as its pattern says, with no decision tree the
  patterns do not state.

**Library procedures.** The list procedures of `(scheme base)` come from `scheme.js`, written as the
plain loops a JavaScript programmer would write. One the programs need that it lacks is written in
the program's file in the same way. String and character procedures are JavaScript's own (`+`,
`slice`, `charCodeAt`, comparison operators).

**Checks.** None that the Scheme program does not write itself. `(car x)` is `x.car`.

**Constants.** A quoted constant is built once, before the timed work, from the Scheme's own text
by `datum` (`scheme.js`'s reader), as a Scheme builds its constants as it loads the program.

**The run.** A file adds a setup to `PLAIN_JS_KERNELS` under the program's name. The setup reads
the input with `read` in the order the Scheme program's `run-benchmark` reads it, and returns what
that passes to `run-r7rs-benchmark`: the run's name, made the same way, the count, the thunk, with
the suite's `hide` where the Scheme calls it, and the check of the result. The setup is given the
reader too, whose `bigIntegers` reads integers as `BigInt`s, for a program whose expected result
is too big for a number.

## Which programs have one

The ones `PLAIN_JS_PROGRAMS` in `../plain_js_kernels.js` lists.

`cpstak` has none, though it would be a short one. Every call of it is a tail call and none returns until the
last continuation has the answer, so without proper tail calls JavaScript's stack holds about
95,000 frames at the stocktake's size, which needs 12 to 14 MB: more than a main thread has on
macOS whatever `--stack-size` says. Written to run, it would be a trampoline, a different algorithm
from the one the Scheme states, and the gap to it would measure that instead.
