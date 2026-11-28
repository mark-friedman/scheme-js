# A Scheme value through JavaScript unchanged: a design, 2026-11-27

Task 59, written up for a decision before any of it is built.

## The problem

A Scheme string crosses into JavaScript as its characters (`docs/Interoperability.md`, *Strings at
the boundary*): JavaScript has no mutable string, so the rule decided on 2026-09-27 makes every
JavaScript API work with a Scheme string, at a price stated there -- a string sent through
JavaScript and back comes back as another string with the same characters. A program that changes a
string after it comes back, or compares it with `eq?`, sees the difference. The same holds of every
value the boundary converts: an exact integer past 2^53 cannot cross at all, a rational crosses as
its nearest double, a character as a one-character string, an inexact integer as a number that
comes back exact.

What is wanted, for code that parks a value in a JavaScript structure -- a `Map`, an element's data,
a promise's result -- or hands it through JavaScript to a Scheme callback, is a way to say, where the
value crosses, that it is to come back as itself. Nothing automatic can: a JavaScript string has no
identity, and recovering the Scheme string from its characters would alias strings that only happen
to be equal.

## Options

**A. A wrapper for any Scheme value** (recommended). `(js-opaque x)` makes an object JavaScript can
hold and pass back, and nothing else: the boundary passes it out as it is, and wherever a value
enters Scheme -- a JavaScript function's result, a property read, an argument to a Scheme procedure
JavaScript calls, a deep conversion -- the wrapper is taken off, and Scheme gets `x` itself, the same
string, the same exact integer past 2^53, the same character. Explicit at the point of crossing, it
changes nothing else, and serves every value the boundary converts, not strings alone.

**B. A mark on a string.** `(string-keep-identity! s)` makes a particular string cross as itself
from then on, every time. Shorter where a string crosses many times, but a property of the string
rather than of a crossing: the same string handed to `console.log` or `fetch` would arrive there as
an object, which no JavaScript API takes for a string.

**C. Calls that convert nothing.** A form of call -- `js-invoke/raw` -- that passes its arguments
unconverted and its result unconverted back. It serves code that calls one JavaScript function many
times with Scheme values, but every argument of the call is passed so, and a value stored in a
property, or passed to a callback, is not covered.

## What A would be

- `(js-opaque x)`: the wrapper, an instance of a small class of the runtime's (a value
  representation, beside `SchemeString`). JavaScript sees an object with no properties of its own;
  `String(w)` gives `#<js-opaque>`. (Built so: Scheme's written form would need the printer in the
  module that converts at the boundary, which the printer's imports reach again.)
- `(js-opaque? x)`: whether a value is one. Scheme holds one only between making it and handing it
  to JavaScript, since the wrapper is taken off as a value enters Scheme.
- In `(scheme-js interop)`. The conversions that take the wrapper off are those a value enters
  Scheme by -- `jsToScheme`, `jsToSchemeDeep` and `storedToScheme`
  (`src/core/interpreter/js_interop.js`) -- fixed in place; those going out already pass an object
  they do not know as it is.
- Tests in Scheme: a string, changed after it comes back through a JavaScript `Map` and through an
  array JavaScript returns, is the same string (`eq?`) with its change; an exact integer past 2^53
  and an inexact integer come back so; a wrapper passed to a Scheme callback by `Array.map`. In both
  tiers.

## Decisions for the user

1. **Which option**: A, B or C. Recommended: A.
2. **The name**, if A: `js-opaque` and `js-opaque?`; or `js-keep`; or `scheme-value`. Recommended:
   `js-opaque`, which says what JavaScript sees.
3. **Where the wrapper comes off**, if A: wherever a value enters Scheme (recommended), or only by an
   explicit `(js-opaque-value w)`, which would let Scheme hold a wrapper and pass it on.
4. **Whether to build it now**, or leave 59 until a user's code needs it, as the rule of 2026-09-27
   said to revisit it with user experience.

Taken 2026-11-27: option A, named `js-opaque` and `js-opaque?`, the wrapper coming off wherever a
value enters Scheme, built now.
