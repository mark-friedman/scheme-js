## Setup

- 2026-11-28T00:29:32.461Z: Apple M1 Pro, 10 cores, 16 GB, Darwin 25.6.0, load 2.07 1.78 1.71; profile full, target 1 s, budget 180 s; commit ffe3953

- node: v24.11.1
- gambit: v4.9.8 20260809131432 aarch64-apple-darwin25.6.0 "./configure '--prefix=/opt/homebrew/Cellar/gambit-scheme/4.9.8' '--docdir=/opt/homebrew/Cellar/gambit-scheme/4.9.8/share/doc/gambit-scheme' '--infodir=/opt/homebrew/Cellar/gambit-scheme/4.9.8/share/info' '--enable-single-host' '--enable-default-runtime-options=f8,-8,t8' '--enable-openssl' 'CC=gcc-16' 'CXX=g++-16'"
- racket: Welcome to Racket v8.6 [cs].
- racketR7rs: r7rs dfe5a961eb6f305a84a086af788a6fd0f603e5da catalog...=r7rs#master
- chez: 10.4.1
- chibi: chibi-scheme 0.12.0 "magnesium" (chibi chibi-0.12.0 r7rs ratios complex mini-float uvector threads full-unicode modules dynamic-loading darwin bsd macosx arm64 little-endian)
- guile: guile (GNU Guile) 3.0.11
- kawa: Kawa 3.1.1 (git describe: 3.1.1-0-gc47de33ad)
- kawaJvm: Java 26.0.1, OpenJDK 64-Bit Server VM
- biwascheme: BiwaScheme version 0.7.5
- lips: (release "1.0.0-beta.23.1")
- hoot: 0.10.0 (/Users/mark/.cache/guile-hoot/guile-hoot-0.10.0)
- sm: JavaScript-C162.0 (/Users/mark/.jsvu/engines/spidermonkey/spidermonkey)
- jsc: (/Users/mark/.jsvu/bin/jsc)
- jsvu: { "os": "mac64arm", "engines": [ "spidermonkey", "javascriptcore" ], "spidermonkey": "162.0b1", "javascriptcore": "327649" }
- chrome: Google Chrome 158.0.8127.37
- firefox: Mozilla Firefox 160.0.1
- safari: Safari 26.6.2 (21624.5.1.11.3)
- browsersHeadless: Chrome and Firefox headless, and headed as chrome-headed and firefox-headed; Safari has no headless mode

- clocks (jiffies/s): sjs-ahead-node 1000, sjs-ahead-sm 1000, sjs-ahead-jsc 1000, plain-js-node 1000, plain-js-sm 1000, plain-js-jsc 1000, sjs-ahead-chrome 1000, sjs-ahead-firefox 1000, sjs-ahead-safari 1000, plain-js-chrome 1000, plain-js-firefox 1000, plain-js-safari 1000

## Coverage

Of the programs each column was given: run, answered wrongly, failed, over the budget, refused by a build or not built, and how many runs were unsteady (spread above 1.15) or below the clock's resolution.

| column | what | ran | wrong | failed | over | refused | unsteady |
|---|---|---|---|---|---|---|---|
| sjs-ahead-node | scheme-js, compiled ahead of time, on V8 (Node) | 8 | 0 | 0 | 0 | 0 | 0 |
| sjs-ahead-sm | scheme-js, compiled ahead of time, on SpiderMonkey | 7 | 0 | 1 | 0 | 0 | 0 |
| sjs-ahead-jsc | scheme-js, compiled ahead of time, on JavaScriptCore | 8 | 0 | 0 | 0 | 0 | 0 |
| plain-js-node | plain JavaScript, on V8 (Node) | 3 | 0 | 0 | 0 | 0 | 0 |
| plain-js-sm | plain JavaScript, on SpiderMonkey | 3 | 0 | 0 | 0 | 0 | 0 |
| plain-js-jsc | plain JavaScript, on JavaScriptCore | 3 | 0 | 0 | 0 | 0 | 0 |
| sjs-ahead-chrome | scheme-js, compiled ahead of time, on Chrome | 8 | 0 | 0 | 0 | 0 | 0 |
| sjs-ahead-firefox | scheme-js, compiled ahead of time, on Firefox | 8 | 0 | 0 | 0 | 0 | 0 |
| sjs-ahead-safari | scheme-js, compiled ahead of time, on Safari | 8 | 0 | 0 | 0 | 0 | 0 |
| plain-js-chrome | plain JavaScript, on Chrome | 3 | 0 | 0 | 0 | 0 | 0 |
| plain-js-firefox | plain JavaScript, on Firefox | 3 | 0 | 0 | 0 | 0 | 0 |
| plain-js-safari | plain JavaScript, on Safari | 3 | 0 | 0 | 0 | 0 | 0 |

## On V8 (Node)

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way on V8 (Node): the baseline the other two engines are set beside. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-node** (scheme-js, compiled ahead of time, on V8 (Node))

| class | plain-js-node |
|---|---|
| call |  |
| fixnum | 0.95x [0.93-0.95] (1) |
| flonum | 0.93x [0.91-0.93] (2) |
| list |  |

## On SpiderMonkey

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way on SpiderMonkey. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-sm** (scheme-js, compiled ahead of time, on SpiderMonkey)

| class | plain-js-sm |
|---|---|
| call |  |
| fixnum | 1.02x [1.02-1.04] (1) |
| flonum | 1.08x [1.07-1.10] (2) |
| list |  |

## On JavaScriptCore

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way on JavaScriptCore. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-jsc** (scheme-js, compiled ahead of time, on JavaScriptCore)

| class | plain-js-jsc |
|---|---|
| call |  |
| fixnum | 5.56x [5.46-5.59] (1) |
| flonum | 3.15x [3.13-3.18] (2) |
| list |  |

## In Chrome

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way in Chrome, as on its engine's shell. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-chrome** (scheme-js, compiled ahead of time, on Chrome)

| class | plain-js-chrome |
|---|---|
| call |  |
| fixnum | 0.89x [0.89-0.92] (1) |
| flonum | 0.81x [0.81-0.83] (2) |
| list |  |

## In Firefox

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way in Firefox, as on its engine's shell. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-firefox** (scheme-js, compiled ahead of time, on Firefox)

| class | plain-js-firefox |
|---|---|
| call |  |
| fixnum | 1.01x [1.01-1.03] (1) |
| flonum | 1.08x [1.08-1.09] (2) |
| list |  |

## In Safari

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way in Safari, as on its engine's shell. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-safari** (scheme-js, compiled ahead of time, on Safari)

| class | plain-js-safari |
|---|---|
| call |  |
| fixnum | 4.63x [4.56-4.72] (1) |
| flonum | 3.10x [3.09-3.11] (2) |
| list |  |

## Each browser against its engine's shell

Each Scheme's time in the browser over its time on the shell of the browser's engine -- Chrome over V8 under Node, Firefox over SpiderMonkey's shell, Safari over JavaScriptCore's: above 1, slower in the browser. Steady across classes, the shells stand for the browsers. Geometric means over the programs both ran, how many in parentheses, with a 95% interval from the cells' samples.

**Chrome**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 0.93x [0.92-0.94] (2) | 0.97x [0.96-1.00] (1) | 0.96x [0.96-0.98] (2) | 0.97x [0.96-0.98] (3) |
| plain-js |  | 1.03x [1.00-1.03] (1) | 1.10x [1.07-1.11] (2) |  |

**Firefox**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 1.03x [1.00-1.04] (1) | 1.00x [0.98-1.02] (1) | 1.00x [0.98-1.01] (2) | 1.02x [1.01-1.03] (3) |
| plain-js |  | 1.01x [1.00-1.01] (1) | 1.00x [0.99-1.01] (2) |  |

**Safari**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 1.22x [1.20-1.24] (2) | 0.85x [0.84-0.87] (1) | 1.02x [1.01-1.02] (2) | 1.19x [1.17-1.20] (3) |
| plain-js |  | 1.03x [1.02-1.03] (1) | 1.04x [1.03-1.04] (2) |  |

## Each browser against Chrome

Each Scheme's time in Firefox or Safari over its time in Chrome: above 1, slower than in Chrome. Geometric means over the programs both ran, how many in parentheses, with a 95% interval from the cells' samples.

**Firefox**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 3.13x [3.12-3.17] (2) | 2.02x [1.94-2.06] (1) | 2.69x [2.66-2.72] (2) | 2.48x [2.46-2.50] (3) |
| plain-js |  | 1.78x [1.76-1.82] (1) | 2.02x [2.00-2.07] (2) |  |

**Safari**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 1.24x [1.23-1.26] (2) | 3.52x [3.39-3.59] (1) | 2.57x [2.54-2.58] (2) | 1.07x [1.06-1.08] (3) |
| plain-js |  | 0.68x [0.68-0.70] (1) | 0.67x [0.67-0.69] (2) |  |

## Every program

Milliseconds per iteration, the median of each cell's samples; `*` marks a cell whose samples spread more than 1.15 or whose run its clock could not resolve. A program kept out of the means is in italics.

| program | class | sjs-ahead-node | sjs-ahead-sm | sjs-ahead-jsc | plain-js-node | plain-js-sm | plain-js-jsc | sjs-ahead-chrome | sjs-ahead-firefox | sjs-ahead-safari | plain-js-chrome | plain-js-firefox | plain-js-safari |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| cpstak | call | 1.449 | failed | 1.797 |  |  |  | 1.333 | 5.377 | 2.280 |  |  |  |
| deriv | call | 0.0007 | 0.0016 | 0.0005 |  |  |  | 0.0007 | 0.0016 | 0.0006 |  |  |  |
| sum | fixnum | 0.0054 | 0.0105 | 0.0215 | 0.0057 | 0.0103 | 0.0039 | 0.0052 | 0.0105 | 0.0183 | 0.0059 | 0.0104 | 0.0040 |
| fibfp | flonum | 0.7800 | 1.244 | 0.6908 | 0.9319 | 1.079 | 0.4766 | 0.7371 | 1.239 | 0.7081 | 1.096 | 1.065 | 0.4981 |
| sumfp | flonum | 0.9585 | 4.062 | 6.393 | 0.9373 | 4.041 | 0.9336 | 0.9420 | 4.062 | 6.492 | 0.9644 | 4.059 | 0.9580 |
| maze | list | 0.3113 | 0.5811 | 0.3503 |  |  |  | 0.2964 | 0.5806 | 0.4750 |  |  |  |
| graphs | list | 2.737 | 7.890 | 2.261 |  |  |  | 2.623 | 8.070 | 2.485 |  |  |  |
| lattice | list | 0.0417 | 0.1016 | 0.0296 |  |  |  | 0.0415 | 0.1046 | 0.0336 |  |  |  |

## What did not run

- cpstak under sjs-ahead-sm: Error executing /var/folders/12/f3pvhp613k5cmlg84cwy_22r0000gn/T/scheme-r7rs-compare-kDOxOo/shell-ahead-cpstak.scm: too much recursion
