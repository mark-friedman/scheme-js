## Setup

- 2026-11-28T19:24:21.345Z: Apple M1 Pro, 10 cores, 16 GB, Darwin 25.6.0, load 2.13 2.47 2.50; profile full, target 1 s, budget 180 s; commit 80b5291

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
| sjs-ahead-safari | scheme-js, compiled ahead of time, on Safari | 0 | 0 | 8 | 0 | 0 | 0 |
| plain-js-chrome | plain JavaScript, on Chrome | 3 | 0 | 0 | 0 | 0 | 0 |
| plain-js-firefox | plain JavaScript, on Firefox | 3 | 0 | 0 | 0 | 0 | 0 |
| plain-js-safari | plain JavaScript, on Safari | 0 | 0 | 3 | 0 | 0 | 0 |

## On V8 (Node)

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way on V8 (Node): the baseline the other two engines are set beside. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-node** (scheme-js, compiled ahead of time, on V8 (Node))

| class | plain-js-node |
|---|---|
| call |  |
| fixnum | 0.92x [0.92-0.93] (1) |
| flonum | 0.91x [0.89-0.91] (2) |
| list |  |

## On SpiderMonkey

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way on SpiderMonkey. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-sm** (scheme-js, compiled ahead of time, on SpiderMonkey)

| class | plain-js-sm |
|---|---|
| call |  |
| fixnum | 0.94x [0.93-0.95] (1) |
| flonum | 1.08x [1.04-1.10] (2) |
| list |  |

## On JavaScriptCore

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way on JavaScriptCore. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-jsc** (scheme-js, compiled ahead of time, on JavaScriptCore)

| class | plain-js-jsc |
|---|---|
| call |  |
| fixnum | 0.84x [0.82-0.85] (1) |
| flonum | 1.46x [1.44-1.49] (2) |
| list |  |

## In Chrome

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way in Chrome, as on its engine's shell. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-chrome** (scheme-js, compiled ahead of time, on Chrome)

| class | plain-js-chrome |
|---|---|
| call |  |
| fixnum | 0.91x [0.89-0.93] (1) |
| flonum | 0.83x [0.83-0.84] (2) |
| list |  |

## In Firefox

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way in Firefox, as on its engine's shell. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-firefox** (scheme-js, compiled ahead of time, on Firefox)

| class | plain-js-firefox |
|---|---|
| call |  |
| fixnum | 0.95x [0.92-0.96] (1) |
| flonum | 1.08x [1.07-1.10] (2) |
| list |  |

## In Safari

Ours over theirs, by class: above 1, ours is slower. Every Scheme on JavaScript, run the same way in Safari, as on its engine's shell. Each figure is a geometric mean over the programs both columns ran, how many in parentheses, and in brackets a 95% interval for it from each cell's own samples, resampled: the noise between runs, not the choice of programs.

**sjs-ahead-safari** (scheme-js, compiled ahead of time, on Safari)

| class | plain-js-safari |
|---|---|
| call |  |
| fixnum |  |
| flonum |  |
| list |  |

## Each browser against its engine's shell

Each Scheme's time in the browser over its time on the shell of the browser's engine -- Chrome over V8 under Node, Firefox over SpiderMonkey's shell, Safari over JavaScriptCore's: above 1, slower in the browser. Steady across classes, the shells stand for the browsers. Geometric means over the programs both ran, how many in parentheses, with a 95% interval from the cells' samples.

**Chrome**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 0.96x [0.96-0.97] (2) | 1.00x [0.99-1.01] (1) | 0.98x [0.98-0.99] (2) | 0.99x [0.98-1.00] (3) |
| plain-js |  | 1.01x [1.00-1.03] (1) | 1.07x [1.06-1.08] (2) |  |

**Firefox**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 1.03x [1.02-1.05] (1) | 1.01x [0.99-1.02] (1) | 1.00x [0.98-1.01] (2) | 1.02x [1.01-1.03] (3) |
| plain-js |  | 1.00x [0.98-1.03] (1) | 1.00x [0.97-1.01] (2) |  |

**Safari**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead |  |  |  |  |
| plain-js |  |  |  |  |

## Each browser against Chrome

Each Scheme's time in Firefox or Safari over its time in Chrome: above 1, slower than in Chrome. Geometric means over the programs both ran, how many in parentheses, with a 95% interval from the cells' samples.

**Firefox**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead | 2.73x [2.70-2.76] (2) | 1.87x [1.84-1.90] (1) | 2.70x [2.68-2.75] (2) | 2.32x [2.31-2.35] (3) |
| plain-js |  | 1.80x [1.77-1.86] (1) | 2.08x [2.08-2.11] (2) |  |

**Safari**

| Scheme | call | fixnum | flonum | list |
|---|---|---|---|---|
| sjs-ahead |  |  |  |  |
| plain-js |  |  |  |  |

## Every program

Milliseconds per iteration, the median of each cell's samples; `*` marks a cell whose samples spread more than 1.15 or whose run its clock could not resolve. A program kept out of the means is in italics.

| program | class | sjs-ahead-node | sjs-ahead-sm | sjs-ahead-jsc | plain-js-node | plain-js-sm | plain-js-jsc | sjs-ahead-chrome | sjs-ahead-firefox | sjs-ahead-safari | plain-js-chrome | plain-js-firefox | plain-js-safari |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| cpstak | call | 1.347 | failed | 0.9506 |  |  |  | 1.288 | 3.959 | failed |  |  |  |
| deriv | call | 0.0007 | 0.0015 | 0.0005 |  |  |  | 0.0006 | 0.0015 | failed |  |  |  |
| sum | fixnum | 0.0052 | 0.0097 | 0.0033 | 0.0057 | 0.0103 | 0.0039 | 0.0052 | 0.0098 | failed | 0.0057 | 0.0103 | failed |
| fibfp | flonum | 0.7620 | 1.252 | 0.6067 | 0.9279 | 1.081 | 0.4746 | 0.7357 | 1.242 | failed | 1.068 | 1.073 | failed |
| sumfp | flonum | 0.9423 | 4.059 | 1.564 | 0.9411 | 4.052 | 0.9365 | 0.9418 | 4.073 | failed | 0.9393 | 4.061 | failed |
| maze | list | 0.2908 | 0.5732 | 0.3442 |  |  |  | 0.2835 | 0.5704 | failed |  |  |  |
| graphs | list | 2.359 | 6.389 | 1.891 |  |  |  | 2.344 | 6.543 | failed |  |  |  |
| lattice | list | 0.0387 | 0.0827 | 0.0290 |  |  |  | 0.0387 | 0.0857 | failed |  |  |  |

## What did not run

- cpstak under sjs-ahead-sm: Error executing /var/folders/12/f3pvhp613k5cmlg84cwy_22r0000gn/T/scheme-r7rs-compare-gJ0Cx2/shell-ahead-cpstak.scm: too much recursion
- cpstak under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- deriv under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- sum under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- sum under plain-js-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- fibfp under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- fibfp under plain-js-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- sumfp under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- sumfp under plain-js-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- maze under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- graphs under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
- lattice under sjs-ahead-safari: error: the page was hidden as the run ran -- behind a window, or under a locked screen -- so its timers and priority may have been lowered
