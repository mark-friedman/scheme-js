## Setup

- 2026-10-14T20:54:05.603Z: Apple M1 Pro, 10 cores, 16 GB, Darwin 25.6.0, load 1.61 2.65 2.95; profile full, target 1 s, budget 180 s; commit 9266bb4, main 00e835912050d904447fd9ad6cf64c93b266a5b1; gcc shim gcc-13 -> /opt/homebrew/Cellar/gcc/16.1.0/bin/gcc-16

- node: v24.11.1
- gambit: v4.9.5 20230726044844 arm-apple-darwin23.0.0 "./configure '--prefix=/opt/homebrew/Cellar/gambit-scheme/4.9.5' '--docdir=/opt/homebrew/Cellar/gambit-scheme/4.9.5/share/doc/gambit-scheme' '--infodir=/opt/homebrew/Cellar/gambit-scheme/4.9.5/share/info' '--enable-single-host' '--enable-default-runtime-options=f8,-8,t8' '--enable-openssl' 'CC=gcc-13' 'CXX=g++-13'"
- racket: Welcome to Racket v8.6 [cs].
- racketR7rs: r7rs dfe5a961eb6f305a84a086af788a6fd0f603e5da catalog...=r7rs#master
- chez: 10.4.1
- chibi: chibi-scheme 0.12.0 "magnesium" (chibi chibi-0.12.0 r7rs ratios complex mini-float uvector threads full-unicode modules dynamic-loading darwin bsd macosx arm64 little-endian)
- guile: guile (GNU Guile) 3.0.11
- kawa: Kawa 3.1.1 (git describe: 3.1.1-0-gc47de33ad)
- kawaJvm: Java 26.0.1, OpenJDK 64-Bit Server VM
- biwascheme: BiwaScheme version 0.7.5
- lips: (release "1.0.0-beta.23.1")

- clocks (jiffies/s): sjs-main 1000, sjs-pure 1000, sjs-interp 1000, sjs-tier 1000, sjs-upfront 1000, sjs-ahead 1000, gambit-gsi 1000000, gambit-js 1000000, gambit-c 1000000, racket 1000, racket-jit 1000, racket-interp 1000, chez 1, petite 1, chibi 1000, guile 1000000000, guile-interp 1000000000, kawa 1000000000, biwascheme 1000000, lips 1000000, plain-js 1000

## Coverage

Of the programs each column was given: run, answered wrongly, failed, over the budget, refused by a build or not built, and how many runs were unsteady (spread above 1.15) or below the clock's resolution.

| column | what | ran | wrong | failed | over | refused | unsteady |
|---|---|---|---|---|---|---|---|
| sjs-main | scheme-js, main's interpreter | 0 | 0 | 1 | 0 | 0 | 0 |
| sjs-pure | scheme-js, nothing compiled | 1 | 0 | 0 | 0 | 0 | 0 |
| sjs-interp | scheme-js, system compiled, program interpreted | 1 | 0 | 0 | 0 | 0 | 0 |
| sjs-tier | scheme-js, compiler tier | 1 | 0 | 0 | 0 | 0 | 0 |
| sjs-upfront | scheme-js, compiled before the clock | 1 | 0 | 0 | 0 | 0 | 0 |
| sjs-ahead | scheme-js, compiled ahead of time | 1 | 0 | 0 | 0 | 0 | 0 |
| gambit-gsi | Gambit, interpreter (gsi) | 1 | 0 | 0 | 0 | 0 | 0 |
| gambit-js | Gambit, compiled to JavaScript | 1 | 0 | 0 | 0 | 0 | 0 |
| gambit-c | Gambit, compiled to C | 1 | 0 | 0 | 0 | 0 | 0 |
| racket | Racket CS, machine code | 1 | 0 | 0 | 0 | 0 | 0 |
| racket-jit | Racket CS, JIT mode | 1 | 0 | 0 | 0 | 0 | 0 |
| racket-interp | Racket CS, interpreter mode | 1 | 0 | 0 | 0 | 0 | 0 |
| chez | Chez Scheme, compiled | 1 | 0 | 0 | 0 | 0 | 0 |
| petite | Petite Chez Scheme, interpreter | 1 | 0 | 0 | 0 | 0 | 0 |
| chibi | Chibi Scheme, interpreter | 1 | 0 | 0 | 0 | 0 | 0 |
| guile | Guile, compiled (-O3) | 1 | 0 | 0 | 0 | 0 | 0 |
| guile-interp | Guile, interpreter | 1 | 0 | 0 | 0 | 0 | 0 |
| kawa | Kawa, compiled to JVM bytecode | 1 | 0 | 0 | 0 | 0 | 0 |
| biwascheme | BiwaScheme, interpreter (JavaScript) | 0 | 0 | 1 | 0 | 0 | 0 |
| lips | LIPS, interpreter (JavaScript) | 0 | 0 | 1 | 0 | 0 | 0 |

## Interpreters, the program interpreted

Ours over theirs, by class: above 1, ours is slower. BiwaScheme and LIPS are interpreters on the same V8; the rest interpret on a native runtime, their own libraries compiled, as sjs-interp's are. Each figure is a geometric mean over the programs both columns ran, how many in parentheses.

**sjs-main** (scheme-js, main's interpreter)

| class | biwascheme | lips | gambit-gsi | racket-interp | petite | chibi | guile-interp |
|---|---|---|---|---|---|---|---|
| list |  |  |  |  |  |  |  |

**sjs-pure** (scheme-js, nothing compiled)

| class | biwascheme | lips | gambit-gsi | racket-interp | petite | chibi | guile-interp |
|---|---|---|---|---|---|---|---|
| list |  |  | 31.7x (1) | 13.4x (1) | 84.5x (1) | 0.37x (1) | 30.4x (1) |

**sjs-interp** (scheme-js, system compiled, program interpreted)

| class | biwascheme | lips | gambit-gsi | racket-interp | petite | chibi | guile-interp |
|---|---|---|---|---|---|---|---|
| list |  |  | 16.0x (1) | 6.76x (1) | 42.7x (1) | 0.19x (1) | 15.3x (1) |

## Compiling as the program runs

Ours over theirs, by class: above 1, ours is slower. Racket's JIT mode compiles each function when it is first called; Guile runs code compiled to bytecode and compiles hot code to machine code; Kawa compiles the program to JVM bytecode as it loads it, and the JVM compiles hot code to machine code. Each figure is a geometric mean over the programs both columns ran, how many in parentheses.

**sjs-tier** (scheme-js, compiler tier)

| class | racket-jit | guile | kawa |
|---|---|---|---|
| list | 3.34x (1) | 2.93x (1) | 0.0066x (1) |

## Compiled, on V8

Ours over theirs, by class: above 1, ours is slower. Gambit compiled to JavaScript runs on the same Node; plain JavaScript is what V8 does with hand-written code, for seven programs. Each figure is a geometric mean over the programs both columns ran, how many in parentheses.

**sjs-ahead** (scheme-js, compiled ahead of time)

| class | gambit-js |
|---|---|
| list | 0.0081x (1) |

**sjs-upfront** (scheme-js, compiled before the clock)

| class | gambit-js |
|---|---|
| list | 0.0072x (1) |

## Compiled to machine code, for scale

Ours over theirs, by class: above 1, ours is slower. Native compilers, which no Scheme on V8 is expected to reach. Each figure is a geometric mean over the programs both columns ran, how many in parentheses.

**sjs-ahead** (scheme-js, compiled ahead of time)

| class | racket | chez | gambit-c |
|---|---|---|---|
| list | 3.92x (1) | 5.56x (1) | 2.54x (1) |

## Our progression

How many times faster each configuration is than the one before it, by class: the earlier time over the later.

| class | sjs-main -> sjs-pure | sjs-pure -> sjs-interp | sjs-interp -> sjs-tier | sjs-tier -> sjs-upfront | sjs-upfront -> sjs-ahead | sjs-main -> sjs-ahead |
|---|---|---|---|---|---|---|
| list |  | 1.98x (1) | 28.3x (1) | 1.25x (1) | 0.89x (1) |  |

## Every program

Milliseconds per iteration, the median of each cell's samples; `*` marks a cell whose samples spread more than 1.15 or whose run its clock could not resolve. A program kept out of the means is in italics.

| program | class | sjs-main | sjs-pure | sjs-interp | sjs-tier | sjs-upfront | sjs-ahead | gambit-gsi | gambit-js | gambit-c | racket | racket-jit | racket-interp | chez | petite | chibi | guile | guile-interp | kawa | biwascheme | lips |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| sjscompiler | list | failed | 4562 | 2304 | 81.38 | 65.18 | 73.29 | 143.85 | 9089 | 28.86 | 18.69 | 24.40 | 341.00 | 13.19 | 53.98 | 12452 | 27.75 | 150.21 | 12413 | failed | failed |

## What did not run

- sjscompiler under sjs-main: Unexpected token '-'
- sjscompiler under biwascheme: Error: define-record-type: unknown clause `make-lowered-lambda' []
- sjscompiler under lips: Runtime Error: Expecting object or function got nil in expression `set-object!`
