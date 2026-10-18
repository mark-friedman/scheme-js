# The other Schemes: what each needs

`node benchmarks/compare_r7rs.js --columns stock --probe --lips PATH` says which are available.
What was installed for the 2026-10-12 stocktake, on macOS with Homebrew, and how each column runs:

| column | needs | installed with | runs as |
|---|---|---|---|
| `gambit-gsi`, `gambit-js`, `gambit-c` | Gambit (`gsi`, `gsc`) | `brew install gambit-scheme` | upstream's prelude; `gsc -target js -exe` and `gsc -exe` build once per program |
| `racket`, `racket-jit`, `racket-interp` | Racket CS and its `r7rs` package | Racket's installer; `raco pkg install r7rs` | `racket file.rkt`, the mode by `PLT_CS_JIT` / `PLT_CS_INTERP` |
| `chez`, `petite` | Chez Scheme 10 (`chez`, `petite`) | `brew install chezscheme` | upstream's Petite Chez wrapper, imports removed |
| `chibi` | `chibi-scheme` | `brew install chibi-scheme` | upstream's prelude and postlude, `-m scheme.load` |
| `guile`, `guile-interp` | Guile 3 (`guile`, `guild`) | `brew install guile` | `guild compile -O3` once, then `load-compiled`; and the source with compiling off |
| `kawa` | Kawa 3.1 (`kawa`) and the Java it runs on | `brew install kawa`, which brings Homebrew's `openjdk` | our prelude in `benchmarks/r7rs/preludes/`, imports kept, input on standard input; `kawa --full-tailcalls` |
| `biwascheme` | `biwas` on `PATH` | `npm install -g biwascheme` | our prelude in `benchmarks/r7rs/preludes/`, input as data |
| `lips` | LIPS's `bin/lips.js`, given by `--lips` or `R7RS_LIPS` | `npm install lips@beta` in a scratch directory | our prelude, input as data |
| `plain-js` | Node | -- | `benchmarks/r7rs/plain_js_kernels.js` |

Things that took finding out the first time:

- **Every install is a download.** Ask the user before each one, naming the package, its source
  and its size. A Homebrew install can also upgrade libraries other packages share: Guile's
  upgraded `readline` and `pkgconf`. Find that out with `brew outdated` first, and say so when
  asking. Set `HOMEBREW_NO_INSTALL_CLEANUP=1`, or Homebrew deletes old cached downloads unasked.
- **LIPS is installed with `npm install --ignore-scripts lips@beta`** in an empty scratch
  directory, which the user chose over the deprecated `@jcubic/lips` 0.20, whose own command-line
  tool is broken. A session's scratch directory goes, so expect to install it again (asking first)
  and pass its new path. Even within a session it can go: macOS's periodic clean-up of `/private/tmp`
  emptied `lips/bin` a few days after the install (2026-10-17), so probe before a run. Pin the version
  measured before (`lips@1.0.0-beta.23.1`), so a stocktake compares like with like.
- **Gambit compiled to C** needs the C compiler Gambit was configured with, which Homebrew names by
  version (`gcc-13`). When that one is gone, the harness puts a link under its name to the newest
  `gcc-NN` on the `PATH` of `gsc` only, and gives `gsc` the Command Line Tools as its developer
  directory. `gsc -cc` is no substitute: it drops every C flag Gambit was configured with. GCC
  could not build the suite's `compiler` within 40 minutes on a 16 GB machine; it ran out of
  memory into swap. That cell is `no build`.
- **Chez Scheme 10 has no R7RS libraries.** Upstream ran it against unpublished libraries of its
  author's, so both Chez columns use upstream's Petite Chez wrapper. Its `define-record-type`
  accepts only fields with both an accessor and a modifier.
- **Kawa is not properly tail-recursive by default.** It makes a procedure's calls to itself into
  jumps and nothing else: `cpstak` ends in a `StackOverflowError` and `ray` gives a wrong answer.
  `--full-tailcalls` gives R7RS's proper tail calls. With it, Kawa 3.1.1 fails `conform` and
  `parsing` (a `VerifyError`, in either mode) and `compiler` (a `ClassCastException`): results
  about Kawa, not the harness. Its prelude is ours, since upstream's wrapper for Kawa, if it has
  one, was not vendored: taking it from the pinned commit is a download, to ask about like any
  other.
- **Upstream's preludes and postludes** are vendored from the pinned commit in
  `benchmarks/r7rs/UPSTREAM_COMMIT`, and fetching another one is a download too. Upstream's `bench`
  script is where its commands come from; read it rather than run it.
