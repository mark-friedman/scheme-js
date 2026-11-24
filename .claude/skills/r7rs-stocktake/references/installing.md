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
| `lips` | `lips` on `PATH`, or the `bin/lips.js` that `--lips` or `R7RS_LIPS` names | `npm install -g --ignore-scripts lips@1.0.0-beta.23.1` | our prelude, input as data |
| `plain-js` | Node | -- | `benchmarks/r7rs/plain_js_kernels.js` |

Things that took finding out the first time:

- **Every install is a download.** Ask the user before each one, naming the package, its source
  and its size. A Homebrew install can also upgrade libraries other packages share: Guile's
  upgraded `readline` and `pkgconf`. Find that out with `brew outdated` first, and say so when
  asking. Set `HOMEBREW_NO_INSTALL_CLEANUP=1`, or Homebrew deletes old cached downloads unasked.
- **LIPS is installed globally, `npm install -g --ignore-scripts lips@1.0.0-beta.23.1`** (since
  2026-11-24), which the user chose over the deprecated `@jcubic/lips` 0.20, whose own command-line
  tool is broken. It was first installed in a session's scratch directory, which went with the
  session, or sooner: macOS's periodic clean-up of `/private/tmp` emptied `lips/bin` a few days
  after the install (2026-10-17). The global install is under nvm's current Node, so a different
  Node from nvm has none. Pin the version measured before (`lips@1.0.0-beta.23.1`), so a stocktake
  compares like with like: `lips@beta` moved on to `1.0.0-beta.24` by 2026-11-24.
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
- **SpiderMonkey and JavaScriptCore**, for `--columns engines`, are installed by jsvu from each
  engine's own builds (`npx jsvu@3.0.6 --os=mac64arm --engines=spidermonkey,javascriptcore`, 189 MB
  under `~/.jsvu`, which the user approved on 2026-11-23). The first install was SpiderMonkey
  162.0b1, a beta, which is what jsvu takes, and JavaScriptCore at WebKit revision 327649. jsvu
  takes the latest build each time it is run, so a later install measures a different engine:
  compare against the versions in the session record. `benchmarks/r7rs/README.md`, "Other
  JavaScript engines", says how they are run.
- **Hoot**, for the `hoot` columns, is built from Spritely's release tarball, under
  `~/.cache/guile-hoot/`, against the Guile already installed (3.0.11 builds it, though Hoot's
  README asks for Guile from git): `curl -LO
  https://files.spritely.institute/releases/guile-hoot/guile-hoot-0.10.0.tar.gz` (2.2 MB, SHA-256
  `34aff22640b33f0a8af7a1d5fe89426ad212e0894ee794a84f8d3701af01a070`), unpacked there, then
  `./configure && make` in its directory, half a minute. Nothing is installed: the harness runs
  `pre-inst-env guild compile-wasm` from the tree, and takes the newest tree there, or the one
  `R7RS_HOOT` names. Homebrew has it only through a third-party tap
  (`aconchillo/guile/guile-hoot`), which Homebrew refuses until it is trusted, so the tarball
  was used instead (2026-11-23).
