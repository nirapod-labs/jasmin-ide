# Development

Run every command from the repository root.

## Setup

You need opam. The editor extensions also need Node.js with pnpm, and rustup
with the `wasm32-wasip2` target.

```sh
opam switch create jasmin-ide --empty
make deps
make build
```

`make deps` installs `jasmin-lsp.opam.locked` and `vendor/requirements.opam`
into the `jasmin-ide` switch. Set `OPAM_SWITCH` to use another. `make build`
fetches the Jasmin release pinned in `vendor/jasmin.lock`, checks its SHA-256
and assembles the library in `vendor/jasmin/`, which git ignores.

The server lands at `_build/install/default/bin/jasmin-lsp`.

## Tests

| Command | Runs |
|---|---|
| `make test` | every unit and cram test, cram tests included even when dune would replay them |
| `make fmt` | the format check. `dune fmt` fixes the files |
| `make ci` | every step CI runs, in order, stopping at the first failure |
| `make context CORPUS=<dir>` | the `.jinc` context tests over a formosa-libjade checkout |

Some steps need an input from outside the tree. Without it they print a skip,
and with `STRICT=1`, as in CI, they fail instead.

| Variable | Needed by | Points at |
|---|---|---|
| `CORPUS` | the comparisons below | `compiler/tests` of the pinned Jasmin release |
| `JASMINC` | `oracle` and most comparisons | `jasminc` of that release |
| `JASMIN_TM_CORPUS` | `editor-code` | a Jasmin release tree, for the TextMate grammar |
| `JASMIN_GRAMMAR_DIR` | `zed-queries` | `tree-sitter-jasmin` at the commit `editor/zed/extension.toml` pins |
| `JASMIN_CONTEXT_CORPUS` | `test/context/` | a formosa-libjade checkout |
| `JASMIN_LSP` | `editor-vscode` | the server the VS Code window test starts |

`scripts/ci-corpus.sh <dir>` clones the pinned release, and
`scripts/ci-jasminc.sh <dir>` builds its `jasminc` into `<dir>/jasminc/bin`.
`editor-vscode` downloads VS Code and never skips, unless
`JASMIN_ALLOWED_SKIPS=editor-vscode` allows it.

## Comparing with the compiler

The compiler is the specification. A difference from `jasminc` is a bug here
until shown otherwise. Each target below compares the server with the compiler
over `CORPUS`.

| Target | Needs | Compares |
|---|---|---|
| `parity` | `JASMINC` | verdict and first error of `jasmin-lsp check` and `jasminc -until_cstexp`, on every architecture a path names |
| `parity-tree` | `JASMIN2TEX` | the parse tree, and its printing against the release's `jasmin2tex` |
| `parity-uses` | | the declaration each typed variable use resolves to |
| `ct-parity` | `JASMIN_CT` | verdict, place and message of the constant-time checks against `jasmin-ct` and `jasmin-ct --sct`, on every file with a `#[ct]` or `#[sct]` signature in `CORPUS` and in its sibling `CCT`. `CT_CASES` adds a list of other programs with their flags (`--cases`) |
| `parity-mutants` | `JASMINC` | the first error on one-token mutants. `test/parity/compiler-defects.tsv` lists mutants the compiler gets wrong |
| `calls` | | one reference per typed call |
| `completion-scope` | `JASMINC` | completion against the resolver's scope, and after `#` against `jasminc -help-intrinsics` |
| `intrinsics` | `JASMINC` | the intrinsic table against the compiler's list |
| `intrinsic-arity` | `JASMINC` | signature help against the compiler's argument counts |
| `rename` | `JASMINC` | rename and rename back, with the compiler's verdict on both sides |
| `retype` | | completion and signature help while names and argument lists are deleted and typed back |
| `mutation` | | recovery on mutated files: no hang, a stable outline, at most two errors |

```sh
make parity CORPUS=~/src/jasmin/compiler/tests JASMINC=$(command -v jasminc)
```

`CHECKS` replaces the corpus walk of `parity`, `parity-tree` and `parity-uses`
with a list of checks, one per line: label, path and architecture, separated
by tabs. The programs live in `test/parity/`, `test/intrinsic/`,
`test/editing/` and `test/mutation/`, and each prints its usage with `--help`.

Every comparison has a negative control that plants a defect and must fail.
`make test` runs the controls over small corpora the tests write.

## Fuzzing and benchmarks

`make fuzz` runs both fuzzers for `FUZZ_SECONDS` (default 120) with
`FUZZ_SEED` (default 1), over generated text and over `CORPUS` when set. A
failure prints the seed and case that replay it.

`make bench CORPUS=<dir>` times a whole check, a keystroke and a request on the
largest files. Timings mean something only on an idle machine, so
`bench/run.sh` refuses to start while a build runs.

## Continuous integration

| Workflow | Trigger | Runs |
|---|---|---|
| `build.yml` | pull requests, pushes to `main` | the jobs below |
| `nightly.yml` | daily, 03:00 UTC | the slow comparisons, the context corpus, 30 minutes of fuzzing, a release dry run |
| `edge.yml` | Mondays, 04:00 UTC | the server against upstream Jasmin `main` |
| `release.yml` | a `v*` tag | the release files, through `dist.yml` |

| Job | Checks | Rerun locally |
|---|---|---|
| `lint` | version files and workflows | `make version-check workflows STRICT=1` |
| `server` | build, format, tests and a corpus smoke run, on Linux x86-64, Linux arm64 and macOS, and on OCaml 5.3 with the newest packages | `make build bench-build fmt test` |
| `oracle` | the comparisons with `jasminc` | `make oracle parity parity-uses calls intrinsics intrinsic-arity fuzz STRICT=1` |
| `vscode` | the TextMate grammar over the corpus, and the extension in a VS Code window | `make editor-code editor-vscode STRICT=1` |
| `zed` | the wasm build and the tree-sitter queries | `make editor-zed zed-queries STRICT=1` |

A pull request that touches only documentation runs `lint` alone. macOS runs
only for `main` and for pull requests into it. `ci-ok` passes when every other
job passed or was skipped, and it is the one check a branch rule needs. A
failing nightly or edge run on `main` opens an issue, and the next passing run
closes it.

`make release` builds this host's release files into `.artifacts/release`.

## Edge channel

Releases build against the tarball `vendor/jasmin.lock` pins. The edge channel
builds against upstream `main`, which needs Rocq 9.0 and mathcomp 2.4.0 to make
a tarball:

```sh
make -C <jasmin>/compiler CIL dist
sh vendor/fetch.sh <jasmin>/compiler/jasmin-compiler.tgz <sha256>
JIDE_JASMIN_CHANNEL=edge dune build --root . @install
```

`make build` would put the release tarball back, so use `dune` directly.
`jasmin/channel_main.ml` holds the differences between the two Jasmin
interfaces. Compare an edge build with the corpus of the same upstream commit.

## Nix and opam

`flake.nix` and `default.nix` build the server from the release tarball. There
is no `flake.lock` yet, and `nix flake lock` writes one.

`opam install .` builds against the released `jasmin` opam package instead of
the vendored tree.

## Processes

The server is one thread waiting on its input. Parsing, typing and every
request run there. The constant-time checks don't: `controller/background.ml`
forks a child per program, at most two at once, which runs the checkers with
its standard streams on `/dev/null` and sends the result back over a pipe. The
server kills a child when its program changes, at shutdown, and after 60
seconds. The child also sets an alarm a little past that limit, so it ends
even if the server dies first. There is no `fork` on Windows, so a Windows
build runs no constant-time check.

## Layout

```
lang/                positions, ranges, diagnostics, codes, URIs
jasmin/              the adapter over the Jasmin library: parse, recovery,
                     typing, the constant-time checkers
engine/              documents, jasmin.json, inference, the index, the resolver,
                     completion, signature help, rename
lsp/                 JSON-RPC framing and LSP message types
controller/          request handlers, capabilities, the debounce, the
                     constant-time checks in child processes
lsp-server/native/   the jasmin-lsp executable
compiler/            jasmin-lsp check
editor/code/         the VS Code extension
editor/zed/          the Zed extension and its queries
test/                cram suites and the comparisons with the compiler
fuzz/, bench/        the fuzzers and the benchmark
vendor/              the script that assembles the Jasmin library
scripts/             CI and release scripts
```
