# User guide

Jasmin IDE is a language server, `jasmin-lsp`, with extensions for VS Code and
Zed. It parses and types your code with the Jasmin compiler's library, so its
errors are the compiler's.

## Install

No release is out yet. Build the server, then install an extension from this
repository.

### Server

You need opam.

```sh
git clone https://github.com/nirapod-labs/jasmin-ide.git
cd jasmin-ide
opam switch create jasmin-ide --empty
make deps
make build
```

The first build fetches the pinned Jasmin release. The server lands at
`_build/install/default/bin/jasmin-lsp`.

### VS Code

You need Node.js and pnpm. Package the extension with the server inside it,
then install the package:

```sh
cd editor/code
pnpm install --frozen-lockfile
pnpm run bundle
node scripts/package-vsix.mjs darwin-arm64 ../../_build/install/default/bin/jasmin-lsp
code --install-extension .artifacts/jasmin-ide-darwin-arm64-0.1.0.vsix
```

On Linux, write `linux-x64` or `linux-arm64` for `darwin-arm64`. Reload any
open VS Code window afterwards.

### Zed

You need rustup with the `wasm32-wasip2` target:

```sh
rustup target add wasm32-wasip2
```

Run `zed: install dev extension` and pick the `editor/zed` folder. Then give
Zed the server's path in `settings.json`:

```json
{
  "lsp": {
    "jasmin-lsp": {
      "binary": { "path": "/path/to/jasmin-ide/_build/install/default/bin/jasmin-lsp" }
    }
  }
}
```

Zed builds the extension with the first `cargo` on its `PATH`. If that cargo is
Homebrew's, the build stops at `wasm32-wasip2`. Start Zed from a shell with
`~/.cargo/bin` first on `PATH`.

## Projects

A project needs no configuration. For each entry, the server works out the
two things `jasminc` takes on its command line.

**Architecture.** A folder or file name in the entry's path decides it.

| Architecture | Names |
|---|---|
| x86-64 | `x86_64`, `x86-64`, `amd64`, `x64`, `avx`, `avx2`, `avx512`, `sse`, `sse4`, `bmi`, `bmi2`, `shani`, `sha-ni`, `intel` |
| armv8a | `aarch64`, `arm64`, `armv8`, `armv8a`, `armv8-a`, `neon`, `a64` |
| arm-m4 | `m4`, `arm-m4`, `cortex-m4`, `armv7m`, `armv7-m`, `thumb` |
| riscv | `riscv`, `risc-v`, `rv32`, `rv32im`, `rv32imc`, `rv64` |

A name matches a whole folder or file name, or a part of one split at `-`, `_`
or `.`. So `x86_64-avx2.jazz` and `src/aarch64/` both match, and a bare `arm`
matches nothing. Without such a name, the intrinsics the code calls decide.
Code with neither is checked as x86-64, `jasminc`'s default.

**Include paths.** For `from NAME require "f.jinc"`, the server binds `NAME` to
the project folder holding every file required through it, or the most of them
when a path is missing, so a typo in one `require` breaks only that one. When
several
folders qualify, an entry named for an architecture takes the folder named for
it, and a portable entry takes the folder named for none. Any tie left goes to
the folder sharing most name parts with the entry, so
`units/x86_64-avx2.jazz` gets `src/x86_64/avx2` over `src/x86_64/shani`.

**Context.** A `.jinc` file is checked inside the first entry that requires
it, directly or through other files. The server types the entry up to that
`require`, then the file in that environment, with the entry's architecture
and include paths. A file no entry requires is checked alone.

### `jasmin.json`

For anything the tree can't say, put a `jasmin.json` at the project root. Every
field is optional.

```jsonc
{
  "jasmin": ">=2026.09",
  "entry": ["units/*.jazz"],
  "dependencies": {
    // A library beside the project.
    "Keccak": "../libjade/src/fips202",
    // One folder per architecture.
    "Word": { "x86-64": "../word-intel", "armv8a": "../word-arm" }
  },
  "doit": true
}
```

| Field | Default | Meaning |
|---|---|---|
| `jasmin` | any version | Compiler versions the code needs. A bare version is a minimum, and `>=2026.03 <2026.10` is a range. |
| `entry` | every `.jazz` file | Files to compile, as paths or globs with `*`, `?` and `**`. Use it to leave out tests that must fail. |
| `dependencies` | inferred | Folder for each `from NAME`, for libraries outside the project. A name can take one folder per architecture. |
| `doit` | `false` | Run the constant-time checks as `jasmin-ct --doit`: only DOIT instructions may take secrets, and the program is checked after instruction lowering. |

Paths are relative to `jasmin.json`, and `//` and `/* */` comments are fine.
Each source file uses the nearest `jasmin.json` above it, so a folder with its
own is a separate project. VS Code checks the file against its schema as you
type, and the Zed extension hands the same schema to Zed's JSON server.

`JASMINPATH` binds after `dependencies`, as it does for `jasminc`. The server
infers a folder only for a name neither of them binds.

## Features

- **Diagnostics.** Parse errors, type errors and compiler warnings, checked
  again shortly after you stop typing. Each carries a code that links to its
  entry in [the diagnostics reference](diagnostics.md). Unused variables are
  faded, deprecated features struck through, and a duplicate points at the
  first declaration.
- **Navigation.** Go to definition, find references, document highlights and
  the outline. Go to definition on a `require` path opens that file. A cursor
  right after a name counts as on it.
- **Hover.** A declaration as written, its doc comment, and the compiler's
  typed form when that adds something. After `#`, an intrinsic's signature.
- **Completion.** Keywords, types and names that fit the position, case
  insensitive. After `#`, the intrinsics of the file's architecture. Inside
  `require "`, the folders and Jasmin files beside the document, and after
  `from NAME require "`, those under `NAME`'s folder.
- **Signature help.** Function and intrinsic calls.
- **Rename.** Across every file of the project. A rename that would clash with
  another declaration is refused, and the message names it.
- **Constant-time checks.** The server has the checkers of `jasmin-ct` built
  in. When an export function carries `#[ct = "..."]`, it runs the
  constant-time checker on the program. When one carries `#[sct = "..."]`, it
  runs that checker, which reads the SCT signature, and the speculative one of
  `jasmin-ct --sct` as well, as libjade does. In a program that
  exports nothing, any function's annotation counts. The program is the entry a
  `.jinc` is checked in, with the unsaved text of open files, and it is
  checked once it types, in a separate process, two programs at a time. A
  finding shows in the file it lies in, open or not, and moves with your edits
  until the next result. Editing the code it points at removes it. A program
  none of whose files holds `ct =` or `sct =` is never checked.

## Editor settings

**VS Code.** `Jasmin: Restart server` restarts the server, and
`Jasmin: Show server log` opens its output channel.

| Setting | Default | Effect |
|---|---|---|
| `jasminIde.server.path` | `""` | Server to run. Empty means the bundled one, then `jasmin-lsp` on `PATH`. |
| `jasminIde.server.args` | `[]` | Extra arguments for the server. |
| `jasminIde.diagnostics.delay` | `250` | Milliseconds to wait after a change before checking again, 50 to 1000. Applies after a restart. |
| `jasminIde.constantTime.check` | `"auto"` | `auto` runs the constant-time checks a program's annotations ask for, `off` runs none. Applies at once. |
| `jasminIde.trace.server` | `"off"` | Protocol trace in the output channel: `off`, `messages` or `verbose`. |

If another extension claims `.jazz` files, add
`"files.associations": { "*.jazz": "jasmin-crypto" }` to your settings.

**Zed.** Next to `binary`, `initialization_options` takes the same two
settings, as
`{ "diagnostics": { "delay": 250 }, "constantTime": { "check": "auto" } }`.
They apply when the server starts. The server starts with your shell's
environment, so it sees an opam switch or `JASMINPATH` set there.

## Command line

`jasmin-lsp check` runs the same parse and typing without an editor:

```sh
jasmin-lsp check --arch armv8a -I Word=src/aarch64 units/aarch64.jazz
```

It infers nothing. It takes `--arch`, `--call-conv` and `-I NAME=PATH` as
`jasminc` does, prints one line per diagnostic, and exits with 0 when no file
has an error, 1 when one does and 2 for a bad command line. It runs no
constant-time check; `jasmin-ct` does that.

## Known limits

- No safety checker, and `requires` contracts are not checked.
- The constant-time checks run without `--infer` or `--slice`. Each checker
  stops at its first error, as `jasmin-ct` does, so the next one shows once
  that one is fixed. A check that runs past 60 seconds is stopped, and the
  file says so. A server built for Windows runs no constant-time check.
- Checks stop at the end of the compiler's preprocessing, except the
  constant-time checks with `doit`, which go on to instruction lowering. No
  assembly, no later pass.
- A syntax error hides type errors inside the item it broke. Items the parser
  kept are still typed.
- The server speaks the Jasmin version it was built with.
- The editor doesn't yet show which architecture and folders the server
  picked, and problems in `jasmin.json` show only as far as the schema checks
  them.
- Code with no architecture name and no intrinsic is checked as x86-64, even
  when written for another architecture. Name the folder or the file.

## Troubleshooting

- **No highlighting.** Another extension may claim `.jazz`, as above. In Zed,
  the grammar may have failed to build. Check the extension host log.
- **No diagnostics.** Open `Jasmin: Show server log` in VS Code, or the
  extension host log in Zed. A server that can't be found says so and names
  the setting to fix.
- **The server exits at once.** Run `jasmin-lsp check` on the file to see the
  error without an editor.
