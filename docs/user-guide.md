# User guide

Jasmin IDE is editor support for the [Jasmin](https://github.com/jasmin-lang/jasmin)
language: a language server, `jasmin-lsp`, and an extension each for VS Code
and Zed. The server parses and types your files with the Jasmin compiler's own
library, so its errors are the compiler's, at the compiler's places.

## What you get

- Highlighting, comments and brackets for `.jazz` and `.jinc`, from each
  editor's grammar. These work with the server stopped.
- Diagnostics for every open document: parse errors, typing errors and the
  compiler's warnings, checked again a short delay after you stop typing. Each
  has a stable code, such as `unknown-variable`, that your editor links to its
  explanation in [the diagnostics page](diagnostics.md); an unused variable is
  drawn faded, a deprecated feature struck through, and a duplicate declaration
  points at the first one.
- Go to definition, find references, hover and the document outline. Go to
  definition on the path in a `require` opens the file it names.
- Completion of keywords, types and the names in scope, and signature help
  for function and intrinsic calls.
- Completion of the path in a `require`: type `require "` and the server lists
  the directories and the `.jinc` and `.jazz` files beside the document, and
  keeps listing as you go into a directory (`../lib/`). After
  `from NAME require "` it lists the directory `NAME` is bound to, and after
  `from` it offers the names you have bound. Hidden entries, `_build` and the
  document itself are left out, and a file the document already requires comes
  last.
- Rename across every file of the project that uses the name. A rename that
  would clash with another declaration is refused, and the message says
  which one.

Document highlights light every use of the name under the cursor in the same
file. Workspace symbols and semantic tokens are not offered yet.

A cursor just after a name counts as on it, so go to definition, hover,
references, highlights and rename work right after you type the name.

## Installing

No release has been published, so for now you build the server yourself and
point your editor at it. You need opam.

```
git clone <this repository>
cd jasmin-ide
opam switch create jasmin-ide --empty
make deps
make build
```

The first build downloads the pinned Jasmin release once. The server is then
at `_build/install/default/bin/jasmin-lsp` (the same file as
`_build/default/lsp-server/native/main.exe`). To try it without an editor:

```
jasmin-lsp check path/to/file.jazz
```

`check` takes `--arch NAME`, `--call-conv NAME` and any number of
`-I NAME=PATH`. It prints one line per diagnostic and a summary line per
file, and exits 0 when no file has an error, 1 when one does, 2 when the
command line is wrong.

`opam install .` from a clone builds the server against the released `jasmin`
opam package instead and installs `jasmin-lsp` into the switch.

## VS Code

The extension registers the language `jasmin-crypto` for `.jazz` and `.jinc`.
It looks for the server in `jasminIde.server.path`, then in its own
installation directory (where a platform package will put it), then on
`PATH`.

Two commands: `Jasmin: Restart server` restarts it with the current settings,
and `Jasmin: Show server log` opens the `Jasmin IDE` output channel.

| Setting | Default | Effect |
|---|---|---|
| `jasminIde.server.path` | `""` | The server to run. A path that names no file is an error. |
| `jasminIde.server.args` | `[]` | Extra arguments for the server. |
| `jasminIde.diagnostics.delay` | `250` | Milliseconds to wait after a change before checking again, from 50 to 1000. |
| `jasminIde.trace.server` | `"off"` | Protocol trace in the output channel: `off`, `messages` or `verbose`. |

The extension warns once when its version and the server's differ. If another
extension claims `.jazz` and nothing is highlighted, add:

```json
"files.associations": { "*.jazz": "jasmin-crypto" }
```

## Zed

The extension `jasmin-ide` registers the tree-sitter grammar `jasmin` and the
language server `jasmin-lsp`. Its highlight, bracket, outline, indent and
text-object queries ship with it. This build can't download a server, so name
yours:

```json
{
  "lsp": {
    "jasmin-lsp": {
      "binary": { "path": "/home/you/.opam/jasmin-ide/bin/jasmin-lsp" },
      "initialization_options": { "diagnostics": { "delay": 250 } }
    }
  }
}
```

`binary.arguments` and `binary.env` go to the server as given, and
`diagnostics.delay` is its only initialization option. The server starts with
your shell's environment, so it sees an opam switch or `JASMINPATH` set
there.

## Projects

A project needs no configuration. For each entry the server works out the two
things `jasminc` takes on its command line.

**Architecture.** A folder or file name in the entry's path decides it.

| Architecture | Names |
|---|---|
| x86-64 | `x86_64`, `x86-64`, `amd64`, `x64`, `avx`, `avx2`, `avx512`, `sse`, `sse4`, `bmi`, `bmi2`, `shani`, `sha-ni`, `intel` |
| armv8a | `aarch64`, `arm64`, `armv8`, `armv8a`, `armv8-a`, `neon`, `a64` |
| arm-m4 | `m4`, `arm-m4`, `cortex-m4`, `armv7m`, `armv7-m`, `thumb` |
| riscv | `riscv`, `risc-v`, `rv32`, `rv32im`, `rv32imc`, `rv64` |

A name counts as a whole folder name or a part split by `-`, `_` or `.`, so
`x86_64-avx2.jazz` and `src/aarch64/` both count. A bare `arm` names nothing.
With no such name, the intrinsics the code calls decide. Code that has neither
is checked as x86-64, `jasminc`'s default.

**Include paths.** `from NAME require "f.jinc"` binds `NAME` to the project
folder that holds every file required through it. When several folders do, an
entry named for an architecture takes the folder named for it, and a portable
entry takes the one named for none. A remaining tie goes to the folder that
shares most name parts with the entry, so `units/x86_64-avx2.jazz` gets
`src/x86_64/avx2` over `src/x86_64/shani`.

A `.jinc` file takes both from the entry it is checked in.

### `jasmin.json`

Put a `jasmin.json` at the project root for anything the tree can't say. Every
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
  }
}
```

| Field | Default | Meaning |
|---|---|---|
| `jasmin` | any version | Compiler versions the code needs. A bare version is a minimum, and `>=2026.03 <2026.10` is a range. |
| `entry` | every `.jazz` file | Files to compile, as paths or globs with `*`, `?` and `**`. Use it to leave out tests that must fail. |
| `dependencies` | inferred | Folder for each `from NAME`, for libraries outside the project. A name can take one folder per architecture. |

Paths are relative to `jasmin.json`, and the file takes `//` and `/* */`
comments. Each source file uses the nearest `jasmin.json` above it, so a
folder with its own is a separate project.

`JASMINPATH` binds after `dependencies`, as it does for `jasminc`. The server
infers a folder only for a name neither of them binds.

`jasmin-lsp check` infers nothing. It takes `--arch`, `--call-conv` and `-I`,
like `jasminc`.

## How a `.jinc` file is checked

A `.jinc` file usually relies on what the file requiring it set up first, so
checking it alone reports errors that aren't real. An entry file is checked
on its own. Any other file is checked in the context of the first entry that
requires it, directly or through other files: the entry is typed up to that
`require`, and the file is typed in that environment. A file no entry
requires is checked on its own. The server looks for entries under the
nearest `jasmin.json`, or under the workspace root without one.

## Known limits

- No safety, constant-time or speculative constant-time checking. A clean
  file here says nothing about either.
- The server checks up to the end of the compiler's preprocessing. It shows no
  assembly and no later pass.
- Only `.jazz` and `.jinc`.
- Release builds are planned for Linux x86-64, Linux aarch64 and macOS arm64.
  A server you build elsewhere works if you point the editor at it.
- A syntax error hides type errors inside the item it broke. Items the parser
  could keep are still typed.
- The server speaks the Jasmin version it was built against. Another version
  with different syntax needs a server built against it.
- The editor doesn't show which architecture and folders the server picked.
  Problems in `jasmin.json` show only as far as its schema checks them.
- Without a folder name or an intrinsic to go by, code is checked as x86-64,
  even code written for another architecture. Name the folder or the file.

## When something is wrong

- Nothing highlights: another extension may claim `.jazz` (see above), or in
  Zed the grammar didn't build.
- No diagnostics: look at the `Jasmin IDE` output channel in VS Code, or the
  extension host log in Zed. A server that can't be found says so and names
  the setting to fix.
- The server exits at once: run `jasmin-lsp check` on the file. It uses the
  same parse and the same typing.
