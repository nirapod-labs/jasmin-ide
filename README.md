<div align="center">

# Jasmin IDE

A language server for [Jasmin](https://github.com/jasmin-lang/jasmin), with
extensions for VS Code and Zed.

[![build](https://github.com/nirapod-labs/jasmin-ide/actions/workflows/build.yml/badge.svg)](https://github.com/nirapod-labs/jasmin-ide/actions/workflows/build.yml)
[![license](https://img.shields.io/badge/license-MIT-blue.svg)](LICENSE)

[User guide](docs/user-guide.md) · [Diagnostics](docs/diagnostics.md) · [Development](docs/development.md) · [Changelog](CHANGES.md)

</div>

Jasmin IDE parses and types your code with the Jasmin compiler's own library.
Its errors are the compiler's errors, at the compiler's places.

| Feature | Details |
|---|---|
| Diagnostics | Parse errors, type errors and compiler warnings, each with a stable [code](docs/diagnostics.md) |
| Navigation | Go to definition, references, highlights, outline, and go to file on a `require` |
| Completion | Names in scope, types, intrinsics after `#`, and paths inside `require "..."` |
| Hover | Declarations with their doc comments, and intrinsic signatures |
| Signature help | Function and intrinsic calls |
| Rename | Across every file of the project, refused on a clash |
| Projects | Architecture and include paths inferred from the source tree, with an optional `jasmin.json` |

## Install

No release is out yet. Build the server from source:

```sh
git clone https://github.com/nirapod-labs/jasmin-ide.git
cd jasmin-ide
opam switch create jasmin-ide --empty
make deps
make build
```

Then install the extension for your editor, as the
[user guide](docs/user-guide.md#install) shows for VS Code and Zed.

## Scope

The server checks a program up to the end of the compiler's preprocessing. It
does not check safety, constant time or speculative constant time, so a clean
file says nothing about them. It runs no code from your files, uses no network
and sends no telemetry.

## Contributing

Read [CONTRIBUTING.md](CONTRIBUTING.md) before opening a pull request. The
[development guide](docs/development.md) covers the build, the tests and the
comparisons with `jasminc`. Report security problems privately, as
[SECURITY.md](SECURITY.md) describes.

Questions about Jasmin itself go to the
[Formosa-Crypto Zulip](https://formosa-crypto.zulipchat.com/).

## License

MIT. See [LICENSE](LICENSE) and [NOTICE.md](NOTICE.md).
