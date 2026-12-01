# Jasmin IDE

Jasmin IDE is a language server that provides IDE functionality for writing
[Jasmin](https://github.com/jasmin-lang/jasmin) programs. You can use it with
any editor that supports the
[Language Server Protocol](https://microsoft.github.io/language-server-protocol/)
(VS Code, Zed).

Jasmin IDE features include go-to-definition, find-all-references, hover, code
completion, signature help and project-wide rename. It checks your code with
the Jasmin compiler's own library, so its diagnostics are the compiler's, each
with a stable code. It also works out the architecture and include paths of a
project from its source tree.

Internally, Jasmin IDE is structured as a set of OCaml libraries for
analysing Jasmin code. See [Layout](docs/development.md#layout) in the
development guide.

[![build](https://github.com/nirapod-labs/jasmin-ide/actions/workflows/build.yml/badge.svg)](https://github.com/nirapod-labs/jasmin-ide/actions/workflows/build.yml)

## Quick Start

See [Install](docs/user-guide.md#install) in the user guide.

## Documentation

If you want to **contribute** to Jasmin IDE, check out
[CONTRIBUTING.md](CONTRIBUTING.md), or see the
[development guide](docs/development.md) for how things work under the hood.

If you want to **use** Jasmin IDE with your editor of choice, check
[the user guide](docs/user-guide.md). It also covers projects, `jasmin.json`
and the known limits.

## Security and Privacy

See [SECURITY.md](SECURITY.md). The server runs no code from your files, uses
no network and sends no telemetry.

## Communication

For bugs and feature requests, use the [issue tracker](../../issues).

For questions about Jasmin, join the Formosa-Crypto Zulip:

https://formosa-crypto.zulipchat.com/

## Quick Links

* Jasmin: https://github.com/jasmin-lang/jasmin
* Jasmin documentation: https://jasmin-lang.readthedocs.io
* Diagnostics reference: [docs/diagnostics.md](docs/diagnostics.md)
* Changelog: [CHANGES.md](CHANGES.md)

## License

Jasmin IDE is distributed under the terms of the MIT license.

See [LICENSE](LICENSE) and [NOTICE.md](NOTICE.md) for details.
