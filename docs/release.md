# Cutting a release

A release is one version of the server and both editor extensions. CI builds
it from one tag and publishes every file with its SHA-256 and a build
attestation.

Nothing has been released yet. The build workflow runs on every push to `main` and on every pull request. The
release workflow runs on a `v*` tag and has never run. The nightly workflow
runs the same build, `dist.yml`, every day for the version `0.0.0-nightly`,
so a broken release build shows up long before anyone tags. Publishing to the
VS Code Marketplace and Open VSX also needs publisher accounts, and those
don't exist yet. The publishing jobs stay off until the repository variable
`PUBLISH_ENABLED` is `true`.

## The version

One version, `0.MINOR.PATCH` until 1.0, lives in four files:
`controller/version.ml`, `editor/code/package.json`,
`editor/zed/extension.toml` and `editor/zed/Cargo.toml`. They must agree.
`set-version.sh` also updates `editor/zed/Cargo.lock`, so it writes five. The
server reports its version in every `initialize` reply, and the VS Code
extension warns when the two differ.

```
sh scripts/set-version.sh 0.2.0     # writes all five and checks them
sh scripts/check-version.sh 0.2.0   # or make version-check, the first step of make ci
```

## Steps

1. Set the version. Move the fragments under `changes/` into a new section of
   `CHANGES.md`, delete them, and commit.
2. Merge to `main` and wait until `ci-ok` passes on the merge commit.
3. Tag that commit `v<version>` and push the tag.
4. Approve the run in the `release` environment when GitHub asks. When the
   run ends, check that the attestation jobs passed, then publish the draft.

## What the tag runs

`release.yml` runs these jobs in order. A failed job stops every job after
it.

1. **Verify the tag.** The tagged commit must be on `main`,
   `scripts/check-version.sh` must accept the tag's version, and `ci-ok` must
   have passed on that commit.
2. **Approve.** Nothing builds until a reviewer approves in the `release`
   environment.
3. **Build.** `dist.yml` does the work, as the next section describes.
4. **Attest.** The workflow attests every release file, then runs `gh
   attestation verify` on each one. Setting the repository variable
   `ATTEST_ENABLED` to `false` skips both jobs.
5. **Draft.** The workflow creates a draft GitHub release with every file
   and generated notes. The draft doesn't wait for the attestation jobs, so
   check them before you publish. The workflow never publishes the draft.
6. **Publish.** The VSIX packages go to the VS Code Marketplace and Open VSX
   only when `PUBLISH_ENABLED` is `true` and a reviewer approves in the
   `publish` environment. The Zed extension goes to its registry by hand.

## The build

`release.yml` calls `dist.yml` with the tag's version, and `nightly.yml`
calls it with `0.0.0-nightly`. It needs no tag.

1. An Alpine container builds each Linux server, one on an x86-64 runner and
   one on an arm64 runner, linked statically against musl. An arm64 macOS
   runner builds the macOS server with `libgmp.a` linked in. Every server
   builds twice in the same run, as the double build below explains.
2. Each build checks what the binary links. On Linux `ldd` must report a
   static executable. On macOS `otool -L` may list `libSystem` and nothing
   else. Anything more stops the build.
3. Each binary checks a Jasmin corpus on its own platform with
   `scripts/corpus-smoke.sh`. Every file must get a verdict.
4. The packaging job validates the VS Code extension, builds the Zed module,
   packages the VSIX files and makes the source tarball. It writes
   `SHA256SUMS` and checks it with `sha256sum -c`.

## The files

| File | Made by |
|---|---|
| `jasmin-lsp-<version>-linux-x86_64`, `-linux-aarch64` | an Alpine container, static against musl |
| `jasmin-lsp-<version>-macos-aarch64` | a macOS runner, with `libgmp.a` linked in |
| `jasmin-lsp-<version>-src.tar.gz` | `git archive` of the tagged commit |
| `jasmin-ide-<version>-<target>.vsix` and `-universal.vsix` | `editor/code/scripts/package-vsix.mjs` |
| `jasmin-ide-zed-<version>.wasm` and `extension.toml` | the Zed extension, built for `wasm32-wasip2` |
| `<file>.sha256` beside each server binary, and `SHA256SUMS` | the packaging job |

GMP is linked statically under the LGPL, so `NOTICE.md` ships in the source
tarball.

## Building one platform by hand

CI doesn't use these targets. They build and check one platform on your own
machine.

```
make release-static RELEASE_DIR=<dir>    # the server for this host
make release-sums release-verify-sums RELEASE_DIR=<dir>
```

`make release` does both. `scripts/build-static.sh <platform> <file>` builds
into a temporary name, runs `scripts/check-linked.sh` on the result, and
moves the binary into place only when the check passes. On a host that can't
build the platform, for lack of a container runtime, an image or `libgmp.a`,
the script stops and says which. It never writes a dynamic binary under a
static name.

## Checksums

`SHA256SUMS` has one sorted line per file, in the format `sha256sum -c` and
`shasum -a 256 -c` read. A user needs nothing from this repository to check a
download. Each `<file>.sha256` holds the same line for one file.

`sh scripts/checksums.sh verify <dir>` reads the list back. Every line must
be well formed, every file it names must be present and match, no name may
appear twice, and every file in the directory must be listed. The script
prints `ok <name>` per file and exits 1 on any problem.

A digest says the bytes didn't change. It says nothing about who built them.
For that, `gh attestation verify <file> --repo nirapod-labs/jasmin-ide`
checks that a build of this repository made the file.

## The double build

Nobody has shown yet that two builds of one commit give the same bytes. CI
builds each server twice in one run and prints both digests, followed by
`identical bytes` or `bytes differ`. It doesn't fail on a difference. To
compare two separate checkouts, check out the tag twice, assemble
`vendor/jasmin` in both, and run:

```
make release-double-build TREE_A=../tree-a TREE_B=../tree-b
```

Both trees must be clean and at the same commit. Each one builds the server
in the release profile, with `SOURCE_DATE_EPOCH` set to the commit's time,
and a source tarball. `JIDE_LINK_FLAGS` adds link flags, and
`JIDE_SRC_PREFIX` sets the tarball's prefix.
`.artifacts/double-build/double-build.txt` records the digest and size of
each file in both passes. For a file that differs, it also records how many
bytes differ, the first offset, and whether either tree's path appears
inside. An embedded path is the usual cause. The target fails on any
difference.

Until a double build shows identical bytes, a release promises pinned inputs
and an attested build. It doesn't promise identical bytes.
