# Changelog

Every change that a user can see is recorded here, in the section of the
release that carries it. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and the version
numbers follow `0.MINOR.PATCH` until 1.0.

## Where these entries come from

Entries are not written here by hand. After the first release, each change
adds one file under `changes/`, named `<area>-<short-slug>.md`, with the area
one of `server`, `vscode`, `zed` or `grammar`. When a release is cut, the
fragments are moved into a new section below by hand and the fragment files
are removed. `changes/README.md`
gives the shape of a fragment.

A fragment says what a user sees, in one or two plain sentences, without
identifiers or tool names.

## [Unreleased]

No release has been tagged. The fragments in `changes/` are collected here
when one is.
