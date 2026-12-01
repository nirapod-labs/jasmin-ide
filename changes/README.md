# Changelog fragments

Fragments start after the first release. Until then a change adds none.

One file per change, named `<area>-<short-slug>.md`, with the area one of
`server`, `vscode`, `zed` or `grammar`. When a release is cut, the person
cutting it moves the fragments into a new section of `CHANGES.md` and deletes
the files.

Example, `changes/server-diagnostics.md`:

```markdown
- Report diagnostics for a file that has a syntax error, for its other
  items.
```

Fragments are plain sentences, in British English, without identifiers or
tool names. A fragment says what a user sees, not how it was implemented.
