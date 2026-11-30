An entry from a public corpus that requires .jinc files.

768/jmlkem.jazz requires 768/params.jinc and ../common/mlkem.jinc. That file
requires indcpa.jinc and verify.jinc, and from there the requires reach
the rest of the ML-KEM unit and the Keccak files bound to `Keccak`. Typing
threads one environment through them. A require adds the items of its file,
and an item that fails leaves the environment it found, so a require that
does not resolve is reported at the require. A diagnostic whose span
indexes a required file is reported against that file and not on the
entry, so this verdict is the entry's own. required-file.t records where
such a diagnostic goes. A file two requires reach is entered once, as the
compiler enters it once.

The corpus is not in this repository. The rows are written against
formosa-libjade, and `make context CORPUS=<formosa-libjade checkout>` runs
them.

  $ unit=$JASMIN_CONTEXT_CORPUS/src/mlkem/avx2/sct
  $ keccak=$JASMIN_CONTEXT_CORPUS/src/fips202
  $ lsp=$PWD/../../lsp-server/native/main.exe
  $ (cd $unit/768 && $lsp check -I Keccak=$keccak jmlkem.jazz); echo "status $?"
  jmlkem.jazz: ok
  status 0
