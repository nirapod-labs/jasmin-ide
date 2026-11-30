A .jinc checked on its own.

common/consts.jinc uses the parameters MLKEM_Q and MLKEM_N, which
params.jinc declares before the file is required. Checked on its own, no
such parameter is in scope, so the declaration of jqx16 fails and the file
does not type. The check reports one diagnostic for the item, at its first
use of MLKEM_Q. The column is the byte column, counted from 1. The row
checks a copy of the file in a directory with no entry, so no entry
requires it. jinc-in-context.t records the same file checked under its
entries, where it is clean.

  $ unit=$JASMIN_CONTEXT_CORPUS/src/mlkem/avx2/sct
  $ lsp=$PWD/../../lsp-server/native/main.exe
  $ mkdir alone && cp $unit/common/consts.jinc alone/
  $ (cd alone && $lsp check consts.jinc); echo "status $?"
  consts.jinc:73:18: typing: unknown variable: `MLKEM_Q'
  consts.jinc: 1 error
  status 1
