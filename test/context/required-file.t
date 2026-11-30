A diagnostic that belongs to a required file.

This entry requires consts.jinc without params.jinc before it, so the file
holds the error jinc-alone.t records, at consts.jinc:73:18. The digest pins
the copy, so the row goes red when the corpus stops holding these bytes. A
diagnostic keeps the span of the file it is in: the line below names
consts.jinc, and its column counts that file's bytes. The compiler reports
the same place and exits 1. The entry's own summary stays `entry.jazz: ok`,
because the entry has no error of its own, and the status is 1 because the
check did not come out clean.

The last line counts the diagnostic lines in consts.jinc, the ones that
begin `consts.jinc:<line>:`, and not the summary line.

  $ unit=$JASMIN_CONTEXT_CORPUS/src/mlkem/avx2/sct
  $ lsp=$PWD/../../lsp-server/native/main.exe
  $ digest() { (sha256sum "$1" 2>/dev/null || shasum -a 256 "$1") | cut -d' ' -f1; }
  $ mkdir required && cp $unit/common/consts.jinc required/
  $ echo 'require "consts.jinc"' > required/entry.jazz
  $ digest required/consts.jinc
  7c914d3c3650538f834b171c5ce647ae366587c0a7abe52f099c525c451a0b5e
  $ (cd required && $lsp check entry.jazz) > out.txt 2>&1; echo "status $?"
  status 1
  $ cat out.txt
  consts.jinc:73:18: typing: unknown variable: `MLKEM_Q'
  entry.jazz: ok
  $ grep -c '^consts\.jinc:[0-9]' out.txt
  1
