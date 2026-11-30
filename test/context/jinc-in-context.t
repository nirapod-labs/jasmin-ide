The same .jinc named as a document under its entries.

common/consts.jinc uses MLKEM_Q and MLKEM_N, and nothing in it requires
params.jinc. The parameters arrive through the files that require it: each
of 512/, 768/ and 1024/ holds a jmlkem.jazz that requires its own
params.jinc and then ../common/mlkem.jinc, which reaches consts.jinc. The
engine checks a file like this in the context of the first entry that
requires it, typed up to that require.

Entries are searched under the nearest project file, so the row copies the
unit and puts an empty jasmin.project at its top, as a user opening the
unit would. Without one the search stays in common/, which holds no entry
that requires consts.jinc, and the file is checked alone.

  $ unit=$JASMIN_CONTEXT_CORPUS/src/mlkem/avx2/sct
  $ keccak=$JASMIN_CONTEXT_CORPUS/src/fips202
  $ lsp=$PWD/../../lsp-server/native/main.exe
  $ digest() { (sha256sum "$1" 2>/dev/null || shasum -a 256 "$1") | cut -d' ' -f1; }
  $ cp -R $unit ctx && touch ctx/jasmin.project
  $ digest ctx/common/consts.jinc
  7c914d3c3650538f834b171c5ce647ae366587c0a7abe52f099c525c451a0b5e
  $ (cd ctx && $lsp check -I Keccak=$keccak common/consts.jinc); echo "status $?"
  common/consts.jinc: ok
  status 0
  $ (cd ctx/768 && $lsp check -I Keccak=$keccak jmlkem.jazz); echo "status $?"
  jmlkem.jazz: ok
  status 0
