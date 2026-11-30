The same .jinc behind an entry that declares the parameters first.

This is the context the engine builds for a .jinc an entry requires, written
by hand. An entry made for the test sits in 768/ beside its params.jinc,
which requires ../common/params.jinc. It requires params.jinc, then
../common/consts.jinc, then uses jdmontx16, which consts.jinc declares. The
three .jinc files are corpus files copied unchanged into the same layout,
and the digest pins consts.jinc, so the row cannot drift onto other bytes.

The use makes the verdict say something about the file. A require whose
items fail leaves the environment it found, so if consts.jinc failed
anywhere, jdmontx16 would be unknown. The second check is the control: the
same entry over a copy where the first MLKEM_Q, at 73:18, is MLKEM_NOPE.
The check then reports the file's own error at that token and exits 1. The
entry itself stays `ok`, because nothing in it is wrong. The compiler
reports the same place for the same bytes and stops there.

  $ unit=$JASMIN_CONTEXT_CORPUS/src/mlkem/avx2/sct
  $ lsp=$PWD/../../lsp-server/native/main.exe
  $ digest() { (sha256sum "$1" 2>/dev/null || shasum -a 256 "$1") | cut -d' ' -f1; }
  $ for d in scoped scoped/control; do mkdir -p $d/768 $d/common; cp $unit/768/params.jinc $d/768/; cp $unit/common/params.jinc $unit/common/consts.jinc $d/common/; done
  $ cat > scoped/768/entry.jazz <<'EOF'
  > require "params.jinc"
  > require "../common/consts.jinc"
  > fn probe() -> reg u16 {
  >   reg u16 x;
  >   x = jdmontx16[0];
  >   return x;
  > }
  > EOF
  $ cp scoped/768/entry.jazz scoped/control/768/
  $ sed -i.orig '73s/MLKEM_Q/MLKEM_NOPE/' scoped/control/common/consts.jinc && rm scoped/control/common/consts.jinc.orig
  $ digest scoped/common/consts.jinc
  7c914d3c3650538f834b171c5ce647ae366587c0a7abe52f099c525c451a0b5e
  $ (cd scoped/768 && $lsp check entry.jazz); echo "status $?"
  entry.jazz: ok
  status 0
  $ digest scoped/control/common/consts.jinc
  4f07824747457cc756fdf037dda03ae5a53672b065a71b462ad21d7216b76c5d
  $ (cd scoped/control/768 && $lsp check entry.jazz); echo "status $?"
  ../common/consts.jinc:73:18: typing: unknown variable: `MLKEM_NOPE'
  entry.jazz: ok
  status 1
