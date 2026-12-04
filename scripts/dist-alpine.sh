#!/bin/sh
set -eu

apk add --no-cache build-base musl-dev gmp-dev pkgconf bash \
	opam tar bzip2 curl git ca-certificates coreutils
apk info -v

cp -a /src /work
cd /work
opam init --bare --disable-sandboxing --no-setup
opam switch create jasmin-ide --packages=ocaml-base-compiler.4.14.4
opam install --switch jasmin-ide --locked --deps-only --no-depexts -y ./jasmin-lsp.opam.locked
opam install --switch jasmin-ide --deps-only --no-depexts -y ./vendor/requirements.opam
sh vendor/fetch.sh
printf '(lang dune 3.24)\n(env (_ (link_flags (-ccopt -static -ccopt -no-pie))))\n' >/tmp/dune-workspace

for pass in 1 2; do
	opam exec --switch jasmin-ide -- dune build --root . --profile release \
		--build-dir "/tmp/build-$pass" --workspace /tmp/dune-workspace -j 4 \
		lsp-server/native/main.exe
	cp "/tmp/build-$pass/default/lsp-server/native/main.exe" "/tmp/server-$pass"
done
chmod 755 /tmp/server-1 /tmp/server-2

one=$(sha256sum /tmp/server-1 | cut -d' ' -f1)
two=$(sha256sum /tmp/server-2 | cut -d' ' -f1)
printf 'double build: %s %s\n' "$one" "$two"
if [ "$one" = "$two" ]; then
	printf 'double build: identical bytes\n'
else
	printf 'double build: bytes differ\n'
fi
printf 'size: %s bytes\n' "$(wc -c </tmp/server-1 | tr -d ' ')"

report=$(ldd /tmp/server-1 2>&1 || true)
printf '%s\n' "$report"
case $report in
*'not a dynamic executable'* | *'statically linked'* | *'Not a valid dynamic program'*) ;;
*)
	printf 'the build is not a static link\n' >&2
	exit 1
	;;
esac

cp /tmp/server-1 /out/server
