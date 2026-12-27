#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")"
if [[ ! -x ../ntvcm || ! -f font.inc ]]; then
    echo "Run ./m.sh before the Kaypro smoke test." >&2
    exit 1
fi
if ! pkg-config --exists sdl2 vterm && [[ -r "$HOME/.local/share/ntv-crt/env.sh" ]]; then
    source "$HOME/.local/share/ntv-crt/env.sh"
fi
pkg-config --print-errors --exists sdl2 vterm
tmp=$(mktemp -d)
trap 'rm -f "$tmp/TEST.COM" "$tmp/ntvcm" "$tmp/kaypro"; rmdir "$tmp"' EXIT
ln -s "$PWD/../ntvcm" "$tmp/ntvcm"
libs=""
if [[ $(uname) == Linux ]]; then libs=-lutil; fi
${CXX:-c++} -O3 -std=c++17 -Wall -Wextra ${CXXFLAGS:-} $(pkg-config --cflags sdl2 vterm) \
    -DKAYPRO_SMOKE sdl.cxx -o "$tmp/kaypro" ${LDFLAGS:-} $(pkg-config --libs sdl2 vterm) $libs

(
cd "$tmp"
# Check the CP/M tail, read a key with BDOS 1 and exit via BDOS 108.
printf '%b' '\x3a\x82\x00\xfe\x41\x1e\x01\xc2\x13\x01\x0e\x01\xcd\x05\x00' \
    '\xe6\xdf\x5f\x00\x16\x00\x0e\x6c\xcd\x05\x00\xc9' >TEST.COM
rc=0
./kaypro TEST.COM ABC || rc=$?
if [[ $rc != 75 ]]; then
    echo "Kaypro smoke test expected guest exit 75, got $rc" >&2
    exit 1
fi
)
echo "Kaypro SDL smoke test passed."
