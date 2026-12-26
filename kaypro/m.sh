#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")"
if [[ ! -x ../ntvcm || ../ntvcm.cxx -nt ../ntvcm ]]; then
    (cd .. && bash mr.sh)
fi
pkg-config --print-errors --exists sdl2 vterm
rom=81-146a.bin
hash=cde431c9e506edf11261f7e7d52fd60b1a43fe2d9ea0d3e06f271d4cab4884fa
if [[ ! -f "$rom" ]]; then
    curl -fsSL https://raw.githubusercontent.com/ivanizag/kaypro-disassembly/master/chars/"$rom" -o "$rom.tmp"
    echo "$hash  $rom.tmp" | shasum -a 256 -c -
    mv "$rom.tmp" "$rom"
fi
echo "$hash  $rom" | shasum -a 256 -c -
{
    echo 'static constexpr unsigned char font[] = {'
    od -An -v -tu1 "$rom" | awk '{for(i=1;i<=NF;i++) printf "%d,", $i; print ""}'
    echo '};'
} >font.inc

# forkpty is in libutil on Linux and libSystem on macOS.
libs=""
if [[ $(uname) == Linux ]]; then libs=-lutil; fi
${CXX:-c++} -O3 -std=c++17 -Wall -Wextra ${CXXFLAGS:-} $(pkg-config --cflags sdl2 vterm) \
    sdl.cxx -o kaypro ${LDFLAGS:-} $(pkg-config --libs sdl2 vterm) $libs
