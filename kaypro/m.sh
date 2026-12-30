#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")"
# Prefer system packages, then try the optional per-user CRT toolchain.
if ! pkg-config --exists sdl2 vterm 2>/dev/null; then
    if [[ -r "$HOME/.local/share/ntv-crt/env.sh" ]]; then
        source "$HOME/.local/share/ntv-crt/env.sh"
    fi
    if ! command -v pkg-config >/dev/null || ! pkg-config --print-errors --exists sdl2 vterm; then
        echo "Build requires pkg-config, SDL2 and libvterm. See README.md for installation instructions." >&2
        exit 1
    fi
fi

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

# Build the CPU and BDOS into the GUI. Never build or launch the console app.
flags=(-O3 -std=c++17 -I.. -DNTVCM_KAYPRO)
out=kaypro
if [[ ${1:-} == --smoke ]]; then
    flags+=(-DKAYPRO_SMOKE)
    out=$2
else
    flags+=(-DNDEBUG)
fi
${CXX:-c++} "${flags[@]}" ${CXXFLAGS:-} $(pkg-config --cflags sdl2 vterm) \
    kaypro.cxx ../ntvcm.cxx ../x80.cxx -o "$out" ${LDFLAGS:-} $(pkg-config --libs sdl2 vterm)
