#!/usr/bin/env bash
# Run under X11 or WSLg with xdotool installed.
set -eu
if ! command -v xdotool >/dev/null && [[ -x "$HOME/.local/share/ntv-crt/usr/bin/xdotool" ]]; then
    export PATH="$HOME/.local/share/ntv-crt/usr/bin:$PATH"
fi
app="$(cd "$(dirname "$0")" && pwd)/kaypro"
tmp=$(mktemp -d)
pid=
cleanup() {
    if [[ -n $pid ]]; then kill "$pid" 2>/dev/null || true; fi
    rm -f "$tmp/TEST.COM"
    rmdir "$tmp"
}
trap cleanup EXIT
cd "$tmp"

# Check the CP/M tail, read a key with BDOS 1 and exit via BDOS 108.
printf '%b' '\x3a\x82\x00\xfe\x41\x1e\x01\xc2\x13\x01\x0e\x01\xcd\x05\x00' \
    '\xe6\xdf\x5f\x00\x16\x00\x0e\x6c\xcd\x05\x00\xc9' >TEST.COM
SDL_VIDEODRIVER=x11 "$app" TEST.COM ABC &
pid=$!
win=$(timeout 8 xdotool search --sync --onlyvisible --all --pid "$pid" --name '^Kaypro II$' | head -1)
[[ -n $win ]]
geometry() { xdotool getwindowgeometry --shell "$win" | grep -E '^(WIDTH|HEIGHT)='; }
sleep .4
before=$(geometry)
xdotool key --window "$win" F11
sleep .5
[[ $(geometry) != "$before" ]]
xdotool key --window "$win" F11
sleep .5
[[ $(geometry) == "$before" ]]
xdotool key --window "$win" k
for i in {1..50}; do
    if ! kill -0 "$pid" 2>/dev/null; then break; fi
    sleep .1
done
if kill -0 "$pid" 2>/dev/null; then echo "Guest did not exit" >&2; exit 1; fi
status=0
wait "$pid" || status=$?
pid=
[[ $status == 75 ]]
echo "Kaypro SDL smoke test passed."
