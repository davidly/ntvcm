#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")"
tmp=$(mktemp -d)
trap 'rm -f "$tmp/TEST.COM" "$tmp/kaypro"; rmdir "$tmp"' EXIT
./m.sh --smoke "$tmp/kaypro"

(
cd "$tmp"
# BDOS 9 writes a stale line. Each terminal dialect must overwrite it.
for mode in ansi kaypro vt52; do
    case $mode in
        ansi) opts=(-C); home='\x1b[H' ;;
        kaypro) opts=(-v:k); home='\x1b=  ' ;;
        vt52) opts=(-v:5); home='\x1bY  ' ;;
    esac
    printf '%b' '\x11\x09\x01\x0e\x09\xcd\x05\x00\xc9stale' "$home" 'STATUS$' >TEST.COM
    output=$(./kaypro -p "${opts[@]}" TEST.COM)
    if [[ $output != STATUS* ]]; then
        echo "Unexpected $mode screen: $output" >&2
        exit 1
    fi
done
# Check the CP/M tail, read typed a and clicked Shift+K with BDOS 1 and exit via BDOS 108.
printf '%b' '\x3a\x82\x00\xfe\x41\x1e\x01\xc2\x19\x01\x0e\x01\xcd\x05\x00' \
    '\xfe\x61\xc2\x19\x01\x0e\x01\xcd\x05\x00\x5f\x16\x00\x0e\x6c\xcd\x05\x00\xc9' >TEST.COM
rc=0
./kaypro TEST.COM ABC || rc=$?
if [[ $rc != 75 ]]; then
    echo "Kaypro smoke test expected guest exit 75, got $rc" >&2
    exit 1
fi
)
echo "Kaypro SDL smoke test passed."
