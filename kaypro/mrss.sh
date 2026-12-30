#!/usr/bin/env bash
set -eu
cd "$(dirname "$0")"

if ! pkg-config --exists openssl; then
    echo "Kaypro RSS requires OpenSSL development files (libssl-dev on Ubuntu)." >&2
    exit 1
fi

# Use a local header when supplied, otherwise cache a verified header-only release.
if [[ ! -f ../httplib.h ]]; then
    dir="${XDG_CACHE_HOME:-$HOME/.cache}/ntvcm/cpp-httplib-0.20.1"
    mkdir -p "$dir"
    if [[ ! -f "$dir/httplib.h" ]]; then
        tmp=$(mktemp "$dir/httplib.XXXXXX")
        trap 'rm -f "$tmp"' EXIT
        curl -fsSL https://raw.githubusercontent.com/yhirose/cpp-httplib/v0.20.1/httplib.h -o "$tmp"
        echo "7d3f813d05dad23b9c66eb6d9c1ff3d66f6acfaf6e5900ce960f7990e78079ea  $tmp" | shasum -a 256 -c -
        mv "$tmp" "$dir/httplib.h"
    fi
    export CPLUS_INCLUDE_PATH="$dir${CPLUS_INCLUDE_PATH:+:$CPLUS_INCLUDE_PATH}"
fi

export CXXFLAGS="${CXXFLAGS:-} -DNTVCM_RSS_SUPPORT $(pkg-config --cflags openssl)"
export LDFLAGS="${LDFLAGS:-} $(pkg-config --libs openssl)"
exec bash ./m.sh "$@"
