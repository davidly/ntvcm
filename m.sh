#!/bin/bash
# Debug build of ntvcm on Linux or MacOS.

COMMIT=$(git log -1 HEAD --format=%h 2> /dev/null)
BUILD=$(printf "%04d" "$(git rev-list --count HEAD 2> /dev/null)" )
VERSION=()
if [[ -n ${COMMIT} ]]; then
  VERSION=(-D "BUILD=\".$BUILD\"" -D "COMMIT_ID=\" [Commit Id:$COMMIT]\"")
fi

if [[ $(uname -s) == Darwin ]]; then
  # MacOS's g++ is clang: it can't link statically and has deprecated -Ofast.
  OPT=(-O3)
  STATIC=()
else
  OPT=(-Ofast)
  STATIC=(-static)
fi

# with RSS (needs httplib.h and openssl; see README.md)
#g++ -ggdb -Og -D NTVCM_RSS_SUPPORT "${VERSION[@]}" -D DEBUG -I . ntvcm.cxx x80.cxx -lssl -lcrypto -o ntvcm "${STATIC[@]}"
# without RSS
g++ -ggdb "${OPT[@]}" "${VERSION[@]}" -D DEBUG -I . ntvcm.cxx x80.cxx -o ntvcm "${STATIC[@]}"
