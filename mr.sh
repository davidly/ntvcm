#!/bin/bash
# Release build of ntvcm on Linux or MacOS.

COMMIT=$(git log -1 HEAD --format=%h 2> /dev/null)
BUILD=$(printf "%04d" "$(git rev-list --count HEAD 2> /dev/null)" )
VERSION=()
if [[ -n ${COMMIT} ]]; then
  VERSION=(-D "BUILD=\".$BUILD\"" -D "COMMIT_ID=\" [Commit Id:$COMMIT]\"")
fi

if [[ $(uname -s) == Darwin ]]; then
  # MacOS's g++ is clang: it can't link statically, has deprecated -Ofast, and takes -flto rather than -flto=auto.
  OPT=(-flto -O3)
  STATIC=()
else
  OPT=(-flto=auto -Ofast)
  STATIC=(-static)
fi

# with RSS (needs httplib.h and openssl; see README.md)
#g++ -ggdb "${OPT[@]}" -D NTVCM_RSS_SUPPORT "${VERSION[@]}" -D NDEBUG -I . ntvcm.cxx x80.cxx -lssl -lcrypto -o ntvcm "${STATIC[@]}"
# without RSS
g++ -ggdb "${OPT[@]}" "${VERSION[@]}" -D NDEBUG -I . ntvcm.cxx x80.cxx -o ntvcm "${STATIC[@]}"
