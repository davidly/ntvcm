#!/bin/sh
# Quick smoke test; see tests/smoke.py. Arguments pass through, e.g. ./smoke.sh -k cpu
cd "$(dirname "$0")" && exec python3 tests/smoke.py "$@"
