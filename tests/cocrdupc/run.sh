#!/usr/bin/env bash
# Builds COCRDUPC with its CICS commands stubbed and runs the CCUP tests.
set -euo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
build="$(mktemp -d)"
trap 'rm -rf "$build"' EXIT
python3 "$here/cics_stub.py" "$root/app/cbl/COCRDUPC.cbl" > "$build/COCRDUPC.cbl"
cobc -x -std=ibm -I "$here" -I "$root/app/cpy" -I "$root/app/cpy-bms" \
     -o "$build/crduptst" "$here/CRDUPTST.cbl" "$build/COCRDUPC.cbl"
"$build/crduptst"
