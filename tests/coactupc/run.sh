#!/usr/bin/env bash
# Runs COACTUPC's account rewrite-prep code (record layouts and 9600 moves,
# extracted verbatim) under GnuCOBOL, prints the field offsets of
# ACCT-UPDATE-RECORD against the CVACT01Y ACCTDAT layout, and checks that a
# save keeps the stored ZIP and writes the new group id to ACCT-GROUP-ID.
# Usage: tests/coactupc/run.sh [COACTUPC.cbl]  (default: app/cbl/COACTUPC.cbl)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
src=${1:-$root/app/cbl/COACTUPC.cbl}
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT

awk '/^ +05 ACCT-UPDATE-RECORD\./{f=1} /^ +05 CUST-UPDATE-RECORD\./{f=0} f' \
    "$src" > "$build/UPDREC.cpy"
awk '/^ +10 ACUP-NEW-ACCT-DATA\./{f=1} /^ +10 ACUP-NEW-CUST-DATA\./{f=0} f' \
    "$src" > "$build/NEWACCT.cpy"
awk '/^ +INITIALIZE ACCT-UPDATE-RECORD/{f=1} f; /TO ACCT-UPDATE-GROUP-ID/{f=0}' \
    "$src" > "$build/PREP.cpy"
cobc -x -std=ibm -I "$build" -I "$root/app/cpy" -o "$build/acctzip" \
     -t "$build/listing.lst" -ftsymbols "$here/ACCTZIP.cbl"
python3 "$here/offsets.py" "$build/listing.lst"
echo
"$build/acctzip"
