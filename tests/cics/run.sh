#!/usr/bin/env bash
# Runs COTRN00C and COUSR00C under GnuCOBOL with EXEC CICS replaced by an
# in-process stub (see cicsstub.c), and checks the list screens' browse
# handling. Usage: tests/cics/run.sh [SOURCE_DIR]  (default: app/cbl)
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../.." && pwd)
src=${1:-$root/app/cbl}
build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT

for pgm in COTRN00C COUSR00C; do
    python3 "$here/translate.py" "$src/$pgm.cbl" "$build/$pgm.cbl"
    cobc -c -std=ibm -fstatic-call -I "$here/copy" -I "$root/app/cpy" \
        -I "$root/app/cpy-bms" -o "$build/$pgm.o" "$build/$pgm.cbl"
done
cobc -x -o "$build/cicsrun" "$here/cicsstub.c" "$build/COTRN00C.o" \
    "$build/COUSR00C.o"

failures=0
scenario() {
    local name=$1 file_var=$2 file=$3 sends=$4
    shift 4
    local out
    out=$(env "$file_var=$file" "$build/cicsrun" "$@" 2>&1 | tr -d '\0') || true
    local last_sends
    last_sends=$(awk '/^=== /{n=0} /^SEND /{n++} END{print n}' <<<"$out")
    local verdict=PASS
    if grep -q '^ABEND' <<<"$out" || [[ $last_sends != "$sends" ]]; then
        verdict=FAIL
        failures=$((failures + 1))
    fi
    printf '%s  %s\n' "$verdict" "$name"
    sed 's/^/      /' <<<"$out"
}

T=CICS_FILE_TRANSACT
U=CICS_FILE_USRSEC
D=$root/app/data/ASCII/dailytran.txt
S=$here/data/usrsec.txt
E=$here/data/empty.txt
first_tran=$(cut -c1-16 "$D" | sort | head -1)

scenario "COTRN00C: search for an existing transaction ID" $T "$D" 1 \
    COTRN00C FIRST "ENTER=$first_tran"
scenario "COTRN00C: search past the last transaction ID" $T "$D" 1 \
    COTRN00C FIRST ENTER=9999999999999999
scenario "COTRN00C: open the list on an empty TRANSACT file" $T "$E" 2 \
    COTRN00C FIRST
scenario "COUSR00C: search for an existing user ID" $U "$S" 1 \
    COUSR00C FIRST ENTER=USER0001
scenario "COUSR00C: search past the last user ID" $U "$S" 1 \
    COUSR00C FIRST ENTER=ZZZZZZZZ
scenario "COUSR00C: open the list on an empty USRSEC file" $U "$E" 2 \
    COUSR00C FIRST

if ((failures)); then
    echo "$failures scenario(s) failed"
    exit 1
fi
echo "all scenarios passed"
