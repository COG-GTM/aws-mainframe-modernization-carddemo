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
    local name=$1 file_var=$2 file=$3 sends=$4 msg=$5 row=$6
    shift 6
    local out rc=0
    env "$file_var=$file" "$build/cicsrun" "$@" >"$build/out" 2>&1 || rc=$?
    out=$(tr -d '\0' <"$build/out")
    local last_step
    last_step=$(awk '/^=== /{buf=""} {buf=buf $0 "\n"} END{printf "%s", buf}' \
        <<<"$out")
    local got_sends got_msg got_row
    got_sends=$(grep -c '^SEND ' <<<"$last_step" || true)
    got_msg=$(grep '^  MSG : ' <<<"$last_step" | tail -1 | cut -c9- |
        sed 's/ *$//' || true)
    local last_screen
    last_screen=$(awk '/^SEND /{buf=""} {buf=buf $0 "\n"}
        END{printf "%s", buf}' <<<"$last_step")
    got_row=$(grep '^  ROW : ' <<<"$last_screen" | head -1 | cut -c9- || true)
    local verdict=PASS
    if ((rc != 0)) || [[ $got_sends != "$sends" || $got_msg != "$msg" ||
        $got_row != "$row" ]]; then
        verdict=FAIL
        failures=$((failures + 1))
    fi
    printf '%s  %s\n' "$verdict" "$name"
    if [[ $verdict == FAIL ]]; then
        printf '      expected %s SEND(s), message "%s", first row "%s"\n' \
            "$sends" "$msg" "$row"
    fi
    sed 's/^/      /' <<<"$out"
}

T=CICS_FILE_TRANSACT
U=CICS_FILE_USRSEC
D=$root/app/data/ASCII/dailytran.txt
S=$here/data/usrsec.txt
E=$here/data/empty.txt
second_tran=$(cut -c1-16 "$D" | sort | sed -n 2p)

top='You are at the top of the page...'
bottom='You are already at the bottom of the page...'

scenario "COTRN00C: search for an existing transaction ID" \
    $T "$D" 1 "" "$second_tran" \
    COTRN00C FIRST "ENTER=$second_tran"
scenario "COTRN00C: search past the last transaction ID" \
    $T "$D" 1 "$top" "" \
    COTRN00C FIRST ENTER=9999999999999999
scenario "COTRN00C: PF8 after a search past the last ID" \
    $T "$D" 1 "$bottom" "" \
    COTRN00C FIRST ENTER=9999999999999999 PF8
scenario "COTRN00C: open the list on an empty TRANSACT file" \
    $T "$E" 2 "$top" "" \
    COTRN00C FIRST
scenario "COUSR00C: search for an existing user ID" \
    $U "$S" 1 "" USER0001 \
    COUSR00C FIRST ENTER=USER0001
scenario "COUSR00C: search past the last user ID" \
    $U "$S" 1 "$top" "" \
    COUSR00C FIRST ENTER=ZZZZZZZZ
scenario "COUSR00C: PF8 after a search past the last ID" \
    $U "$S" 1 "$bottom" "" \
    COUSR00C FIRST ENTER=ZZZZZZZZ PF8
scenario "COUSR00C: open the list on an empty USRSEC file" \
    $U "$E" 2 "$top" "" \
    COUSR00C FIRST

if ((failures)); then
    echo "$failures scenario(s) failed"
    exit 1
fi
echo "all scenarios passed"
