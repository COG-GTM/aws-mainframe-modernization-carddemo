#!/usr/bin/env bash
# g-harness self-check (s4.2): a deliberate one-cent change to a Java job must turn the golden set red, and the
# report must name the field. Applies mutations/one-cent.patch (READACCT: OUT-ACCT-CURR-BAL + 0.01), rebuilds
# batch-service, runs GoldenSetIT, then reverts the patch and rebuilds. Needs cobc and Docker, like GoldenSetIT.
set -euo pipefail
repo="$(cd "$(dirname "$0")/../.." && pwd)"
patch="modernization/verification/mutations/one-cent.patch"
cd "$repo"
git apply --check "$patch"
git apply "$patch"
restore() {
  git -C "$repo" apply -R "$patch"
  (cd "$repo/modernization" && mvn -B -q install -DskipTests -pl batch-service)
}
trap restore EXIT
cd modernization
mvn -B -q install -DskipTests -pl batch-service
report=verification/target/golden/READACCT.txt
# keep the passing run's evidence; only this run's report may prove the failure
[ -f "$report" ] && mv "$report" verification/target/golden/READACCT.baseline.txt
[ -d verification/target/failsafe-reports ] && rm -rf verification/target/failsafe-baseline \
  && mv verification/target/failsafe-reports verification/target/failsafe-baseline
if mvn -B -pl verification verify -Dgolden.required=true -Dit.test='GoldenSetIT#readacct*'; then
  echo "g-harness self-check FAILED: the one-cent mutation passed the golden set" >&2
  exit 1
fi
if ! grep -q 'field OUT-ACCT-REC.OUT-ACCT-CURR-BAL (bytes 13-24) expected 194.00, Java 194.01' "$report"; then
  echo "g-harness self-check FAILED: the report does not name OUT-ACCT-CURR-BAL" >&2
  exit 1
fi
grep -m 3 'OUT-ACCT-CURR-BAL' "$report"
mv "$report" verification/target/golden/READACCT.one-cent.txt
[ -f verification/target/golden/READACCT.baseline.txt ] \
  && mv verification/target/golden/READACCT.baseline.txt "$report"
echo "g-harness self-check OK: the one-cent mutation turned the golden set red"
