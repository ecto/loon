#!/usr/bin/env bash
# Run every self-hosted frontend gate; exit non-zero if any fails.
# Usage: run-all-gates.sh [loon-binary]   (CI runs this; see .github/workflows/ci.yml)
set -uo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
loon="${1:-$root/target/debug/loon}"

failed=()
run() {
  local name="$1"; shift
  if "$@" > /tmp/loon-gate-$$.log 2>&1; then
    echo "PASS  $name"
  else
    echo "FAIL  $name"; sed 's/^/      /' /tmp/loon-gate-$$.log | tail -20
    failed+=("$name")
  fi
}

for g in eir-diff differential check-diff own-diff infer-vm-diff own-vm-diff \
         expand-vm-diff f2-diff bootstrap-diff; do
  run "$g" bash "$here/run-$g.sh" "$loon"
done
for m in read fmt expand; do run "corpus $m" bash "$here/run-corpus.sh" "$m" "$loon"; done
for m in read expand types infer effects own eir; do run "inline $m" bash "$here/run-inline.sh" "$m" "$loon"; done
rm -f /tmp/loon-gate-$$.log

if [ "${#failed[@]}" -eq 0 ]; then
  echo "ALL FRONTEND GATES: PASS"
else
  echo "FRONTEND GATES FAILED: ${failed[*]}"; exit 1
fi
