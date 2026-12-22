#!/usr/bin/env bash
# Run every self-hosted frontend gate; exit non-zero if any fails.
# Usage: [JOBS=n] run-all-gates.sh [loon-binary]   (CI runs this)
# Gates are independent processes on temp files, so they run JOBS at a time.
set -uo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../.." && pwd)"
export here loon="${1:-$root/target/debug/loon}"
export logs="$(mktemp -d /tmp/loon-gates.XXXXXX)"
trap 'rm -rf "$logs"' EXIT

gate() {
  local name="$1" log="$logs/${1// /-}" start=$SECONDS; shift
  if bash "$here/$1" "${@:2}" "$loon" > "$log" 2>&1; then
    echo "PASS  $name ($((SECONDS - start))s)"
  else
    echo "FAIL  $name ($((SECONDS - start))s)"; touch "$log.failed"
    tail -20 "$log" | sed 's/^/      /'
  fi
}
export -f gate

# Longest first, so the slow ones do not queue behind the rest.
gates=(
  "bootstrap-diff|run-bootstrap-diff.sh"
  "corpus read|run-corpus.sh|read" "corpus fmt|run-corpus.sh|fmt" "corpus expand|run-corpus.sh|expand"
  "infer-vm-diff|run-infer-vm-diff.sh" "own-vm-diff|run-own-vm-diff.sh"
  "expand-vm-diff|run-expand-vm-diff.sh" "f2-diff|run-f2-diff.sh"
  "eir-diff|run-eir-diff.sh" "differential|run-differential.sh"
  "check-diff|run-check-diff.sh" "own-diff|run-own-diff.sh"
)
for m in read expand types infer effects own eir; do gates+=("inline $m|run-inline.sh|$m"); done

printf '%s\0' "${gates[@]}" |
  xargs -0 -P "${JOBS:-4}" -I{} bash -c 'IFS="|" read -ra g <<< "$1"; gate "${g[@]}"' _ {}

failed="$(find "$logs" -name '*.failed' | wc -l)"
ran="$(find "$logs" -type f ! -name '*.failed' | wc -l)"
if [ "$failed" -eq 0 ] && [ "$ran" -eq "${#gates[@]}" ]; then
  echo "ALL FRONTEND GATES: PASS ($ran)"
else
  echo "FRONTEND GATES FAILED: $failed of ${#gates[@]} ($ran ran)"; exit 1
fi
