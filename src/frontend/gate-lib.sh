# Shared by the run-*.sh gates; source it after setting $loon.

# Run a program the way a user would, checker included, and print its stdout.
# Checker warnings are advisory, so stderr is shown only if the run fails.
loon_run() {
  local err rc
  err="$(mktemp /tmp/loon-gate-err.XXXXXX)"
  "$loon" run "$@" 2>"$err"; rc=$?
  [ "$rc" -eq 0 ] || cat "$err"
  rm -f "$err"
  return "$rc"
}
