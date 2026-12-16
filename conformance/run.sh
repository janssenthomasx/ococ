#!/bin/sh
# Conformance check: OCaml opencode vs original opencode v2.5.1 binary.
# Only side-effect-free invocations: --help/--version/debug paths,
# unknown flags/commands, --completions. Never starts TUI or logs in.
#
# Usage: sh conformance/run.sh [ours-binary] [original-binary]
# Defaults: ./_build/default/bin/main.exe and ~/.opencode/bin/opencode
# Exit status: 0 if every case matches (stdout, stderr, exit code), else 1.
set -u

OURS=${1:-./_build/default/bin/main.exe}
ORIG=${2:-"$HOME/.opencode/bin/opencode"}
TIMEOUT=${CONFORMANCE_TIMEOUT:-10}

if [ ! -x "$OURS" ]; then echo "ours binary not executable: $OURS" >&2; exit 2; fi
if [ ! -x "$ORIG" ]; then echo "original binary not executable: $ORIG" >&2; exit 2; fi

WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT INT TERM

pass=0
fail=0
failed_cases=""

# run_case <name> <args...>
run_case() {
  name=$1; shift
  timeout "$TIMEOUT" "$ORIG" "$@" </dev/null >"$WORK/orig.out" 2>"$WORK/orig.err"
  orig_code=$?
  timeout "$TIMEOUT" "$OURS" "$@" </dev/null >"$WORK/ours.out" 2>"$WORK/ours.err"
  ours_code=$?
  ok=1
  [ "$orig_code" = "$ours_code" ] || ok=0
  cmp -s "$WORK/orig.out" "$WORK/ours.out" || ok=0
  cmp -s "$WORK/orig.err" "$WORK/ours.err" || ok=0
  if [ "$ok" = 1 ]; then
    pass=$((pass + 1))
    echo "PASS $name"
  else
    fail=$((fail + 1))
    failed_cases="$failed_cases $name"
    echo "FAIL $name (exit orig=$orig_code ours=$ours_code)"
    diff -u "$WORK/orig.out" "$WORK/ours.out" | sed 's/^/  stdout /' | head -40
    diff -u "$WORK/orig.err" "$WORK/ours.err" | sed 's/^/  stderr /' | head -40
  fi
}

# Root surface
run_case root-help --help
run_case root-help-short -h
run_case root-version --version
run_case root-version-short -v
run_case root-completions-bash --completions bash
run_case root-unknown-flag --badflag
run_case root-unknown-command definitelynotacommand
run_case root-log-level-bad --log-level bogus --help

# Top-level subcommand help
for cmd in upgrade update uninstall acp api debug auth mcp plugin models \
           stats mini run session service reload machine pair serve; do
  run_case "$cmd-help" "$cmd" --help
done

# Nested subcommand help
for sub in agents config heap-dump paths; do
  run_case "debug-$sub-help" debug "$sub" --help
done
for sub in list login logout export import switch; do
  run_case "auth-$sub-help" auth "$sub" --help
done
for sub in list add auth logout; do
  run_case "mcp-$sub-help" mcp "$sub" --help
done
for sub in list add check update remove; do
  run_case "plugin-$sub-help" plugin "$sub" --help
done
for sub in list delete export import; do
  run_case "session-$sub-help" session "$sub" --help
done
for sub in start restart status stop get set unset; do
  run_case "service-$sub-help" service "$sub" --help
done
for sub in add list remove update; do
  run_case "machine-$sub-help" machine "$sub" --help
done

# debug paths (real output, same machine/HOME)
run_case debug-paths debug paths
run_case debug-paths-config debug paths config
run_case debug-paths-data debug paths data
run_case debug-paths-badname debug paths definitelynotapath

# Unknown flags / subcommands error shape
run_case run-unknown-flag run --badflag
run_case mini-unknown-flag mini --badflag
run_case serve-unknown-flag serve --badflag
run_case session-unknown-subcommand session definitelynotacommand --help
run_case auth-unknown-subcommand auth definitelynotacommand --help
run_case debug-unknown-subcommand debug definitelynotacommand --help
run_case models-unknown-flag models --badflag
run_case upgrade-unknown-flag upgrade --badflag

echo "----"
echo "pass=$pass fail=$fail"
if [ "$fail" -gt 0 ]; then
  echo "failed:$failed_cases"
  exit 1
fi
exit 0
