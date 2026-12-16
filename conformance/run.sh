#!/bin/sh
# Conformance check: OCaml opencode vs original opencode v2.5.1 binary.
# Only side-effect-free invocations: --help/--version/debug paths,
# unknown flags/commands, --completions, and argument-validation
# errors that exit before any action. Never starts TUI or logs in.
#
# Known diffs found by probing (2026-12-17, not yet cases; most live
# in lib/cli.ml argument parsing): missing-value errors lack the
# ". Expected: <type>" suffix; unknown-flag errors lack "Did you
# mean" suggestions; unexpected-positional errors differ in wording
# and several commands accept (or hang on) extra positionals the
# original rejects; "help <cmd>" and combined short flags (-hv) and
# --help=true/--version=true are rejected; handler errors lack the
# original's stack traces.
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

# run_case_env <name> <env-assignments> <args...>
run_case_env() {
  name=$1; assignments=$2; shift 2
  env $assignments timeout "$TIMEOUT" "$ORIG" "$@" </dev/null >"$WORK/orig.out" 2>"$WORK/orig.err"
  orig_code=$?
  env $assignments timeout "$TIMEOUT" "$OURS" "$@" </dev/null >"$WORK/ours.out" 2>"$WORK/ours.err"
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

# Completions variants
for shell in zsh fish powershell sh pwsh; do
  run_case "root-completions-$shell" --completions "$shell"
done
run_case root-completions-invalid --completions tcsh
run_case root-completions-missing --completions
run_case root-completions-duplicate --completions bash --completions zsh
run_case root-completions-equals --completions=bash
run_case root-completions-empty --completions=

# Help/version variants
run_case root-help-command help
run_case root-version-command version
run_case root-version-extra --version extra
run_case root-help-extra --help extra
run_case root-dashdash-run -- run
run_case root-dash -
run_case root-versio-typo --versio
run_case root-hel-typo --hel
for cmd in run auth session debug models stats; do
  run_case "$cmd-help-short" "$cmd" -h
done
run_case auth-login-help-short auth login -h
run_case session-list-help-short session list -h
run_case run-help-extra run --help extra

# Unknown flags on remaining top-level commands
for cmd in uninstall acp api auth mcp plugin session service reload machine pair; do
  run_case "$cmd-unknown-flag" "$cmd" --badflag
done
run_case mini-unknown-flag-equals mini --badflag=x
for cmd in mcp plugin service machine; do
  run_case "$cmd-unknown-subcommand" "$cmd" definitelynotacommand --help
done

# Argument validation errors (exit before any action)
run_case run-format-bogus run --format bogus hi
run_case run-format-default-no-message run --format default
run_case run-model-no-message run --model x
run_case run-dir-missing run --dir /nonexistent-dir-xyz hi
run_case run-file-missing run --file /nonexistent-file-xyz hi
run_case serve-port-alpha serve --port abc
run_case serve-port-negative serve --port -1
run_case serve-port-too-big serve --port 99999
run_case stats-days-alpha stats --days abc
run_case stats-days-negative stats --days -1
run_case stats-year-low stats --year 1000
run_case stats-year-high stats --year 10000
run_case stats-limit-zero stats --limit 0
run_case stats-limit-negative stats --limit -1
run_case root-log-level-equals-bad --log-level=bogus --help
run_case session-list-max-count-alpha session list --max-count abc
run_case auth-list-format-bogus auth list --format bogus
run_case session-list-format-bogus session list --format bogus
run_case models-format-bogus models --format bogus
run_case upgrade-method-bogus upgrade --method bogus
run_case uninstall-method-bogus uninstall --method bogus
run_case auth-login-unknown-provider auth login nope-provider
run_case plugin-remove-unknown plugin remove nope
run_case session-delete-unknown session delete ses_nope
run_case session-export-unknown session export ses_nope
run_case auth-switch-extra auth switch extra
run_case auth-export-extra auth export extra

# Missing required arguments
run_case session-export-missing session export
run_case session-delete-missing session delete
run_case session-import-missing session import
run_case mcp-add-missing mcp add
run_case plugin-add-missing plugin add
run_case machine-add-missing machine add
run_case machine-remove-missing machine remove
run_case api-no-args api

# Equals forms
run_case run-share-equals run --share=true hi
run_case serve-mdns-equals-help serve --mdns=true --help
run_case root-print-logs-equals-help --print-logs=true --help
run_case run-model-equals-help run --model=foo/bar --help
run_case models-verbose-help models --verbose --help
run_case stats-models-help stats --models 5 --help
run_case run-thinking-equals-help run --thinking=false --help

# debug paths: every named path
for name in home cache state tmp bin log repos db; do
  run_case "debug-paths-$name" debug paths "$name"
done

# Environment-sensitive paths/output
run_case_env debug-paths-xdg \
  "XDG_CONFIG_HOME=/tmp/xdg-cfg XDG_DATA_HOME=/tmp/xdg-data XDG_CACHE_HOME=/tmp/xdg-cache XDG_STATE_HOME=/tmp/xdg-state" \
  debug paths
run_case_env debug-paths-config-dir \
  "OPENCODE_CONFIG_DIR=/tmp/oc-cfg" debug paths
run_case_env debug-paths-config-dir-relative \
  "OPENCODE_CONFIG_DIR=relative/cfg" debug paths config
run_case_env root-help-no-color "OPENCODE_DISABLE_COLOR=1" --help
run_case_env root-unknown-flag-no-color "NO_COLOR=1" --badflag

echo "----"
echo "pass=$pass fail=$fail"
if [ "$fail" -gt 0 ]; then
  echo "failed:$failed_cases"
  exit 1
fi
exit 0
