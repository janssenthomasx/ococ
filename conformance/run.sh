#!/bin/sh
# Conformance check: OCaml opencode vs original opencode v2.5.1 binary.
# Only side-effect-free invocations: --help/--version/debug paths,
# unknown flags/commands, --completions, and argument-validation
# errors that exit before any action. Never starts TUI or logs in.
#
# Known remaining diffs (probed 2026-12-17, not covered by cases
# here): handler errors outside service get+set+unset / mcp add /
# session import / pair / serve / api header+shape / plugin
# check+update still lack the original's stack traces. OPENCODE_PRINT_LOGS=1 log lines
# carry per-process timestamps/run ids, so they are unit-tested
# (test_audit3) rather than byte-compared here.
# Integer-flag schema ranges/safe-integer wording and normalized
# schema-error echo (+0, 0e3, +70000), mini and auth
# switch/logout/login/export non-TTY immediate errors, session
# delete non-ses schema error, machine machines-disabled, and
# run --agent validation before model resolution were aligned in
# gap11/gap13; the state-dependent ones (auth/session/machine)
# are covered by test_cli_fix2 instead of cases here.
# State/network-dependent surfaces (api, upgrade, machine remove,
# stats content, auth logout, models --search) are excluded by
# design.
#
# Serve-route audit (gap16, 38 routes vs original binary):
# status/content-type matched except GET /openapi.json (web shell
# -> HttpApi document) and GET /api/project ({data:[]} -> bare
# Project[] seeded with current project); both fixed and covered
# by test_audit4 (serve cases do not fit run_case). Session DB
# schema matches original binary except session_asset/blob_ref_v2
# tables, which match newer source migrations. Keybind
# Definitions (242) transcribed in lib/tui_keybind.ml.
# Usage: sh conformance/run.sh [ours-binary] [original-binary]
# Defaults: ./_build/default/bin/main.exe and ~/.opencode/bin/opencode
# Exit status: 0 if every case matches (stdout, stderr, exit code), else 1.
set -u

OURS=${1:-./_build/default/bin/main.exe}
ORIG=${2:-"$HOME/.opencode/bin/opencode"}
TIMEOUT=${CONFORMANCE_TIMEOUT:-10}

if [ ! -x "$OURS" ]; then echo "ours binary not executable: $OURS" >&2; exit 2; fi
if [ ! -x "$ORIG" ]; then echo "original binary not executable: $ORIG" >&2; exit 2; fi

# Warm-up: consume the first-run dependency list (user-requested
# startup check) so it does not pollute the first case's stderr.
timeout "$TIMEOUT" "$OURS" debug paths </dev/null >/dev/null 2>&1 || true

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
  # Consume first-run dependency list under this env (see warm-up).
  env $assignments timeout "$TIMEOUT" "$OURS" debug paths </dev/null >/dev/null 2>&1 || true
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

# Missing values: canonical name + ". Expected: <type>" suffix
run_case run-model-missing run --model
run_case run-model-missing-short run -m
run_case run-session-missing-short run -s
run_case run-format-missing run --format
run_case serve-port-missing serve --port
run_case pair-url-missing pair --url
run_case auth-login-method-missing auth login --method
run_case root-log-level-missing --log-level
run_case root-server-missing --server
run_case auth-list-format-missing auth list --format
run_case session-list-format-missing session list --format
run_case session-list-max-count-missing session list --max-count
run_case session-list-max-count-missing-short session list -n
run_case stats-days-missing stats --days
run_case machine-add-url-missing machine add --url
run_case upgrade-method-missing upgrade --method
run_case mcp-add-header-missing mcp add --header
run_case mcp-add-env-missing mcp add --env
run_case api-param-missing api --param
run_case api-data-missing api --data
run_case api-header-missing-short api -H
run_case mini-replay-limit-missing mini --replay-limit
run_case debug-heap-dump-directory-missing debug heap-dump --directory
run_case machine-update-to-missing machine update --to
run_case root-session-missing-short -s
run_case root-prompt-missing-short -p

# Empty inline values
run_case auth-list-format-empty auth list --format=
run_case stats-days-empty stats --days=
run_case serve-port-empty serve --port=
run_case upgrade-method-empty upgrade --method=
run_case run-thinking-empty run --thinking= hi
run_case root-help-empty --help=
run_case pair-url-empty pair --url=
run_case machine-add-url-empty machine add --url= name
run_case run-server-empty run --server= hi

# Bool values
run_case run-thinking-bogus run --thinking=bogus hi
run_case root-auto-bogus --auto=bogus
run_case root-help-bogus --help=bogus
run_case root-version-bogus --version=bogus
run_case root-version-short-bogus -v=bogus
run_case stats-no-all-value stats --no-all=false
run_case run-no-thinking-value run --no-thinking=false hi

# Help/version forms and precedence
run_case root-hv -hv
run_case root-vh -vh
run_case root-help-true --help=true
run_case root-version-true --version=true
run_case root-help-false --help=false
run_case root-version-false --version=false
run_case root-help-short-true -h=true
run_case run-hv run -hv
run_case run-help-true run --help=true
run_case auth-help-true auth --help=true
run_case auth-hv auth -hv
run_case root-h-alias --h
run_case root-v-alias --v
run_case run-h-alias run --h
run_case run-v-alias run --v
run_case root-dashdash-help -- --help
run_case root-help-duplicate --help --help
run_case root-help-duplicate-bogus --help --help=bogus
run_case root-version-duplicate --version --version=bogus
run_case root-help-bogus-version --help=bogus --version
run_case root-version-bogus-help --version=bogus --help
run_case root-badflag-help --badflag --help
run_case run-badflag-help run --badflag --help
run_case run-model-help run --model --help
run_case root-version-badflag --version --badflag

# Global missing-value slots beat help/version
run_case root-log-level-help-slot --log-level --help
run_case root-log-level-version-slot --log-level --version
run_case root-completions-help-slot --completions --help
run_case run-server-help-slot run --server --help
run_case run-log-level-help-slot run --log-level --help
run_case auth-list-server-help-slot auth list --server --help
run_case auth-list-log-level-version-slot auth list --log-level --version

# Did you mean suggestions
run_case run-modl run --modl x
run_case run-sessio run --sessio x
run_case run-continu run --continu
run_case run-mod run --mod
run_case run-mo run --mo
run_case run-ses run --ses
run_case run-sess run --sess
run_case auth-list-formt auth list --formt json
run_case auth-list-form auth list --form json
run_case auth-list-for auth list --for json
run_case auth-login-answers auth login --answers
run_case root-continu --continu
run_case root-autoo --autoo
run_case root-short-unknown -V
run_case run-short-unknown-p run -p
run_case run-short-unknown-x run -x
run_case mini-short-unknown mini -x
run_case session-list-short-unknown session list -x
run_case uninstall-short-unknown uninstall -x
run_case api-short-unknown api -x
run_case upgrade-short-unknown upgrade -x
run_case pair-short-unknown pair -x
run_case auth-short-unknown auth -x

# Unknown subcommand suggestions
run_case auth-lst auth lst
run_case auth-logn auth logn
run_case session-lst session lst
run_case mcp-lst mcp lst
run_case plugin-lst plugin lst
run_case service-stats service stats
run_case machine-lst machine lst
run_case debug-path debug path

# Unexpected positionals
run_case root-help-run help run
run_case root-help-auth-login help auth login
run_case root-extra-extra extra1 extra2
run_case root-extra-extra-extra extra1 extra2 extra3
run_case root-dashdash-extra-extra -- extra1 extra2
run_case pair-extra pair extra
run_case pair-extra-extra pair extra1 extra2
run_case auth-list-extra auth list extra
run_case auth-list-extra-extra auth list a b
run_case reload-extra reload extra
run_case stats-extra stats extra
run_case mcp-list-extra mcp list extra
run_case plugin-list-extra plugin list extra
run_case session-list-extra session list extra
run_case debug-agents-extra debug agents extra
run_case debug-config-extra debug config extra
run_case uninstall-extra uninstall extra
run_case models-extra models extra
run_case mini-extra mini extra
run_case acp-extra acp extra
run_case serve-extra serve extra
run_case machine-add-extra machine add name extra
run_case machine-list-extra machine list a b
run_case service-get-extra service get a b c
run_case service-set-extra service set a b c d
run_case service-unset-extra service unset a b c
run_case upgrade-extra upgrade a b
run_case api-extra api GET /x extra
run_case debug-paths-home-extra debug paths home extra1 extra2
run_case debug-paths-bogus-extra debug paths bogus extra
run_case session-delete-extra session delete a b
run_case session-export-extra session export a b
run_case session-import-extra session import a b
run_case mcp-auth-extra mcp auth a b
run_case mcp-logout-extra mcp logout a b
run_case plugin-add-extra plugin add a b
run_case plugin-remove-extra plugin remove a b
run_case plugin-check-extra plugin check a b
run_case plugin-update-extra plugin update a b
run_case auth-login-extra auth login a b
run_case auth-logout-extra auth logout a b c

# Short clusters and --<short> aliases
run_case run-cluster-cx run -cx hi
run_case run-cluster-xc run -xc
run_case session-list-n5 session list -n5
run_case mini-cluster-cfoo mini -cfoo
run_case root-cluster-cfoo -cfoo
run_case run-m-alias run --m
run_case run-s-alias run --s
run_case run-f-alias run --f
run_case root-s-alias --s
run_case root-p-alias --p
run_case session-list-n-alias session list --n
run_case upgrade-m-alias upgrade --m
run_case api-d-alias api --d
run_case api-H-alias api --H
run_case pair-y-alias-extra pair --y extra
run_case uninstall-f-alias-extra uninstall --f extra
run_case mini-p-alias mini --p
run_case auth-cluster-xy auth -xy
run_case auth-badflags auth --badflag --alsobad
run_case auth-badflag-list auth --badflag list

# Duplicate flags
run_case stats-days-duplicate stats --days 1 --days 2
run_case auth-list-format-duplicate auth list --format json --format default
run_case session-list-max-count-duplicate session list --max-count 1 --max-count 2
run_case serve-port-duplicate serve --port 1 --port 2
run_case root-log-level-duplicate --log-level info --log-level debug
run_case run-model-duplicate run --model a --model b hi
run_case api-data-duplicate api --data a --data b GET /x
run_case machine-update-to-duplicate machine update --to a --to b
run_case pair-url-duplicate pair --url a --url b
run_case auth-login-method-duplicate auth login --method a --method b
run_case stats-all-duplicate stats --all --all
run_case stats-all-no-all stats --all --no-all
run_case run-continue-duplicate-alias run -c --continue --format bogus hi
run_case mini-replay-duplicate mini --replay --no-replay extra

# Value flags do not consume flag-like tokens; multiple errors
run_case auth-list-format-badflag auth list --format --badflag
run_case serve-port-badflag serve --port --badflag
run_case root-log-level-badflag --log-level --badflag
run_case pair-url-remote pair --url --remote
run_case auth-login-method-answer auth login --method --answer x
run_case session-list-max-count-format session list --max-count --format json
run_case stats-days-all stats --days --all
run_case root-badflags --badflag --alsobad
run_case run-badflags run --badflag --alsobad

# Validation beats extra positional
run_case stats-year-extra stats --year 1000 extra
run_case serve-port-big-extra serve --port 99999 extra
run_case auth-list-format-bogus-extra auth list --format bogus extra
run_case upgrade-method-bogus-extra upgrade --method bogus extra
run_case pair-url-bad-extra pair --url notaurl extra
run_case run-log-level-bogus run --log-level bogus hi

# Global/root flags before command or subcommand
run_case root-log-level-run-help --log-level info run --help
run_case root-standalone-run-help --standalone run --help
run_case root-server-auth-lst --server x auth lst
run_case root-prompt-run-badflag --prompt x run --badflag
run_case root-badflag-run --badflag run
run_case auth-log-level-list-extra auth --log-level info list extra
run_case auth-server-list-extra auth --server list extra
run_case auth-help-list auth --help list


# Handler errors that match byte-identically (exit before action)
run_case models-provider-unknown models --provider nope
run_case mcp-auth-unknown mcp auth nope
run_case run-model-unknown run --model nope/nope hi
run_case mini-model-unknown mini --model nope/nope --prompt hi
run_case pair-url-invalid pair --url notaurl
run_case serve-hostname-missing serve --hostname
run_case session-show-unknown session show nope

# Integer flag schema ranges + safe-integer wording, mini/auth
# non-TTY immediate errors, run --agent before model resolution
run_case session-list-max-count-zero session list --max-count 0
run_case session-list-max-count-negative session list --max-count -1
run_case session-list-max-count-fraction session list --max-count 1.5
run_case session-list-max-count-overflow session list --max-count 99999999999999999999
run_case stats-limit-zero stats --limit 0
run_case stats-limit-fraction stats --limit 1.5
run_case stats-days-negative stats --days -1
run_case stats-year-low stats --year 1969
run_case stats-year-high stats --year 10000
run_case serve-port-negative serve --port -1
run_case serve-port-high serve --port 70000
run_case session-list-max-count-plus-zero session list --max-count +0
run_case session-list-max-count-exp-zero session list --max-count 0e3
run_case serve-port-plus-high serve --port +70000
run_case serve-port-fraction serve --port 1.5
run_case mini-replay-limit-fraction mini --replay-limit 1.5
run_case mini-no-tty mini
run_case mini-replay-limit-zero-no-tty mini --replay-limit 0
run_case auth-switch-unknown-no-tty auth switch nope
run_case auth-switch-no-args-no-tty auth switch
run_case auth-logout-unknown-no-tty auth logout nope
run_case run-agent-unknown run --agent nope -m nope/nope hi

# Gap12 census additions (probed matching 2026-12-17)
run_case stats-year-fraction stats --year 2026.5
run_case serve-port-hex serve --port 0x10
run_case stats-limit-hex stats --limit 0x10
run_case mini-agent-unknown mini --agent nope --prompt hi
run_case debug-unknown debug nope
run_case plugin-remove-unknown plugin remove nope
run_case run-format-bogus-agent run --format bogus --agent nope hi
run_case models-search-extra models --search x extra

# Gap14 census additions (probed matching 2026-12-17)
run_case serve-hostname-missing serve --hostname
run_case auth-login-method-missing auth login --method
run_case stats-days-negative stats --days -1

# Gap15 audit additions (probed matching 2026-12-17): positional
# arity before flag validation, negative numeric positionals,
# boolean flags consuming a following boolean literal, handler
# Error:+stack shape, embedded version/channel identity.
run_case api-log-level-missing-required api --log-level bogus
run_case mcp-add-log-level-missing-required mcp add --log-level bogus
run_case plugin-add-log-level-missing-required plugin add --log-level bogus
run_case machine-add-log-level-missing-required machine add --log-level bogus
run_case session-delete-log-level-missing session delete --log-level bogus
run_case service-set-log-level-missing service set --log-level bogus
run_case service-unset-log-level-missing service unset --log-level bogus
run_case machine-remove-log-level-missing machine remove --log-level bogus
run_case plugin-remove-log-level-missing plugin remove --log-level bogus
run_case mcp-logout-log-level-missing mcp logout --log-level bogus
run_case session-import-log-level-missing session import --log-level bogus
run_case api-unexpected-before-validation api --log-level bogus a b c
run_case auth-list-unexpected-before-validation auth list extra --log-level bogus
run_case stats-unexpected-before-validation stats extra --log-level bogus
run_case root-negative-numeric -1
run_case stats-negative-numeric stats -1
run_case stats-negative-fraction stats -1.5
run_case auth-negative-numeric auth -1
run_case session-list-negative-numeric session list -1
run_case stats-models-bool-space stats --models false extra
run_case stats-no-models-bool-space stats --no-models true
run_case stats-no-models-bool-inline stats --no-models=true
run_case mini-continue-bool-space mini -c true
run_case run-thinking-bool-space run --thinking true
run_case run-continue-bool-space run -c true
run_case service-get-unknown-key-stack service get bogus.key
run_case service-set-unknown-key-stack service set bogus.key x
run_case service-unset-unknown-key-stack service unset bogus.key
run_case mcp-add-no-url-stack mcp add x
run_case mcp-add-invalid-url-stack mcp add x --url notaurl
run_case session-import-missing-file-stack session import /nonexistent-xyz.json
run_case session-import-directory-stack session import /tmp
run_case pair-remote-url-stack pair --remote --url http://x
run_case serve-service-stdio-stack serve --service --stdio
run_case stats-combine-bare stats --days 1 --all
run_case machine-update-no-name machine update
run_case machine-update-both machine update foo --all
run_case mcp-add-both-stack mcp add x --url http://x -- cmd
run_case mcp-add-env-remote-stack mcp add x --url http://x --env A=1
run_case mcp-add-header-local-stack mcp add x --header A=b -- cmd
run_case mcp-add-env-keyvalue mcp add x --env bad -- cmd
run_case mcp-add-env-empty-value mcp add x --env k= -- cmd
run_case api-header-invalid-stack api GET /x --header badheader
run_case api-shape-invalid-stack api foo bar
run_case api-param-keyvalue api GET /x --param bad
run_case_env root-version-env-ignored "OPENCODE_VERSION=9.9.9" --version
run_case_env root-channel-env-ignored "OPENCODE_CHANNEL=beta" --version

# par33 deep scan: cluster occurrences/inline, wizard bool
# validation and --no-wizard presence, parent [--] positionals,
# root --session schema, --log-level debug announcement.
run_case root-hh -hh
run_case root-vv -vv
run_case root-hv-equals -hv=true
run_case run-vh-bogus run -vh=bogus
run_case root-hc-bogus -hc=bogus
run_case wizard-bogus --wizard=bogus
run_case wizard-empty --wizard=
run_case wizard-duplicate --wizard --wizard
run_case wizard-no-value --no-wizard=true
run_case run-wizard-bogus run --wizard=bogus
run_case auth-dashdash-list auth -- list
run_case auth-dashdash auth --
run_case auth-dashdash-extra auth -- a b
run_case debug-dashdash-help debug -- --help
run_case root-session-foo -s foo
run_case root-session-empty --session=
run_case root-log-level-debug-help --log-level debug --help

echo "----"
echo "pass=$pass fail=$fail"
if [ "$fail" -gt 0 ]; then
  echo "failed:$failed_cases"
  exit 1
fi
exit 0
