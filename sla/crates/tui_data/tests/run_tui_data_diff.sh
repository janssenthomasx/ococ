#!/usr/bin/env bash
# tui_data differential (diff/stats/branches/turn/plugin
# sections): OCaml original (lib/tui_data.ml whole, plus the
# lib/tui_feature.ml sections it calls extracted verbatim at
# build time; other dependencies replaced by tests/oracle_*
# stubs with a scripted Worktree.git_run table) vs SLA port,
# native whole (dump-sa -> build-asm -> as/ld). The native
# build is serial single-unit with SA_NO_INLINE=1 (the AD
# build-asm wall fix, relay 74229).
# Exit 0 iff native canonical output is identical to the
# oracle; the interpreted diff is reported too
# (SKIP_INTERP=1 skips it). Env: REPO_ROOT, OCAMLC,
# OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
CRATE="$(cd "$(dirname "$0")/.." && pwd)"
if [ -z "${REPO_ROOT:-}" ]; then
  if [ -d "$CRATE/../../wt-sla-ac/lib" ]; then
    REPO_ROOT="$(cd "$CRATE/../../wt-sla-ac" && pwd)"
  else
    REPO_ROOT="$(cd "$CRATE/../../.." && pwd)"
  fi
fi
# Toolchain: house layout first, then bear's local toolchain.
TC_BIN=""
TC_LIB=""
for cand in "$HOME/workspace/toolchain-ocaml-4.14.1/root/usr" \
            "$HOME/workspace/bear-ocaml/toolchain/tc/usr"; do
  if [ -x "$cand/bin/ocamlc.opt" ] || [ -d "$cand/lib/ocaml" ]; then
    TC_LIB="$cand/lib/ocaml"
    if [ -x "$cand/bin/ocamlc.opt" ]; then TC_BIN="$cand/bin"; fi
    break
  fi
done
if [ -z "$TC_BIN" ] && [ -x "$HOME/workspace/bear-ocaml/toolchain/tcbin/ocamlc.opt" ]; then
  TC_BIN="$HOME/workspace/bear-ocaml/toolchain/tcbin"
fi
if [ -z "${OCAMLC:-}" ]; then
  if [ -n "$TC_BIN" ] && [ -x "$TC_BIN/ocamlc.opt" ]; then
    OCAMLC="$TC_BIN/ocamlc.opt"
  elif command -v ocamlc >/dev/null 2>&1; then
    OCAMLC="$(command -v ocamlc)"
  else
    OCAMLC=/usr/bin/ocamlc
  fi
fi
if [ -z "${OCAMLRUN:-}" ]; then
  if [ -n "$TC_BIN" ] && [ -x "$TC_BIN/ocamlrun" ]; then
    OCAMLRUN="$TC_BIN/ocamlrun"
  elif [ -x "$(dirname "$OCAMLC")/ocamlrun" ]; then
    OCAMLRUN="$(dirname "$OCAMLC")/ocamlrun"
  elif command -v ocamlrun >/dev/null 2>&1; then
    OCAMLRUN="$(command -v ocamlrun)"
  else
    OCAMLRUN=/usr/bin/ocamlrun
  fi
fi
if [ -n "$TC_LIB" ] && [ -d "$TC_LIB" ]; then
  export OCAMLLIB="${OCAMLLIB:-$TC_LIB}"
  export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
fi
TEST_SLA="${TEST_SLA:-$HOME/workspace/bear-ocaml/wt-sla-9406/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/bear-ocaml/wt-wide/_build/default/bin/main.exe}"
EVIDENCE="${EVIDENCE:-$(mktemp -d)}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "$EVIDENCE/work.XXXXXX")"
echo "evidence: $EVIDENCE"

cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/tui_data.ml" "$WORK/"
for stub in global_paths session_deep project_id http_server server_gap \
            service sqrequest http_engine stats_debug plugin message \
            session session_store worktree tui_effects tui_dialogs \
            tui_keybind tui_util tui_screens; do
  cp "$CRATE/tests/oracle_$stub.ml" "$WORK/$stub.ml"
done
cp "$CRATE/tests/tui_data_oracle.ml" "$WORK/"
# Extract the lib/tui_feature.ml sections tui_data calls,
# verbatim, by marker ranges (diff_file/parse_patch, plugin
# entries, stats_input/stats_of_sessions).
FEATURE="$REPO_ROOT/lib/tui_feature.ml"
{
  echo "(* Extracted verbatim from lib/tui_feature.ml by run_tui_data_diff.sh. *)"
  sed -n '/^type diff_file = {/,/^}$/p' "$FEATURE"
  sed -n '/^let starts_with s prefix =/,/^let parse_patch text =/p' "$FEATURE" \
    | sed '$d'
  sed -n '/^let parse_patch text =/,/^let hunk_starts patch =/p' "$FEATURE" \
    | sed '$d'
  sed -n '/^type plugin_entry = {/,/^let plugin_is_local_target/p' "$FEATURE" \
    | sed '$d'
  sed -n '/^let sort_plugin_entries entries =/,/^let visible_plugin_entries/p' \
    "$FEATURE" | sed '$d'
  sed -n '/^let plugin_entries_of_infos/,/^let builtin_tui_plugins =/p' \
    "$FEATURE" | sed '$d'
  sed -n '/^let builtin_tui_plugins =/,/^let stats_number value =/p' \
    "$FEATURE" | sed '$d'
  sed -n '/^let stats_of_sessions/,/^type update_notification = {/p' \
    "$FEATURE" | sed '$d'
} > "$WORK/tui_feature.ml"
for marker in "let parse_patch" "let sort_plugin_entries" \
              "let plugin_entries_of_infos" "let builtin_plugin_entries" \
              "type stats_input" "let stats_of_sessions"; do
  grep -q "$marker" "$WORK/tui_feature.ml" \
    || { echo "FEATURE EXTRACTION FAILED: $marker"; exit 1; }
done
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" \
  unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/global_paths.ml" "$WORK/session_deep.ml" \
  "$WORK/project_id.ml" "$WORK/http_server.ml" "$WORK/server_gap.ml" \
  "$WORK/service.ml" "$WORK/sqrequest.ml" "$WORK/http_engine.ml" \
  "$WORK/stats_debug.ml" "$WORK/plugin.ml" "$WORK/message.ml" \
  "$WORK/session.ml" "$WORK/session_store.ml" "$WORK/worktree.ml" \
  "$WORK/tui_feature.ml" "$WORK/tui_effects.ml" "$WORK/tui_dialogs.ml" \
  "$WORK/tui_keybind.ml" "$WORK/tui_util.ml" "$WORK/tui_screens.ml" \
  "$WORK/tui_data.ml" "$WORK/tui_data_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -30 "$EVIDENCE/oracle_build.log"; exit 1; }
TZ=UTC timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/ocaml.txt" \
  2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/oracle_err.log"; exit 1; }
echo "oracle lines: $(wc -l < "$EVIDENCE/ocaml.txt")"

timeout 180 "$TEST_SLA" --dump-sa "$CRATE/tests/tui_data_harness.sla" \
  > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/dump.err"; exit 1; }
echo "unit.sa lines: $(wc -l < "$WORK/unit.sa")"
SA_NO_INLINE=1 timeout 600 "$SA" build-asm "$WORK/unit.sa" -o "$WORK/unit.s" \
  > "$EVIDENCE/build.log" 2>&1 \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/build.log"; exit 1; }
# House objdiff pattern: the deep-copy glue exhausts the
# default 256MiB SA heap arena in this harness.
sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/unit.s"
as -o "$WORK/unit.o" "$WORK/unit.s" \
  && ld -o "$WORK/unit.bin" "$WORK/unit.o" \
  || { echo "LINK FAILED"; exit 1; }
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" \
  > "$EVIDENCE/sla_native.txt" 2> "$EVIDENCE/native_run.err") \
  || { echo "NATIVE RUN FAILED"; tail -5 "$EVIDENCE/native_run.err"; exit 1; }
echo "native lines: $(wc -l < "$EVIDENCE/sla_native.txt")"

status=0
if diff -u "$EVIDENCE/ocaml.txt" "$EVIDENCE/sla_native.txt" \
    > "$EVIDENCE/diff_native.txt"; then
  echo "PASS tui_data native whole differential: $(wc -l < "$EVIDENCE/ocaml.txt") lines, 0 diff"
else
  echo "FAIL tui_data native whole differential"
  head -80 "$EVIDENCE/diff_native.txt"
  status=1
fi

if [ "${SKIP_INTERP:-0}" != "1" ]; then
  if timeout 900 "$TEST_SLA" --run-file \
      "$CRATE/tests/tui_data_harness.sla" \
      > "$EVIDENCE/sla_interp_raw.txt" 2> "$EVIDENCE/interp.err"; then
    python3 - "$EVIDENCE/sla_interp_raw.txt" "$EVIDENCE/sla_interp.txt" <<'PY'
import sys
raw = open(sys.argv[1], "rb").read().decode("utf-8", "surrogateescape")
marker = "stdout: "
pos = raw.find(marker)
if pos < 0:
    sys.exit("no stdout marker in runner output")
body = raw[pos + len(marker):]
if body.endswith("\n"):
    body = body[:-1]
out = []
i = 0
while i < len(body):
    c = body[i]
    if c == "\\" and i + 1 < len(body):
        n = body[i + 1]
        if n == "n":
            out.append("\n"); i += 2; continue
        if n == "t":
            out.append("\t"); i += 2; continue
        if n == "\\":
            out.append("\\"); i += 2; continue
        if n == '"':
            out.append('"'); i += 2; continue
        if n == "r":
            out.append("\r"); i += 2; continue
    out.append(c); i += 1
open(sys.argv[2], "w", encoding="utf-8", newline="").write("".join(out))
PY
    if diff -u "$EVIDENCE/ocaml.txt" "$EVIDENCE/sla_interp.txt" \
        > "$EVIDENCE/diff_interp.txt"; then
      echo "PASS tui_data interpreted differential: 0 diff"
    else
      echo "FAIL tui_data interpreted differential"
      head -80 "$EVIDENCE/diff_interp.txt"
      status=1
    fi
  else
    echo "INTERP RUN FAILED/TIMEOUT (see $EVIDENCE/interp.err)"
    status=1
  fi
fi
exit $status
