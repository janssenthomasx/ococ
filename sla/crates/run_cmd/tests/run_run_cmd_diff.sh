#!/usr/bin/env bash
# Differential run for the run_cmd SLA draft (batch AC3,
# helping xiaomao): OCaml original (lib/run_cmd.ml and its
# dependency closure) vs SLA draft harness, interpreted
# (test_sla --run-file) and native whole build (sa build-asm,
# as + ld). Exit 0 iff canonical outputs are identical.
#
# Draft layout: this script lives in sla-ac3-run/tests/. The
# draft src uses landing-relative imports (../../str_util/...),
# so the script stages a copy under $WORK/stage/sla/crates/
# run_cmd and symlinks dependency crates from the wt-sla-ac
# tree (str_util, json, message, mime, model_ref).
# wt-sla-ac is only read.
#
# Oracle notes: real lib/json.ml, mime.ml, model_ref.ml,
# session.ml, session_view.ml, turn.ml, run_cmd.ml.
# Deterministic stubs (tests/oracle_*.ml): Message (types and
# constructors transcribed; clock/id faces deterministic),
# Stream (parse_opt/parse_all for turn.ml compile only),
# Session_store (ordered in-memory), Session_deep
# (fork_title/is_settled/copy_message transcribed, repl_fork
# log face), Sqlite_store (scripted seq table),
# Message_json (tokens_to_json transcribed).
# Harness host faces mirror the oracle: injected clock/ids,
# scripted transport event queue, scripted file table at the
# same /tmp/rc-work paths the oracle creates for real,
# validate_agent rule table.
#
# Env: OCAMLC, OCAMLRUN, SLA_TEST_SLA, SA, SLA_WT
# (wt-sla-ac tree), EVIDENCE dir, INTERP_TIMEOUT seconds
# (default 1800), SKIP_INTERP=1 to run only the native
# differential, KEEP_WORK=1 to keep the staging/build dir.
set -euo pipefail

MODULE=run_cmd
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
MODULE_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
DRAFTS_ROOT="$(cd "$MODULE_DIR/.." && pwd)"
if [ -z "${SLA_WT:-}" ]; then
  if [ -f "$MODULE_DIR/../../workspace.toml" ]; then
    SLA_WT="$(cd "$MODULE_DIR/../../.." && pwd)"
  else
    SLA_WT="$DRAFTS_ROOT/wt-sla-ac"
  fi
fi
TC="$HOME/workspace/bear-ocaml/toolchain"
if [ -z "${OCAMLC:-}" ]; then
  if [ -x "$TC/tcbin/ocamlc.opt" ]; then
    OCAMLC="$TC/tcbin/ocamlc.opt"
  else
    OCAMLC=/usr/bin/ocamlc
  fi
fi
if [ -z "${OCAMLRUN:-}" ]; then
  if [ -x "$TC/tcbin/ocamlrun" ]; then
    OCAMLRUN="$TC/tcbin/ocamlrun"
  else
    OCAMLRUN=/usr/bin/ocamlrun
  fi
fi
if [ -d "$TC/tc/usr/lib/ocaml" ]; then
  export OCAMLLIB="${OCAMLLIB:-$TC/tc/usr/lib/ocaml}"
  export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$TC/tc/usr/lib/ocaml/stublibs:$TC/tc/usr/lib/ocaml}"
fi
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/bear-ocaml/wt-sla-9406/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/bear-ocaml/wt-wide/_build/default/bin/main.exe}"
EVIDENCE="${EVIDENCE:-$(mktemp -d "${TMPDIR:-/tmp}/run-cmd-evidence.XXXXXX")}"
INTERP_TIMEOUT="${INTERP_TIMEOUT:-1800}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/run-cmd-diff.XXXXXX")"
if [ "${KEEP_WORK:-0}" != "1" ]; then
  trap 'rm -rf "$WORK"' EXIT
fi
echo "evidence: $EVIDENCE"
echo "work: $WORK"

# ---- oracle: real lib closure + deterministic stubs ----
mkdir -p "$WORK/oracle"
cp "$SLA_WT/lib/json.ml" "$SLA_WT/lib/mime.ml" \
   "$SLA_WT/lib/model_ref.ml" "$SLA_WT/lib/session.ml" \
   "$SLA_WT/lib/session_view.ml" "$SLA_WT/lib/turn.ml" \
   "$SLA_WT/lib/run_cmd.ml" "$SCRIPT_DIR/run_cmd_oracle.ml" \
   "$WORK/oracle/"
cp "$SCRIPT_DIR/oracle_message.ml" "$WORK/oracle/message.ml"
cp "$SCRIPT_DIR/oracle_stream.ml" "$WORK/oracle/stream.ml"
cp "$SCRIPT_DIR/oracle_session_store.ml" "$WORK/oracle/session_store.ml"
cp "$SCRIPT_DIR/oracle_session_deep.ml" "$WORK/oracle/session_deep.ml"
cp "$SCRIPT_DIR/oracle_sqlite_store.ml" "$WORK/oracle/sqlite_store.ml"
cp "$SCRIPT_DIR/oracle_message_json.ml" "$WORK/oracle/message_json.ml"
"$OCAMLC" -thread -I "$WORK/oracle" -o "$WORK/oracle/oracle" \
  unix.cma threads.cma \
  "$WORK/oracle/json.ml" "$WORK/oracle/message.ml" \
  "$WORK/oracle/stream.ml" "$WORK/oracle/mime.ml" \
  "$WORK/oracle/model_ref.ml" "$WORK/oracle/session.ml" \
  "$WORK/oracle/session_store.ml" "$WORK/oracle/session_deep.ml" \
  "$WORK/oracle/session_view.ml" "$WORK/oracle/sqlite_store.ml" \
  "$WORK/oracle/message_json.ml" "$WORK/oracle/turn.ml" \
  "$WORK/oracle/run_cmd.ml" "$WORK/oracle/run_cmd_oracle.ml"
"$OCAMLRUN" "$WORK/oracle/oracle" > "$EVIDENCE/run_cmd_ocaml.txt" \
  2> "$EVIDENCE/run_cmd_oracle_stderr.txt"
LINES="$(wc -l < "$EVIDENCE/run_cmd_ocaml.txt")"
echo "oracle: $LINES canonical lines"

# ---- stage draft crate tree ----
STAGE="$WORK/stage"
mkdir -p "$STAGE/sla/crates/$MODULE/src" "$STAGE/sla/crates/$MODULE/tests"
cp "$MODULE_DIR/src/$MODULE.sla" "$STAGE/sla/crates/$MODULE/src/"
cp "$SCRIPT_DIR/${MODULE}_harness.sla" "$STAGE/sla/crates/$MODULE/tests/"
for dep in str_util json message mime model_ref; do
  ln -s "$SLA_WT/sla/crates/$dep" "$STAGE/sla/crates/$dep"
done

# ---- interpreted differential ----
if [ "${SKIP_INTERP:-0}" = "1" ]; then
  echo "interpreted: SKIPPED (SKIP_INTERP=1)"
else
  (cd "$STAGE" && timeout "$INTERP_TIMEOUT" "$SLA_TEST_SLA" \
     --run-file "sla/crates/$MODULE/tests/${MODULE}_harness.sla") \
    > "$EVIDENCE/run_cmd_sla_raw.txt" \
    2> "$EVIDENCE/run_cmd_sla_stderr.txt"
  python3 - "$EVIDENCE/run_cmd_sla_raw.txt" \
            "$EVIDENCE/run_cmd_sla.txt" <<'PY'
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
  if diff -u "$EVIDENCE/run_cmd_ocaml.txt" \
             "$EVIDENCE/run_cmd_sla.txt" \
       > "$EVIDENCE/run_cmd_interp_diff.txt"; then
    echo "interpreted differential: PASS ($LINES canonical lines, 0 diff)"
  else
    echo "interpreted differential: FAIL"
    cat "$EVIDENCE/run_cmd_interp_diff.txt"
    exit 1
  fi
fi

# ---- native whole differential ----
# Serial single-unit build with SA_NO_INLINE=1 (AD wall fix:
# default merge-SA emit cost), heap raised for the harness.
(cd "$STAGE" && "$SLA_TEST_SLA" \
   --dump-sa "sla/crates/$MODULE/tests/${MODULE}_harness.sla") \
  > "$WORK/harness.sa" 2> "$EVIDENCE/run_cmd_dump_stderr.txt"
SA_NO_INLINE=1 "$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" \
  2> "$EVIDENCE/run_cmd_asm_stderr.txt"
sed -i 's/SA_HEAP_BYTES, 268435456/SA_HEAP_BYTES, 2000000000/' \
  "$WORK/harness.s"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
(ulimit -s unlimited; "$WORK/harness") \
  > "$EVIDENCE/run_cmd_native.txt" \
  2> "$EVIDENCE/run_cmd_native_stderr.txt"
if diff -u "$EVIDENCE/run_cmd_ocaml.txt" \
           "$EVIDENCE/run_cmd_native.txt" \
     > "$EVIDENCE/run_cmd_native_diff.txt"; then
  echo "native differential: PASS ($LINES canonical lines, 0 diff)"
else
  echo "native differential: FAIL"
  cat "$EVIDENCE/run_cmd_native_diff.txt"
  exit 1
fi
echo "run_cmd differential: PASS"
