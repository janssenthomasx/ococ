#!/usr/bin/env bash
# Differential run for the session_cmd SLA draft (batch AC,
# helping xiaomao): OCaml original (lib/session_cmd.ml and its
# dependency closure) vs SLA draft harness, interpreted
# (test_sla --run-file) and native whole build (sa build-asm,
# as + ld). Exit 0 iff canonical outputs are identical.
#
# Draft layout: this script lives in
# sla-ac-drafts/session_cmd/tests/. The draft src uses
# landing-relative imports (../../str_util/...), so the script
# stages a copy under $WORK/stage/sla/crates/session_cmd and
# symlinks dependency crates from the wt-sla-ac tree (str_util,
# json, message, shell_result). wt-sla-ac is only read.
#
# Oracle notes: the real lib/session_store.ml pulls in
# Session_execution/Permission/Background_jobs/
# Session_environment/Fuzzy, so the oracle carries a minimal
# in-memory Session_store stub between SESSION_STORE_STUB
# markers; this script extracts it to session_store.ml. The
# stub transcribes the real list/delete/children/owner
# semantics (see oracle header). Harness host simulation (see
# harness header): Message_json.to_json serialization and
# of_json decoding shapes, localtime offsets, now_ms/cwd.
# Import time.updated (real now) normalizes to NOW.
#
# Env: OCAMLC (default /usr/bin/ocamlc), SLA_TEST_SLA, SA,
# SLA_WT (wt-sla-ac tree), EVIDENCE dir, INTERP_TIMEOUT seconds
# (default 1800; the interpreter is slow on this harness),
# SKIP_INTERP=1 to run only the native differential,
# KEEP_WORK=1 to keep the staging/build dir.
set -euo pipefail

MODULE=session_cmd
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
MODULE_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
DRAFTS_ROOT="$(cd "$MODULE_DIR/.." && pwd)"
if [ -z "${SLA_WT:-}" ]; then
  if [ -f "$MODULE_DIR/../../workspace.toml" ]; then
    SLA_WT="$(cd "$MODULE_DIR/../../.." && pwd)"
  else
    SLA_WT="$DRAFTS_ROOT/../wt-sla-ac"
  fi
fi
OCAMLC="${OCAMLC:-/usr/bin/ocamlc}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/bear-ocaml/wt-sla-9406/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/bear-ocaml/wt-wide/_build/default/bin/main.exe}"
EVIDENCE="${EVIDENCE:-$(mktemp -d "${TMPDIR:-/tmp}/session-cmd-evidence.XXXXXX")}"
INTERP_TIMEOUT="${INTERP_TIMEOUT:-1800}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/session-cmd-diff.XXXXXX")"
if [ "${KEEP_WORK:-0}" != "1" ]; then
  trap 'rm -rf "$WORK"' EXIT
fi
echo "evidence: $EVIDENCE"
echo "work: $WORK"

# ---- oracle: real lib closure + extracted Session_store stub ----
mkdir -p "$WORK/oracle"
cp "$SLA_WT/lib/json.ml" "$SLA_WT/lib/message.ml" \
   "$SLA_WT/lib/message_json.ml" "$SLA_WT/lib/session.ml" \
   "$SLA_WT/lib/session_cmd.ml" \
   "$SCRIPT_DIR/session_cmd_oracle.ml" "$WORK/oracle/"
sed -n '/SESSION_STORE_STUB_BEGIN/,/SESSION_STORE_STUB_END/p' \
  "$SCRIPT_DIR/session_cmd_oracle.ml" \
  | sed '1d;$d' > "$WORK/oracle/session_store.ml"
"$OCAMLC" -thread -I +threads -I "$WORK/oracle" -o "$WORK/oracle/oracle" \
  unix.cma threads.cma \
  "$WORK/oracle/json.ml" "$WORK/oracle/message.ml" \
  "$WORK/oracle/message_json.ml" "$WORK/oracle/session.ml" \
  "$WORK/oracle/session_store.ml" "$WORK/oracle/session_cmd.ml" \
  "$WORK/oracle/session_cmd_oracle.ml"
"$WORK/oracle/oracle" > "$EVIDENCE/session_cmd_ocaml.txt" \
  2> "$EVIDENCE/session_cmd_oracle_stderr.txt"
LINES="$(wc -l < "$EVIDENCE/session_cmd_ocaml.txt")"
echo "oracle: $LINES canonical lines"

# ---- stage draft crate tree ----
STAGE="$WORK/stage"
mkdir -p "$STAGE/sla/crates/$MODULE/src" "$STAGE/sla/crates/$MODULE/tests"
cp "$MODULE_DIR/src/$MODULE.sla" "$STAGE/sla/crates/$MODULE/src/"
cp "$SCRIPT_DIR/${MODULE}_harness.sla" "$STAGE/sla/crates/$MODULE/tests/"
for dep in str_util json message shell_result; do
  ln -s "$SLA_WT/sla/crates/$dep" "$STAGE/sla/crates/$dep"
done

# ---- interpreted differential ----
if [ "${SKIP_INTERP:-0}" = "1" ]; then
  echo "interpreted: SKIPPED (SKIP_INTERP=1)"
else
  (cd "$STAGE" && timeout "$INTERP_TIMEOUT" "$SLA_TEST_SLA" \
     --run-file "sla/crates/$MODULE/tests/${MODULE}_harness.sla") \
    > "$EVIDENCE/session_cmd_sla_raw.txt" \
    2> "$EVIDENCE/session_cmd_sla_stderr.txt"
  python3 - "$EVIDENCE/session_cmd_sla_raw.txt" \
            "$EVIDENCE/session_cmd_sla.txt" <<'PY'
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
  if diff -u "$EVIDENCE/session_cmd_ocaml.txt" \
             "$EVIDENCE/session_cmd_sla.txt" \
       > "$EVIDENCE/session_cmd_interp_diff.txt"; then
    echo "interpreted differential: PASS ($LINES canonical lines, 0 diff)"
  else
    echo "interpreted differential: FAIL"
    cat "$EVIDENCE/session_cmd_interp_diff.txt"
    exit 1
  fi
fi

# ---- native whole differential ----
(cd "$STAGE" && "$SLA_TEST_SLA" \
   --dump-sa "sla/crates/$MODULE/tests/${MODULE}_harness.sla") \
  > "$WORK/harness.sa" 2> "$EVIDENCE/session_cmd_dump_stderr.txt"
"$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" \
  2> "$EVIDENCE/session_cmd_asm_stderr.txt"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
"$WORK/harness" > "$EVIDENCE/session_cmd_native.txt"
if diff -u "$EVIDENCE/session_cmd_ocaml.txt" \
           "$EVIDENCE/session_cmd_native.txt" \
     > "$EVIDENCE/session_cmd_native_diff.txt"; then
  echo "native differential: PASS ($LINES canonical lines, 0 diff)"
else
  echo "native differential: FAIL"
  cat "$EVIDENCE/session_cmd_native_diff.txt"
  exit 1
fi
echo "session_cmd differential: PASS"
