#!/usr/bin/env bash
# Differential run for the simulated_provider SLA draft (batch AC,
# helping xiaomao): OCaml original (lib/simulated_provider.ml and
# its dependency closure) vs SLA draft harness, interpreted
# (test_sla --run-file) and native whole build (sa build-asm,
# as + ld). Exit 0 iff canonical outputs are identical.
#
# Draft layout: this script lives in
# sla-ac-drafts/simulated_provider/tests/. The draft src uses
# landing-relative imports (../../str_util/...), so the script
# stages a copy under $WORK/stage/sla/crates/simulated_provider
# and symlinks dependency crates from the wt-sla-ac tree
# (str_util, json, websocket). wt-sla-ac is only read.
#
# Host simulation in the harness (see harness header): bound
# port, Json.parse error text, masked client wire frames.
# Oracle links the real lib files; ephemeral ports normalize
# to PORT. Oversize send_text (>64MiB) is not exercised.
#
# Env: OCAMLC (default /usr/bin/ocamlc), SLA_TEST_SLA, SA,
# SLA_WT (wt-sla-ac tree), EVIDENCE dir, INTERP_TIMEOUT seconds
# (default 1800; the interpreter is slow on this harness),
# SKIP_INTERP=1 to run only the native differential,
# KEEP_WORK=1 to keep the staging/build dir.
set -euo pipefail

MODULE=simulated_provider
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
EVIDENCE="${EVIDENCE:-$(mktemp -d "${TMPDIR:-/tmp}/simulated-provider-evidence.XXXXXX")}"
INTERP_TIMEOUT="${INTERP_TIMEOUT:-1800}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/simulated-provider-diff.XXXXXX")"
if [ "${KEEP_WORK:-0}" != "1" ]; then
  trap 'rm -rf "$WORK"' EXIT
fi
echo "evidence: $EVIDENCE"
echo "work: $WORK"

# ---- oracle: real lib dependency closure ----
mkdir -p "$WORK/oracle"
cp "$SLA_WT/lib/json.ml" "$SLA_WT/lib/project_id.ml" \
   "$SLA_WT/lib/websocket.ml" "$SLA_WT/lib/drive_manifest.ml" \
   "$SLA_WT/lib/simulated_provider.ml" \
   "$SCRIPT_DIR/simulated_provider_oracle.ml" "$WORK/oracle/"
"$OCAMLC" -thread -I +threads -I "$WORK/oracle" -o "$WORK/oracle/oracle" \
  unix.cma threads.cma \
  "$WORK/oracle/json.ml" "$WORK/oracle/project_id.ml" \
  "$WORK/oracle/websocket.ml" "$WORK/oracle/drive_manifest.ml" \
  "$WORK/oracle/simulated_provider.ml" \
  "$WORK/oracle/simulated_provider_oracle.ml"
"$WORK/oracle/oracle" > "$EVIDENCE/simulated_provider_ocaml.txt" \
  2> "$EVIDENCE/simulated_provider_oracle_stderr.txt"
LINES="$(wc -l < "$EVIDENCE/simulated_provider_ocaml.txt")"
echo "oracle: $LINES canonical lines"

# ---- stage draft crate tree ----
STAGE="$WORK/stage"
mkdir -p "$STAGE/sla/crates/$MODULE/src" "$STAGE/sla/crates/$MODULE/tests"
cp "$MODULE_DIR/src/$MODULE.sla" "$STAGE/sla/crates/$MODULE/src/"
cp "$SCRIPT_DIR/${MODULE}_harness.sla" "$STAGE/sla/crates/$MODULE/tests/"
for dep in str_util json websocket; do
  ln -s "$SLA_WT/sla/crates/$dep" "$STAGE/sla/crates/$dep"
done

# ---- interpreted differential ----
if [ "${SKIP_INTERP:-0}" = "1" ]; then
  echo "interpreted: SKIPPED (SKIP_INTERP=1)"
else
  (cd "$STAGE" && timeout "$INTERP_TIMEOUT" "$SLA_TEST_SLA" \
     --run-file "sla/crates/$MODULE/tests/${MODULE}_harness.sla") \
    > "$EVIDENCE/simulated_provider_sla_raw.txt" \
    2> "$EVIDENCE/simulated_provider_sla_stderr.txt"
  python3 - "$EVIDENCE/simulated_provider_sla_raw.txt" \
            "$EVIDENCE/simulated_provider_sla.txt" <<'PY'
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
  if diff -u "$EVIDENCE/simulated_provider_ocaml.txt" \
             "$EVIDENCE/simulated_provider_sla.txt" \
       > "$EVIDENCE/simulated_provider_interp_diff.txt"; then
    echo "interpreted differential: PASS ($LINES canonical lines, 0 diff)"
  else
    echo "interpreted differential: FAIL"
    cat "$EVIDENCE/simulated_provider_interp_diff.txt"
    exit 1
  fi
fi

# ---- native whole differential ----
(cd "$STAGE" && "$SLA_TEST_SLA" \
   --dump-sa "sla/crates/$MODULE/tests/${MODULE}_harness.sla") \
  > "$WORK/harness.sa" 2> "$EVIDENCE/simulated_provider_dump_stderr.txt"
"$SA" build-asm "$WORK/harness.sa" -o "$WORK/harness.s" \
  2> "$EVIDENCE/simulated_provider_asm_stderr.txt"
as -o "$WORK/harness.o" "$WORK/harness.s"
ld -o "$WORK/harness" "$WORK/harness.o"
"$WORK/harness" > "$EVIDENCE/simulated_provider_native.txt"
if diff -u "$EVIDENCE/simulated_provider_ocaml.txt" \
           "$EVIDENCE/simulated_provider_native.txt" \
     > "$EVIDENCE/simulated_provider_native_diff.txt"; then
  echo "native differential: PASS ($LINES canonical lines, 0 diff)"
else
  echo "native differential: FAIL"
  cat "$EVIDENCE/simulated_provider_native_diff.txt"
  exit 1
fi
echo "simulated_provider differential: PASS"
