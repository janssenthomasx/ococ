#!/usr/bin/env bash
# Differential run: OCaml original (lib/config_wire.ml +
# lib/config_observers.ml) vs SLA port
# (sla/crates/config_wire/src/config_wire.sla). Both sides run
# in scratch roots holding proj/.git; outputs are
# root-normalized. Oracle deps: lib/json.ml, lib/config_wire.ml
# and lib/config_observers.ml originals; config.ml,
# config_load.ml, global_paths.ml, system_prompt.ml,
# shell_select.ml, tool_output.ml, snapshot.ml are the
# extracts in this tests dir (see their headers).
# Env: OCAMLC, SLA_TEST_SLA, EVIDENCE (see run_model_ref_diff.sh).
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

OROOT="$WORK/cw-ocaml"
SROOT="$WORK/cw-sla"
mkdir -p "$OROOT/proj/sub" "$OROOT/proj/.git" "${OROOT}2/plain"
mkdir -p "$SROOT/proj/sub" "$SROOT/proj/.git" "${SROOT}2/plain"

cp lib/json.ml lib/config_wire.ml lib/config_observers.ml sla/crates/config_wire/tests/config.ml sla/crates/config_wire/tests/config_load.ml sla/crates/config_wire/tests/global_paths.ml sla/crates/config_wire/tests/system_prompt.ml sla/crates/config_wire/tests/shell_select.ml sla/crates/config_wire/tests/tool_output.ml sla/crates/config_wire/tests/snapshot.ml "$WORK/"
sed "s|__ROOT__|$OROOT|g" sla/crates/config_wire/tests/config_wire_oracle.ml > "$WORK/config_wire_oracle.ml"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/config.ml" "$WORK/config_load.ml" "$WORK/global_paths.ml" "$WORK/system_prompt.ml" "$WORK/shell_select.ml" "$WORK/tool_output.ml" "$WORK/snapshot.ml" "$WORK/config_observers.ml" "$WORK/config_wire.ml" "$WORK/config_wire_oracle.ml"
"$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun" "$WORK/oracle" > "$EVIDENCE/config_wire_ocaml_raw.txt" 2> "$EVIDENCE/config_wire_exn_evidence.txt"

sed -e "s|__ROOT__|$SROOT|g" -e "s|@import \"../src/config_wire.sla\"|@import \"$PWD/sla/crates/config_wire/src/config_wire.sla\"|" sla/crates/config_wire/tests/config_wire_harness.sla > "$WORK/config_wire_harness.sla"
"$SLA_TEST_SLA" --run-file "$WORK/config_wire_harness.sla" > "$EVIDENCE/config_wire_sla_raw.txt" 2> "$EVIDENCE/config_wire_sla_stderr.txt"
python3 - "$EVIDENCE/config_wire_sla_raw.txt" "$EVIDENCE/config_wire_sla_decoded.txt" <<'PY'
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

sed "s|$OROOT|<ROOT>|g" "$EVIDENCE/config_wire_ocaml_raw.txt" > "$EVIDENCE/config_wire_ocaml.txt"
sed "s|$SROOT|<ROOT>|g" "$EVIDENCE/config_wire_sla_decoded.txt" > "$EVIDENCE/config_wire_sla.txt"

if diff -u "$EVIDENCE/config_wire_ocaml.txt" "$EVIDENCE/config_wire_sla.txt" > "$EVIDENCE/config_wire_diff.txt"; then
  echo "config_wire differential: PASS ($(wc -l < "$EVIDENCE/config_wire_ocaml.txt") canonical lines, 0 diff)"
else
  echo "config_wire differential: FAIL"
  cat "$EVIDENCE/config_wire_diff.txt"
  exit 1
fi
