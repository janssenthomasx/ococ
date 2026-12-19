#!/usr/bin/env bash
# Differential run: OCaml original (lib/live_overlay.ml) vs SLA port
# (sla/crates/live_overlay/src/live_overlay.sla). Exit 0 iff canonical outputs are identical.
# Env: OCAMLC (default: home toolchain ocamlc.opt), SLA_TEST_SLA
# (default: ocaml-sci clean-tree test_sla.exe), EVIDENCE dir.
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

cp lib/message.ml lib/live_overlay.ml sla/crates/live_overlay/tests/live_overlay_oracle.ml "$WORK/"
"$OCAMLC" -thread unix.cma threads.cma -I "$WORK" -o "$WORK/oracle" "$WORK/message.ml" "$WORK/live_overlay.ml" "$WORK/live_overlay_oracle.ml"
"$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun" "$WORK/oracle" > "$EVIDENCE/live_overlay_ocaml.txt" 2> "$EVIDENCE/live_overlay_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/live_overlay/tests/live_overlay_harness.sla > "$EVIDENCE/live_overlay_sla_raw.txt" 2> "$EVIDENCE/live_overlay_sla_stderr.txt"
python3 - "$EVIDENCE/live_overlay_sla_raw.txt" "$EVIDENCE/live_overlay_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/live_overlay_ocaml.txt" "$EVIDENCE/live_overlay_sla.txt" > "$EVIDENCE/live_overlay_diff.txt"; then
  echo "live_overlay differential: PASS ($(wc -l < "$EVIDENCE/live_overlay_ocaml.txt") canonical lines, 0 diff)"
else
  echo "live_overlay differential: FAIL"
  cat "$EVIDENCE/live_overlay_diff.txt"
  exit 1
fi
