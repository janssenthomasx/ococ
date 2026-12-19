#!/usr/bin/env bash
# Differential run: OCaml original (lib/pty_info.ml over lib/json.ml
# + Pty.info type face) vs SLA port.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/json.ml lib/pty_info.ml "$WORK/"
cp sla/crates/pty_info/tests/pty_face.ml "$WORK/pty.ml"
cp sla/crates/pty_info/tests/pty_info_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/pty.ml" "$WORK/pty_info.ml" "$WORK/pty_info_oracle.ml"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/pty_info_ocaml.txt"

# Two harness files (cases_a / cases_b) keep each SLA compile
# small; canonical outputs concatenate in case order.
"$SLA_TEST_SLA" --run-file sla/crates/pty_info/tests/pty_info_harness_a.sla > "$EVIDENCE/pty_info_sla_raw_a.txt" 2> "$EVIDENCE/pty_info_sla_stderr.txt"
"$SLA_TEST_SLA" --run-file sla/crates/pty_info/tests/pty_info_harness_b.sla > "$EVIDENCE/pty_info_sla_raw_b.txt" 2>> "$EVIDENCE/pty_info_sla_stderr.txt"
cat "$EVIDENCE/pty_info_sla_raw_a.txt" "$EVIDENCE/pty_info_sla_raw_b.txt" > "$EVIDENCE/pty_info_sla_raw.txt"
python3 - "$EVIDENCE/pty_info_sla_raw_a.txt" "$EVIDENCE/pty_info_sla_raw_b.txt" "$EVIDENCE/pty_info_sla.txt" <<'PY'
import sys
def extract(path):
    raw = open(path, "rb").read().decode("utf-8", "surrogateescape")
    marker = "stdout: "
    pos = raw.find(marker)
    if pos < 0:
        sys.exit("no stdout marker in runner output")
    body = raw[pos + len(marker):]
    if body.endswith("\n"):
        body = body[:-1]
    return body
def decode(body):
    out = []
    i = 0
    while i < len(body):
        c = body[i]
        if c == "\\" and i + 1 < len(body):
            n = body[i + 1]
            if n == "n":
                out.append("\n")
            elif n == "t":
                out.append("\t")
            elif n == "r":
                out.append("\r")
            elif n == "\\":
                out.append("\\")
            else:
                out.append(n)
            i += 2
        else:
            out.append(c)
            i += 1
    return "".join(out)
open(sys.argv[3], "w", encoding="utf-8", newline="").write(decode(extract(sys.argv[1])) + decode(extract(sys.argv[2])))
sys.exit(0)
body = extract(sys.argv[1])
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
open(sys.argv[3], "w", encoding="utf-8", newline="").write("".join(out))
PY

if diff -u "$EVIDENCE/pty_info_ocaml.txt" "$EVIDENCE/pty_info_sla.txt" > "$EVIDENCE/pty_info_diff.txt"; then
  echo "pty_info differential: PASS ($(wc -l < "$EVIDENCE/pty_info_ocaml.txt") canonical lines, 0 diff)"
else
  echo "pty_info differential: FAIL"
  cat "$EVIDENCE/pty_info_diff.txt"
  exit 1
fi
