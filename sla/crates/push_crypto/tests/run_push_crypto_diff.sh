#!/usr/bin/env bash
# Differential run: OCaml Push_crypto vs SLA push_crypto.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-i}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp sla/crates/push_crypto/tests/push_crypto_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/push_crypto_oracle.ml"
mkdir -p "$WORK/fix"
FIXDIR="$WORK/fix" "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/push_crypto_ocaml.txt"

: > "$EVIDENCE/push_crypto_sla.txt"
for part in p1 p2 p3 p4; do
FIXDIR="$WORK/fix" "$SLA_TEST_SLA" --run-file sla/crates/push_crypto/tests/push_crypto_harness_${part}.sla > "$EVIDENCE/push_crypto_sla_raw_${part}.txt" 2> "$EVIDENCE/push_crypto_sla_stderr_${part}.txt"
python3 - "$EVIDENCE/push_crypto_sla_raw_${part}.txt" "$EVIDENCE/push_crypto_sla_${part}.txt" <<'PY'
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
cat "$EVIDENCE/push_crypto_sla_${part}.txt" >> "$EVIDENCE/push_crypto_sla.txt"
done

if diff -u "$EVIDENCE/push_crypto_ocaml.txt" "$EVIDENCE/push_crypto_sla.txt" > "$EVIDENCE/push_crypto_diff.txt"; then
  echo "push_crypto differential: PASS ($(wc -l < "$EVIDENCE/push_crypto_ocaml.txt") canonical lines, 0 diff)"
else
  echo "push_crypto differential: FAIL"
  cat "$EVIDENCE/push_crypto_diff.txt"
  exit 1
fi
