#!/usr/bin/env bash
# Differential run: OCaml stdlib Filename/String vs SLA bun_path.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-c}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/bun_path.ml sla/crates/bun_path/tests/bun_path_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/bun_path.ml" "$WORK/bun_path_oracle.ml"
mkdir -p "$WORK/fix/home/.bun/bin" "$WORK/fix/home/.local/bin" "$WORK/fix/home2/.local/bin" "$WORK/fix/home3/.opencode/bin" "$WORK/fix/home4" "$WORK/fix/install/bin" "$WORK/fix/pathbin" "$WORK/fix/pathbin2" "$WORK/fix/pathbin3/bun" "$WORK/fix/emptydir"
touch "$WORK/fix/home/.bun/bin/bun" "$WORK/fix/home/.local/bin/bun" "$WORK/fix/home2/.local/bin/bun" "$WORK/fix/home3/.opencode/bin/bun" "$WORK/fix/install/bin/bun" "$WORK/fix/pathbin/bun" "$WORK/fix/pathbin2/bun"
chmod 755 "$WORK/fix/home/.bun/bin/bun" "$WORK/fix/home/.local/bin/bun" "$WORK/fix/home2/.local/bin/bun" "$WORK/fix/home3/.opencode/bin/bun" "$WORK/fix/install/bin/bun" "$WORK/fix/pathbin2/bun" "$WORK/fix/pathbin3/bun"
chmod 644 "$WORK/fix/pathbin/bun"
FIXDIR="$WORK/fix" HOME="$WORK/fix/home4" PATH="$WORK/fix/pathbin2" "$WORK/oracle" > "$EVIDENCE/bun_path_ocaml.txt"

FIXDIR="$WORK/fix" HOME="$WORK/fix/home4" PATH="$WORK/fix/pathbin2" "$SLA_TEST_SLA" --run-file sla/crates/bun_path/tests/bun_path_harness.sla > "$EVIDENCE/bun_path_sla_raw.txt" 2> "$EVIDENCE/bun_path_sla_stderr.txt"
python3 - "$EVIDENCE/bun_path_sla_raw.txt" "$EVIDENCE/bun_path_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/bun_path_ocaml.txt" "$EVIDENCE/bun_path_sla.txt" > "$EVIDENCE/bun_path_diff.txt"; then
  echo "bun_path differential: PASS ($(wc -l < "$EVIDENCE/bun_path_ocaml.txt") canonical lines, 0 diff)"
else
  echo "bun_path differential: FAIL"
  cat "$EVIDENCE/bun_path_diff.txt"
  exit 1
fi
