#!/usr/bin/env bash
# Differential run: OCaml original (lib/shell_cleanup.ml) vs
# SLA port, each on an identical data tree.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-g}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/shell_cleanup.ml sla/crates/shell_cleanup/tests/shell_cleanup_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma "$WORK/shell_cleanup.ml" "$WORK/shell_cleanup_oracle.ml"

for side in ocaml sla; do
  mkdir -p "$WORK/data-$side/shell/proj1" "$WORK/data-$side/shell/proj2"
done
"$WORK/oracle" "$WORK/data-ocaml" > "$EVIDENCE/shell_cleanup_ocaml.txt"

# Build the SLA-side tree with the same files/mtimes the
# oracle creates (now = 1700000000).
python3 - "$WORK/data-sla" <<'PY'
import os, sys
base = sys.argv[1]
now = 1700000000.0
day = 86400.0
files = [
    ("shell/proj1/sh_aaaaaaaaaaaa.out", 10.0),
    ("shell/proj1/sh_bbbbbbbbbbbb.out", 1.0),
    ("shell/proj1/sh_cccccccccccc.out", 10.0),
    ("shell/proj1/notes.txt", 30.0),
    ("shell/proj1/sh_dddddddddddd.out", 7.0),
    ("shell/proj2/sh_eeeeeeeeeeee.out", 8.0),
    ("shell/proj2/sh_ffffffffffff.out", 6.0),
    ("shell/sh_999999999999.out", 30.0),
]
for rel, age in files:
    p = os.path.join(base, rel)
    with open(p, "w") as f:
        f.write("x")
    t = now - age * day
    os.utime(p, (t, t))
PY

sed "s|__DATA__|$WORK/data-sla|" sla/crates/shell_cleanup/tests/shell_cleanup_harness.sla > "$WORK/harness.sla"
sed -i 's|@import "../src/shell_cleanup.sla"|@import "'"$PWD"'/sla/crates/shell_cleanup/src/shell_cleanup.sla"|' "$WORK/harness.sla"
"$SLA_TEST_SLA" --run-file "$WORK/harness.sla" > "$EVIDENCE/shell_cleanup_sla_raw.txt" 2> "$EVIDENCE/shell_cleanup_sla_stderr.txt"
python3 - "$EVIDENCE/shell_cleanup_sla_raw.txt" "$EVIDENCE/shell_cleanup_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/shell_cleanup_ocaml.txt" "$EVIDENCE/shell_cleanup_sla.txt" > "$EVIDENCE/shell_cleanup_diff.txt"; then
  echo "shell_cleanup differential: PASS ($(wc -l < "$EVIDENCE/shell_cleanup_ocaml.txt") canonical lines, 0 diff)"
else
  echo "shell_cleanup differential: FAIL"
  cat "$EVIDENCE/shell_cleanup_diff.txt"
  exit 1
fi
