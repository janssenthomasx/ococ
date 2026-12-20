#!/bin/bash
# tui_keybind differential runner: SLA harness vs OCaml oracle
# (real lib/json.ml + lib/tui_keybind.ml).
set -u
ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
EVIDENCE="${EVIDENCE:-/tmp}"
TEST_SLA="$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe"
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export LD_LIBRARY_PATH="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/x86_64-linux-gnu${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
OCAMLRUN="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun"
WORK="$(mktemp -d /tmp/tui_keybind_diff.XXXXXX)"
trap 'rm -rf "$WORK"' EXIT

# SLA side
"$TEST_SLA" --run-file "$ROOT/sla/crates/tui_keybind/tests/tui_keybind_harness.sla" \
  > "$EVIDENCE/tui_keybind_sla_raw.txt" 2> "$EVIDENCE/tui_keybind_sla_stderr.txt"
python3 - "$EVIDENCE/tui_keybind_sla_raw.txt" "$EVIDENCE/tui_keybind_sla.txt" << 'PY'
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

# OCaml oracle side
cp "$ROOT/lib/json.ml" "$WORK/json.ml"
cp "$ROOT/lib/tui_keybind.ml" "$WORK/tui_keybind.ml"
cp "$ROOT/sla/crates/tui_keybind/tests/tui_keybind_oracle.ml" "$WORK/oracle.ml"
(cd "$WORK" && "$OCAMLC" -thread -o oracle unix.cma threads.cma json.ml tui_keybind.ml oracle.ml) \
  > "$EVIDENCE/tui_keybind_oracle_build.log" 2>&1
if [ ! -x "$WORK/oracle" ]; then
  echo "tui_keybind differential: ORACLE BUILD FAILED"
  tail -20 "$EVIDENCE/tui_keybind_oracle_build.log"
  exit 1
fi
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/tui_keybind_ocaml.txt" 2> "$EVIDENCE/tui_keybind_ocaml_stderr.txt"

if diff -u "$EVIDENCE/tui_keybind_ocaml.txt" "$EVIDENCE/tui_keybind_sla.txt" > "$EVIDENCE/tui_keybind_diff.txt"; then
  N=$(wc -l < "$EVIDENCE/tui_keybind_ocaml.txt")
  echo "tui_keybind differential: PASS ($N canonical lines, 0 diff)"
else
  echo "tui_keybind differential: FAIL"
  head -60 "$EVIDENCE/tui_keybind_diff.txt"
  exit 1
fi
