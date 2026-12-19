#!/usr/bin/env bash
# Differential run: OCaml original (lib/session_view.ml, Session
# stubbed with the four fields it touches) vs SLA port.
# Exit 0 iff canonical outputs are identical.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence-g}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cat > "$WORK/session.ml" <<'ML'
type t = {
  mutable outcome : string option;
  mutable time_updated : int64;
  mutable time_idle : int64 option;
  mutable time_viewed : int64 option;
}
ML
cp lib/session_view.ml sla/crates/session_view/tests/session_view_oracle.ml "$WORK/"
# oracle defines its own Session stub module; drop it there since
# session.ml now provides it.
python3 - "$WORK/session_view_oracle.ml" <<'PY'
import re, sys
p = sys.argv[1]
src = open(p).read()
src = re.sub(r"module Session = struct.*?end\n", "", src, flags=re.S)
open(p, "w").write(src)
PY
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" "$WORK/session.ml" "$WORK/session_view.ml" "$WORK/session_view_oracle.ml"
"$WORK/oracle" > "$EVIDENCE/session_view_ocaml.txt"

"$SLA_TEST_SLA" --run-file sla/crates/session_view/tests/session_view_harness.sla > "$EVIDENCE/session_view_sla_raw.txt" 2> "$EVIDENCE/session_view_sla_stderr.txt"
python3 - "$EVIDENCE/session_view_sla_raw.txt" "$EVIDENCE/session_view_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/session_view_ocaml.txt" "$EVIDENCE/session_view_sla.txt" > "$EVIDENCE/session_view_diff.txt"; then
  echo "session_view differential: PASS ($(wc -l < "$EVIDENCE/session_view_ocaml.txt") canonical lines, 0 diff)"
else
  echo "session_view differential: FAIL"
  cat "$EVIDENCE/session_view_diff.txt"
  exit 1
fi
