#!/usr/bin/env bash
# Differential test for the tui_slot crate: OCaml oracle
# (verbatim lib/tui_slot.ml) vs the SLA port. Case tables
# for both sides are generated from one spec by
# gen_tui_slot_cases.py before either side builds.
# Exit 0 iff the two canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/tui_slot"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-sla-slice3-evidence/tui_slot}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlopt.opt}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
echo "tui_slot differential: workdir $WORK evidence $EVIDENCE"

python3 "$CRATE/tests/gen_tui_slot_cases.py" > "$EVIDENCE/tui_slot_gen.log" 2>&1
if [ $? -ne 0 ]; then echo "CASE GENERATION FAILED"; tail -20 "$EVIDENCE/tui_slot_gen.log"; exit 1; fi

cp "$REPO_ROOT/lib/tui_slot.ml" "$WORK/tui_slot.ml"
cp "$CRATE/tests/tui_slot_cases.ml" "$WORK/tui_slot_cases.ml"
cp "$CRATE/tests/tui_slot_oracle.ml" "$WORK/tui_slot_oracle.ml"
cd "$WORK"
OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  "$OCAMLC" -I "$WORK" tui_slot.ml tui_slot_cases.ml tui_slot_oracle.ml -o oracle \
  > "$EVIDENCE/tui_slot_oracle_build.log" 2>&1
if [ $? -ne 0 ]; then echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/tui_slot_oracle_build.log"; exit 1; fi
"$WORK/oracle" > "$EVIDENCE/tui_slot_oracle.txt"
echo "oracle lines: $(wc -l < "$EVIDENCE/tui_slot_oracle.txt")"

"$TEST_SLA" --run-file "$CRATE/tests/tui_slot_harness.sla" \
  > "$EVIDENCE/tui_slot_sla_raw.txt" 2> "$EVIDENCE/tui_slot_sla_stderr.log"
SLA_RC=$?
echo "test_sla rc: $SLA_RC"
python3 - "$EVIDENCE/tui_slot_sla_raw.txt" "$EVIDENCE/tui_slot_sla.txt" <<'PY'
import sys
raw = open(sys.argv[1]).read()
lines = [l for l in raw.splitlines() if not l.startswith("warning:")]
body = "\n".join(lines)
if body.startswith("main exit "):
    body = body.split("\n", 1)[1] if "\n" in body else ""
if body.startswith("stdout: "):
    body = body[len("stdout: "):]
out = []
i = 0
while i < len(body):
    c = body[i]
    if c == "\\" and i + 1 < len(body):
        n = body[i + 1]
        if n == "n":
            out.append("\n"); i += 2; continue
        if n == "\\":
            out.append("\\"); i += 2; continue
        if n == '"':
            out.append('"'); i += 2; continue
    out.append(c); i += 1
text = "".join(out)
if not text.endswith("\n"):
    text += "\n"
open(sys.argv[2], "w").write(text)
PY
echo "sla lines: $(wc -l < "$EVIDENCE/tui_slot_sla.txt")"

ORACLE_LINES="$(wc -l < "$EVIDENCE/tui_slot_oracle.txt")"
SLA_LINES="$(wc -l < "$EVIDENCE/tui_slot_sla.txt")"
if [ "$SLA_RC" -ne 0 ]; then
  echo "FAIL tui_slot differential: test_sla rc=$SLA_RC" | tee "$EVIDENCE/tui_slot_verdict.txt"
  tail -20 "$EVIDENCE/tui_slot_sla_stderr.log"
  exit 1
fi
if diff -u "$EVIDENCE/tui_slot_oracle.txt" "$EVIDENCE/tui_slot_sla.txt" > "$EVIDENCE/tui_slot_diff.txt"; then
  echo "PASS tui_slot differential: $ORACLE_LINES lines, 0 diff" | tee "$EVIDENCE/tui_slot_verdict.txt"
else
  echo "FAIL tui_slot differential: oracle $ORACLE_LINES lines, sla $SLA_LINES lines" | tee "$EVIDENCE/tui_slot_verdict.txt"
  head -80 "$EVIDENCE/tui_slot_diff.txt"
  exit 1
fi
