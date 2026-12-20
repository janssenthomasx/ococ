#!/usr/bin/env bash
# Differential test for the jsonc_edit crate: OCaml oracle
# (verbatim lib/json.ml + lib/jsonc_edit.ml) vs the SLA port.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/jsonc_edit"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-sla-slice3-evidence/jsonc_edit}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
echo "jsonc_edit differential: workdir $WORK evidence $EVIDENCE"

cp "$REPO_ROOT/lib/json.ml" "$WORK/json.ml"
cp "$REPO_ROOT/lib/jsonc_edit.ml" "$WORK/jsonc_edit.ml"
cp "$CRATE/tests/jsonc_edit_oracle.ml" "$WORK/jsonc_edit_oracle.ml"
cd "$WORK"
OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  "$HOME_TC/bin/ocamlopt.opt" -I "$WORK" unix.cmxa -I +threads threads.cmxa \
  json.ml jsonc_edit.ml jsonc_edit_oracle.ml -o oracle \
  > "$EVIDENCE/jsonc_edit_oracle_build.log" 2>&1
if [ $? -ne 0 ]; then echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/jsonc_edit_oracle_build.log"; exit 1; fi
"$WORK/oracle" > "$EVIDENCE/jsonc_edit_oracle.txt"
echo "oracle lines: $(wc -l < "$EVIDENCE/jsonc_edit_oracle.txt")"

"$TEST_SLA" --run-file "$CRATE/tests/jsonc_edit_harness.sla" \
  > "$EVIDENCE/jsonc_edit_sla_raw.txt" 2> "$EVIDENCE/jsonc_edit_sla_stderr.log"
echo "test_sla rc: $?"
python3 - "$EVIDENCE/jsonc_edit_sla_raw.txt" "$EVIDENCE/jsonc_edit_sla.txt" <<'PY'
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
echo "sla lines: $(wc -l < "$EVIDENCE/jsonc_edit_sla.txt")"

if diff -u "$EVIDENCE/jsonc_edit_oracle.txt" "$EVIDENCE/jsonc_edit_sla.txt" > "$EVIDENCE/jsonc_edit_diff.txt"; then
  echo "PASS jsonc_edit differential: $(wc -l < "$EVIDENCE/jsonc_edit_oracle.txt") lines, 0 diff"
else
  echo "FAIL jsonc_edit differential:"; head -60 "$EVIDENCE/jsonc_edit_diff.txt"; exit 1
fi
