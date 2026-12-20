#!/usr/bin/env bash
# Differential run: OCaml original (lib/auth_models.ml) vs SLA port
# (sla/crates/auth_models/src/auth_models.sla). Exit 0 iff canonical
# outputs are identical.
# The oracle compiles the real auth_models.ml + json.ml + fuzzy.ml
# + fuzzy_accents.ml. Credential and Tui_util are mechanically
# extracted from lib/credential.ml / lib/tui_util.ml (the exact
# types and functions auth_models/fuzzy use: Credential.value/
# entry/stored/store/method_name/sorted/all/list and
# Tui_util.decode), because the full modules pull the whole
# message/event graph. Env: OCAMLC, SLA_TEST_SLA, EVIDENCE.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs:$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/auth_models.ml lib/json.ml lib/fuzzy.ml lib/fuzzy_accents.ml \
  sla/crates/auth_models/tests/auth_models_oracle.ml "$WORK/"

# Extract Tui_util.decode verbatim (lib/tui_util.ml lines from
# "let decode" to the blank line before "let replacement").
awk '/^let decode /,/^let replacement/' lib/tui_util.ml | sed '$d' > "$WORK/tui_util.ml"

# Extract the Credential surface auth_models uses, verbatim:
# type metadata, type value/entry, method_name, type
# stored/store, sorted/all/list.
{
  sed -n '/^type metadata/,/^$/p' lib/credential.ml
  sed -n '/^type value =/,/^type info/p' lib/credential.ml | sed '$d'
  sed -n '/^let method_name/,/^$/p' lib/credential.ml
  sed -n '/^type stored/,/^let create_store/p' lib/credential.ml | sed '$d'
  sed -n '/^let sorted rows/,/^let get store/p' lib/credential.ml | sed '$d'
} > "$WORK/credential.ml"

"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/tui_util.ml" "$WORK/fuzzy_accents.ml" \
  "$WORK/fuzzy.ml" "$WORK/credential.ml" "$WORK/auth_models.ml" \
  "$WORK/auth_models_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/auth_models_ocaml.txt" 2> "$EVIDENCE/auth_models_exn_evidence.txt"

"$SLA_TEST_SLA" --run-file sla/crates/auth_models/tests/auth_models_harness.sla > "$EVIDENCE/auth_models_sla_raw.txt" 2> "$EVIDENCE/auth_models_sla_stderr.txt"
python3 - "$EVIDENCE/auth_models_sla_raw.txt" "$EVIDENCE/auth_models_sla.txt" <<'PY'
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

if diff -u "$EVIDENCE/auth_models_ocaml.txt" "$EVIDENCE/auth_models_sla.txt" > "$EVIDENCE/auth_models_diff.txt"; then
  echo "auth_models differential: PASS ($(wc -l < "$EVIDENCE/auth_models_ocaml.txt") canonical lines, 0 diff)"
else
  echo "auth_models differential: FAIL"
  cat "$EVIDENCE/auth_models_diff.txt"
  exit 1
fi
