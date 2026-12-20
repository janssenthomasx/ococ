#!/usr/bin/env bash
# Differential run: OCaml Logging vs SLA logging.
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

cp lib/global_paths.ml lib/logging.ml sla/crates/logging/tests/logging_oracle.ml "$WORK/"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/global_paths.ml" "$WORK/logging.ml" "$WORK/logging_oracle.ml"

FIX="$WORK/fix"
mkdir -p "$FIX/home" "$FIX/trim_ocaml" "$FIX/trim_sla"
FIXDIR="$FIX" HOME="$FIX/home" "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/logging_ocaml.txt" 2> "$EVIDENCE/logging_ocaml_stderr.txt"

: > "$EVIDENCE/logging_sla.txt"
for part in p1 p2a p2b p2c p3a p3b p3c p3d; do
if [ -s "$EVIDENCE/logging_sla_${part}.txt" ]; then cat "$EVIDENCE/logging_sla_${part}.txt" >> "$EVIDENCE/logging_sla.txt"; continue; fi # SKIP_DONE
FIXDIR="$FIX" "$SLA_TEST_SLA" --run-file sla/crates/logging/tests/logging_harness_${part}.sla > "$EVIDENCE/logging_sla_raw_${part}.txt" 2> "$EVIDENCE/logging_sla_stderr_${part}.txt"
python3 - "$EVIDENCE/logging_sla_raw_${part}.txt" "$EVIDENCE/logging_sla_${part}.txt" <<'PY'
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
cat "$EVIDENCE/logging_sla_${part}.txt" >> "$EVIDENCE/logging_sla.txt"
done

status=0
sed -E 's|/tmp/tmp\.[A-Za-z0-9]+|FIXROOT|g' "$EVIDENCE/logging_ocaml.txt" > "$EVIDENCE/logging_ocaml_norm.txt"
sed -E 's|/tmp/tmp\.[A-Za-z0-9]+|FIXROOT|g' "$EVIDENCE/logging_sla.txt" > "$EVIDENCE/logging_sla_norm.txt"
if diff -u "$EVIDENCE/logging_ocaml_norm.txt" "$EVIDENCE/logging_sla_norm.txt" > "$EVIDENCE/logging_diff.txt"; then
  echo "logging differential: PASS ($(wc -l < "$EVIDENCE/logging_ocaml.txt") canonical lines, 0 diff)"
else
  echo "logging differential: FAIL"
  cat "$EVIDENCE/logging_diff.txt"
  status=1
fi
for f in "$FIX"/trim_ocaml/*; do
  name="$(basename "$f")"
  if [ -d "$f" ]; then
    # Lock entries are directories on both sides; cmp cannot
    # compare directories, so compare existence/type instead.
    if [ -d "$FIX/trim_sla/$name" ]; then
      echo "trim bytes[$name]: identical (directory)"
    else
      echo "trim bytes[$name]: DIFFER (directory missing on SLA side)"
      status=1
    fi
    continue
  fi
  if cmp -s "$f" "$FIX/trim_sla/$name"; then
    echo "trim bytes[$name]: identical"
  else
    echo "trim bytes[$name]: DIFFER"
    status=1
  fi
done
exit $status
