#!/usr/bin/env bash
# Differential: OCaml oracle (real lib/background_jobs.ml +
# lib/json.ml) vs SLA harness via test_sla --run-file.
# The SLA harness runs in two halves (s01-s18, s19-s36) with the
# registry state dumped by part A and reconstructed by generated
# code in part B, so each test_sla run stays short.
# Canonical line comparison; PASS only on 0 diff.
set -u
cd "$(dirname "$0")/../../../.."
ROOT="$PWD"
TOOLCHAIN="${TOOLCHAIN:-$HOME/workspace/toolchain-ocaml-4.14.1}"
OCAMLC="${OCAMLC:-$TOOLCHAIN/root/usr/bin/ocamlc.opt}"
OCAMLLIB="${OCAMLLIB:-$TOOLCHAIN/root/usr/lib/ocaml}"
OCAMLRUN="${OCAMLRUN:-$TOOLCHAIN/root/usr/bin/ocamlrun}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs}"
export OCAMLLIB
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-port-o-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d /tmp/background_jobs-diff.XXXXXX)"
trap 'rm -rf "$WORK"' EXIT

# --- OCaml oracle arm ---
cp lib/json.ml "$WORK/json.ml"
cp lib/background_jobs.ml "$WORK/background_jobs.ml"
cp sla/crates/background_jobs/tests/background_jobs_oracle.ml "$WORK/oracle.ml"
(cd "$WORK" && "$OCAMLC" -thread -I "$OCAMLLIB" unix.cma threads.cma json.ml background_jobs.ml oracle.ml -o oracle 2> oracle_build.log) || {
  echo "ORACLE BUILD FAIL"; cat "$WORK/oracle_build.log"; exit 1; }
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/background_jobs_ocaml.txt" 2> "$EVIDENCE/background_jobs_oracle_stderr.txt" || {
  echo "ORACLE RUN FAIL"; cat "$EVIDENCE/background_jobs_oracle_stderr.txt"; exit 1; }

decode() {
python3 - "$1" "$2" <<'PY'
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
}

# --- SLA arm, part A (s01-s18 + state dump) ---
"$SLA_TEST_SLA" --run-file sla/crates/background_jobs/tests/background_jobs_harness_a.sla > "$EVIDENCE/background_jobs_sla_raw_a.txt" 2> "$EVIDENCE/background_jobs_sla_stderr.txt" || {
  echo "SLA RUN A FAIL rc=$?"; cat "$EVIDENCE/background_jobs_sla_stderr.txt"; exit 1; }
decode "$EVIDENCE/background_jobs_sla_raw_a.txt" "$EVIDENCE/background_jobs_sla_a_full.txt" || exit 1

# --- generate part B state constructor from the dump ---
python3 sla/crates/background_jobs/tests/bj_codegen.py \
  "$EVIDENCE/background_jobs_sla_a_full.txt" \
  "$EVIDENCE/background_jobs_sla_a.txt" \
  sla/crates/background_jobs/tests/background_jobs_harness_b.sla \
  "$WORK/background_jobs_harness_b_gen.sla" || { echo "CODEGEN FAIL"; exit 1; }
cp "$WORK/background_jobs_harness_b_gen.sla" "$EVIDENCE/background_jobs_harness_b_gen.sla"

# --- SLA arm, part B (s19-s36 from reconstructed state) ---
cp "$WORK/background_jobs_harness_b_gen.sla" sla/crates/background_jobs/tests/background_jobs_harness_b_gen.sla
"$SLA_TEST_SLA" --run-file sla/crates/background_jobs/tests/background_jobs_harness_b_gen.sla > "$EVIDENCE/background_jobs_sla_raw_b.txt" 2>> "$EVIDENCE/background_jobs_sla_stderr.txt" || {
  echo "SLA RUN B FAIL rc=$?"; cat "$EVIDENCE/background_jobs_sla_stderr.txt"; exit 1; }
decode "$EVIDENCE/background_jobs_sla_raw_b.txt" "$EVIDENCE/background_jobs_sla_b.txt" || exit 1

cat "$EVIDENCE/background_jobs_sla_a.txt" "$EVIDENCE/background_jobs_sla_b.txt" > "$EVIDENCE/background_jobs_sla.txt"
cat "$EVIDENCE/background_jobs_sla_raw_a.txt" "$EVIDENCE/background_jobs_sla_raw_b.txt" > "$EVIDENCE/background_jobs_sla_raw.txt"

if diff -u "$EVIDENCE/background_jobs_ocaml.txt" "$EVIDENCE/background_jobs_sla.txt" > "$EVIDENCE/background_jobs_diff.txt"; then
  echo "PASS background_jobs ($(wc -l < "$EVIDENCE/background_jobs_ocaml.txt") canonical lines)"
else
  echo "FAIL background_jobs"; head -80 "$EVIDENCE/background_jobs_diff.txt"; exit 1
fi
