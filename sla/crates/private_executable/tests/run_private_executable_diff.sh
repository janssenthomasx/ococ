#!/usr/bin/env bash
# Differential run: OCaml original (lib/private_executable.ml) vs
# SLA port (sla/crates/private_executable/src/private_executable.sla).
# Both sides run the same filesystem scenarios in their own
# scratch root; outputs are root-normalized, and the runner
# appends a tree/mode/sha256 listing of each scratch root.
# The oracle's Provider_bedrock face is the mechanical extract
# in sla/crates/server_auth/tests/provider_bedrock.ml (lines
# 47-186 of lib/provider_bedrock.ml), the same extract the
# server_auth differential uses.
# Env: OCAMLC, SLA_TEST_SLA, EVIDENCE (see run_model_ref_diff.sh).
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

OROOT="$WORK/pe-ocaml"
SROOT="$WORK/pe-sla"
mkdir -p "$OROOT" "$SROOT"

cp lib/private_executable.ml sla/crates/server_auth/tests/provider_bedrock.ml "$WORK/"
sed "s|__ROOT__|$OROOT|g" sla/crates/private_executable/tests/private_executable_oracle.ml > "$WORK/private_executable_oracle.ml"
"$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/provider_bedrock.ml" "$WORK/private_executable.ml" "$WORK/private_executable_oracle.ml"
"$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun" "$WORK/oracle" > "$EVIDENCE/private_executable_ocaml_raw.txt" 2> "$EVIDENCE/private_executable_exn_evidence.txt"

sed -e "s|__ROOT__|$SROOT|g" -e "s|@import \"../src/private_executable.sla\"|@import \"$PWD/sla/crates/private_executable/src/private_executable.sla\"|" sla/crates/private_executable/tests/private_executable_harness.sla > "$WORK/private_executable_harness.sla"
"$SLA_TEST_SLA" --run-file "$WORK/private_executable_harness.sla" > "$EVIDENCE/private_executable_sla_raw.txt" 2> "$EVIDENCE/private_executable_sla_stderr.txt"
python3 - "$EVIDENCE/private_executable_sla_raw.txt" "$EVIDENCE/private_executable_sla_decoded.txt" <<'PY'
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

listing() {
  local base="$1"
  (cd "$WORK" && find "$(basename "$base")"* -printf '%y %m %p\n' 2>/dev/null | sort -k3 \
    | sed "s|$(basename "$base")|<ROOT>|g")
  (cd "$WORK" && find "$(basename "$base")"* -type f -exec sha256sum {} + 2>/dev/null \
    | sed "s|$(basename "$base")|<ROOT>|g" | sort -k2)
}

sed "s|$OROOT|<ROOT>|g" "$EVIDENCE/private_executable_ocaml_raw.txt" > "$EVIDENCE/private_executable_ocaml.txt"
sed "s|$SROOT|<ROOT>|g" "$EVIDENCE/private_executable_sla_decoded.txt" > "$EVIDENCE/private_executable_sla.txt"
listing "$OROOT" >> "$EVIDENCE/private_executable_ocaml.txt"
listing "$SROOT" >> "$EVIDENCE/private_executable_sla.txt"

if diff -u "$EVIDENCE/private_executable_ocaml.txt" "$EVIDENCE/private_executable_sla.txt" > "$EVIDENCE/private_executable_diff.txt"; then
  echo "private_executable differential: PASS ($(wc -l < "$EVIDENCE/private_executable_ocaml.txt") canonical lines, 0 diff)"
else
  echo "private_executable differential: FAIL"
  cat "$EVIDENCE/private_executable_diff.txt"
  exit 1
fi
