#!/usr/bin/env bash
# Differential run: OCaml original (lib/x25519.ml) vs SLA port,
# plus RFC 7748 known-answer checks on both outputs.
set -euo pipefail
cd "$(dirname "$0")/../../../.."
OCAMLC="${OCAMLC:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlc.opt}"
export OCAMLLIB="${OCAMLLIB:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
OCAMLRUN="${OCAMLRUN:-$HOME/workspace/toolchain-ocaml-4.14.1/root/usr/bin/ocamlrun}"
SLA_TEST_SLA="${SLA_TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/ocaml-sci-sla-59527-s4b3clean/_build/default/test/test_sla.exe}"
EVIDENCE="${EVIDENCE:-/tmp/ococ-sla-evidence}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cp lib/x25519.ml "$WORK/"
cp sla/crates/x25519/tests/x25519_oracle.ml "$WORK/"
"$OCAMLC" -I "$WORK" -o "$WORK/oracle" "$WORK/x25519.ml" "$WORK/x25519_oracle.ml"
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/x25519_ocaml.txt"

# The SLA side runs as five segment harnesses in parallel: a single
# interpreted scalar multiplication costs over 100s of CPU under
# contention, so the monolithic harness (17 multiplications) would
# take hours of wall clock. Segments print disjoint line groups of
# the original harness in the same order; concatenation reproduces
# the monolithic output exactly.
pids=()
for s in 0 1 2 3 4; do
  raw="$EVIDENCE/x25519_sla_raw_s${s}.txt"
  if [ -s "$raw" ] && grep -q "main exit 0" "$raw"; then
    echo "segment $s cached" >> "$EVIDENCE/x25519_sections.log"
    continue
  fi
  "$SLA_TEST_SLA" --run-file "sla/crates/x25519/tests/x25519_harness_s${s}.sla" \
    > "$raw" 2> "$EVIDENCE/x25519_sla_stderr_s${s}.txt" &
  pids+=($!)
done
seg_rc=0
for p in "${pids[@]}"; do wait "$p" || seg_rc=1; done
[ "$seg_rc" -eq 0 ] || { echo "x25519 segment run failed"; exit 1; }
: > "$EVIDENCE/x25519_sla.txt"
for s in 0 1 2 3 4; do
python3 - "$EVIDENCE/x25519_sla_raw_s${s}.txt" "$EVIDENCE/x25519_sla_s${s}.txt" <<'PY'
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
cat "$EVIDENCE/x25519_sla_s${s}.txt" >> "$EVIDENCE/x25519_sla.txt"
done

# RFC 7748 known answers (verified against OpenSSL 3.0.13
# pkeyutl X25519 on 2026-12-19).
check_rfc() {
  local file="$1"
  grep -qx "rfc_alice_pub 8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a" "$file"
  grep -qx "rfc_v1 c3da55379de9c6908e94ea4df28d084f32eccf03491c71f754b4075577a28552" "$file"
  grep -qx "rfc_iter1 422c8e7a6227d7bca1350b3e2bb7279f7897b87bb6854b783c60e80311ae3079" "$file"
}
check_rfc "$EVIDENCE/x25519_ocaml.txt"
check_rfc "$EVIDENCE/x25519_sla.txt"

if diff -u "$EVIDENCE/x25519_ocaml.txt" "$EVIDENCE/x25519_sla.txt" > "$EVIDENCE/x25519_diff.txt"; then
  echo "x25519 differential: PASS ($(wc -l < "$EVIDENCE/x25519_ocaml.txt") canonical lines, 0 diff; RFC 7748 vectors OK)"
else
  echo "x25519 differential: FAIL"
  cat "$EVIDENCE/x25519_diff.txt"
  exit 1
fi
