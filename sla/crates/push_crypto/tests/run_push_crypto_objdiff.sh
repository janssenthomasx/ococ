#!/usr/bin/env bash
# push_crypto object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object + runtime
# -> ld -> run). Seconds-level route; every step capped at 120s.
# Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/push_crypto"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-i-evidence-obj}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$CRATE/tests/push_crypto_oracle.ml" "$WORK/"
(cd "$WORK" && OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLC" -I "$WORK" -o oracle unix.cma push_crypto_oracle.ml) \
  > "$EVIDENCE/push_crypto_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/push_crypto_oracle_build.log"; exit 1; }
FIX="$EVIDENCE/fix"
rm -rf "$FIX"
mkdir -p "$FIX"
FIXDIR="$FIX" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" timeout 120 "$OCAMLRUN" "$WORK/oracle" \
  > "$EVIDENCE/push_crypto_ocaml.txt" 2> "$EVIDENCE/push_crypto_ocaml_stderr.txt" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/push_crypto_ocaml_stderr.txt"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/push_crypto_ocaml.txt")"

: > "$EVIDENCE/push_crypto_sla.txt"
for part in p1 p2 p3 p4; do
  step "part $part dump-sa"
  timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/push_crypto_harness_${part}.sla" > "$WORK/pc_${part}.sa" 2> "$EVIDENCE/push_crypto_dump_${part}.err" \
    || { echo "DUMP FAILED $part"; tail -5 "$EVIDENCE/push_crypto_dump_${part}.err"; exit 1; }
  python3 - "$WORK/pc_${part}.sa" "$WORK/pc_${part}_runtime.sa" <<'PY'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature",
       f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PY
  rkey=$(sha256sum "$WORK/pc_${part}_runtime.sa" | cut -c1-16)
  if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
    step "part $part build runtime $rkey"
    timeout 120 "$SA" build-asm "$WORK/pc_${part}_runtime.sa" --runtime -o "$WORK/runtime_${part}.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
      && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime_${part}.s" \
      || { echo "RUNTIME BUILD FAILED $part"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
  fi
  step "part $part build-asm --object"
  timeout 120 "$SA" build-asm "$WORK/pc_${part}.sa" --object -o "$WORK/pc_${part}.s" 2> "$EVIDENCE/push_crypto_build_${part}.err" \
    || { echo "BUILD FAILED $part"; tail -8 "$EVIDENCE/push_crypto_build_${part}.err"; exit 1; }
  as -o "$WORK/pc_${part}.o" "$WORK/pc_${part}.s" && ld -o "$WORK/pc_${part}.bin" "$WORK/pc_${part}.o" "$EVIDENCE/runtime_${rkey}.o" \
    || { echo "LINK FAILED $part"; exit 1; }
  step "part $part native run"
  FIXDIR="$FIX" timeout 120 "$WORK/pc_${part}.bin" >> "$EVIDENCE/push_crypto_sla.txt" 2> "$EVIDENCE/push_crypto_run_${part}.err" \
    || { echo "RUN FAILED $part"; tail -5 "$EVIDENCE/push_crypto_run_${part}.err"; exit 1; }
done
step "sla lines: $(wc -l < "$EVIDENCE/push_crypto_sla.txt")"

if diff -u "$EVIDENCE/push_crypto_ocaml.txt" "$EVIDENCE/push_crypto_sla.txt" > "$EVIDENCE/push_crypto_diff.txt"; then
  echo "PASS push_crypto object-mode differential: $(wc -l < "$EVIDENCE/push_crypto_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/push_crypto_verdict.txt"
else
  echo "FAIL push_crypto object-mode differential" | tee "$EVIDENCE/push_crypto_verdict.txt"
  head -40 "$EVIDENCE/push_crypto_diff.txt"
  exit 1
fi
step "done"
