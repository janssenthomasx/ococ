#!/usr/bin/env bash
# machine_iroh object-mode differential: OCaml oracle vs SLA port compiled
# natively (dump-sa -> bear build-asm --object + runtime -> ld -> run).
# Seconds-level route per user rule 2026-12-20: every step capped
# at 120s. Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/machine_iroh"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-t-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$WORK/"
cp "$CRATE/tests/machine_link_stub.ml" "$WORK/machine_link.ml"
cp "$REPO_ROOT/lib/machine_iroh.ml" "$WORK/"
cp "$CRATE/tests/machine_iroh_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/machine_link.ml" "$WORK/machine_iroh.ml" "$WORK/machine_iroh_oracle.ml" > "$EVIDENCE/machine_iroh_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/machine_iroh_oracle_build.log"; exit 1; }
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/machine_iroh_ocaml.txt"
step "oracle lines: $(wc -l < "$EVIDENCE/machine_iroh_ocaml.txt")"

obj_run() {
  local harness="$1" out="$2" tag="$3"
  step "dump-sa $tag"
  timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/$harness" > "$WORK/$tag.sa" 2> "$EVIDENCE/machine_iroh_obj_${tag}_dump.err" \
    || { echo "DUMP FAILED $tag"; tail -5 "$EVIDENCE/machine_iroh_obj_${tag}_dump.err"; return 1; }
  python3 - "$WORK/$tag.sa" "$WORK/${tag}_runtime.sa" <<'PYEOF'
import re, sys
src = open(sys.argv[1]).read()
externs, seen = [], set()
for line in src.splitlines():
    if line.startswith("@extern "):
        name = line.split("(")[0].split()[-1]
        if name not in seen: seen.add(name); externs.append(line)
m = re.search(r"@main\(\)\s*->\s*(\w+)", src)
sig = m.group(1) if m else "void"
out = ["// generated: runtime externs + main real signature (73097)",
       f"@extern main() -> {sig}"] + externs
open(sys.argv[2], "w").write("\n".join(out) + "\n")
PYEOF
  local rkey
  rkey=$(sha256sum "$WORK/${tag}_runtime.sa" | cut -c1-16)
  if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
    step "build runtime $rkey"
    timeout 120 "$SA" build-asm "$WORK/${tag}_runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
      && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
      || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; return 1; }
  fi
  step "build-asm --object $tag"
  timeout 120 "$SA" build-asm "$WORK/$tag.sa" --object -o "$WORK/$tag.s" 2> "$EVIDENCE/machine_iroh_obj_${tag}_build.err" \
    || { echo "BUILD FAILED $tag"; tail -8 "$EVIDENCE/machine_iroh_obj_${tag}_build.err"; return 1; }
  as -o "$WORK/$tag.o" "$WORK/$tag.s" && ld -o "$WORK/$tag.bin" "$WORK/$tag.o" "$EVIDENCE/runtime_${rkey}.o" \
    || { echo "LINK FAILED $tag"; return 1; }
  step "native run $tag"
  timeout 120 "$WORK/$tag.bin" > "$out" 2> "$EVIDENCE/machine_iroh_obj_${tag}_run.err" \
    || { echo "RUN FAILED $tag"; tail -5 "$EVIDENCE/machine_iroh_obj_${tag}_run.err"; return 1; }
}

obj_run machine_iroh_harness.sla "$EVIDENCE/machine_iroh_sla.txt" machine_iroh || exit 1
step "sla lines: $(wc -l < "$EVIDENCE/machine_iroh_sla.txt")"

if diff -u "$EVIDENCE/machine_iroh_ocaml.txt" "$EVIDENCE/machine_iroh_sla.txt" > "$EVIDENCE/machine_iroh_diff.txt"; then
  echo "PASS machine_iroh object-mode differential: $(wc -l < "$EVIDENCE/machine_iroh_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/machine_iroh_verdict.txt"
else
  echo "FAIL machine_iroh object-mode differential" | tee "$EVIDENCE/machine_iroh_verdict.txt"
  head -40 "$EVIDENCE/machine_iroh_diff.txt"
  exit 1
fi
step "done"
