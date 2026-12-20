#!/usr/bin/env bash
# reference object-mode differential: OCaml oracle vs SLA port compiled
# natively (dump-sa -> bear build-asm --object + runtime -> ld -> run).
# Seconds-level route per user rule 2026-12-20: every step capped
# at 120s; a step with no progress in 120s is killed and diagnosed.
# Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/reference"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-l-evidence}"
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
cp "$CRATE/tests/oracle/"*.ml "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma "$WORK/json.ml" "$WORK/repository.ml" "$WORK/plugin_transform.ml" "$WORK/reference.ml" "$WORK/main.ml" > "$EVIDENCE/reference_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/reference_oracle_build.log"; exit 1; }
"$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/reference_ocaml.txt" 2> "$EVIDENCE/reference_exn_evidence.txt"
step "oracle lines: $(wc -l < "$EVIDENCE/reference_ocaml.txt")"

obj_run() {
  # $1 = harness file name under tests/, $2 = output txt, $3 = tag
  local harness="$1" out="$2" tag="$3"
  step "dump-sa $tag"
  timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/$harness" > "$WORK/$tag.sa" 2> "$EVIDENCE/reference_obj_${tag}_dump.err" \
    || { echo "DUMP FAILED $tag"; tail -5 "$EVIDENCE/reference_obj_${tag}_dump.err"; return 1; }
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
  timeout 120 "$SA" build-asm "$WORK/$tag.sa" --object -o "$WORK/$tag.s" 2> "$EVIDENCE/reference_obj_${tag}_build.err" \
    || { echo "BUILD FAILED $tag"; tail -8 "$EVIDENCE/reference_obj_${tag}_build.err"; return 1; }
  as -o "$WORK/$tag.o" "$WORK/$tag.s" && ld -o "$WORK/$tag.bin" "$WORK/$tag.o" "$EVIDENCE/runtime_${rkey}.o" \
    || { echo "LINK FAILED $tag"; return 1; }
  step "native run $tag"
  timeout 120 "$WORK/$tag.bin" > "$out" 2> "$EVIDENCE/reference_obj_${tag}_run.err" \
    || { echo "RUN FAILED $tag"; tail -5 "$EVIDENCE/reference_obj_${tag}_run.err"; return 1; }
}

obj_run reference_harness_parse.sla "$WORK/parse.txt" ref_parse || exit 1
obj_run reference_harness_misc.sla "$WORK/misc.txt" ref_misc || exit 1
obj_run reference_harness_svc_a.sla "$WORK/svc_a.txt" ref_svc_a || exit 1
obj_run reference_harness_svc_b.sla "$WORK/svc_b.txt" ref_svc_b || exit 1
cat "$WORK/parse.txt" "$WORK/misc.txt" "$WORK/svc_a.txt" "$WORK/svc_b.txt" > "$EVIDENCE/reference_sla.txt"
step "sla lines: $(wc -l < "$EVIDENCE/reference_sla.txt")"

if diff -u "$EVIDENCE/reference_ocaml.txt" "$EVIDENCE/reference_sla.txt" > "$EVIDENCE/reference_diff.txt"; then
  echo "PASS reference object-mode differential: $(wc -l < "$EVIDENCE/reference_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/reference_verdict.txt"
else
  echo "FAIL reference object-mode differential" | tee "$EVIDENCE/reference_verdict.txt"
  head -40 "$EVIDENCE/reference_diff.txt"
  exit 1
fi
step "done"
