#!/usr/bin/env bash
# flag_service object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object + runtime
# -> ld -> run). Seconds-level route; every step capped at 120s.
# Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/flag_service"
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
cp "$REPO_ROOT/lib/json.ml" "$CRATE/tests/flag_service_oracle.ml" "$WORK/"
(cd "$WORK" && OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLC" -thread -I "$WORK" -o oracle unix.cma threads.cma json.ml flag_service_oracle.ml) \
  > "$EVIDENCE/flag_service_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/flag_service_oracle_build.log"; exit 1; }
CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" timeout 120 "$OCAMLRUN" "$WORK/oracle" \
  > "$EVIDENCE/flag_service_ocaml.txt" 2> "$EVIDENCE/flag_service_ocaml_stderr.txt" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/flag_service_ocaml_stderr.txt"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/flag_service_ocaml.txt")"

: > "$EVIDENCE/flag_service_sla.txt"
for part in p1 p2 p3 p4 p5; do
  step "part $part dump-sa"
  timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/flag_service_harness_${part}.sla" > "$WORK/fs_${part}.sa" 2> "$EVIDENCE/flag_service_dump_${part}.err" \
    || { echo "DUMP FAILED $part"; tail -5 "$EVIDENCE/flag_service_dump_${part}.err"; exit 1; }
  python3 - "$WORK/fs_${part}.sa" "$WORK/fs_${part}_runtime.sa" <<'PY'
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
  rkey=$(sha256sum "$WORK/fs_${part}_runtime.sa" | cut -c1-16)
  if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
    step "part $part build runtime $rkey"
    timeout 120 "$SA" build-asm "$WORK/fs_${part}_runtime.sa" --runtime -o "$WORK/runtime_${part}.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
      && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime_${part}.s" \
      || { echo "RUNTIME BUILD FAILED $part"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
  fi
  step "part $part build-asm --object"
  timeout 120 "$SA" build-asm "$WORK/fs_${part}.sa" --object -o "$WORK/fs_${part}.s" 2> "$EVIDENCE/flag_service_build_${part}.err" \
    || { echo "BUILD FAILED $part"; tail -8 "$EVIDENCE/flag_service_build_${part}.err"; exit 1; }
  as -o "$WORK/fs_${part}.o" "$WORK/fs_${part}.s" && ld -o "$WORK/fs_${part}.bin" "$WORK/fs_${part}.o" "$EVIDENCE/runtime_${rkey}.o" \
    || { echo "LINK FAILED $part"; exit 1; }
  step "part $part native run"
  timeout 120 "$WORK/fs_${part}.bin" >> "$EVIDENCE/flag_service_sla.txt" 2> "$EVIDENCE/flag_service_run_${part}.err" \
    || { echo "RUN FAILED $part"; tail -5 "$EVIDENCE/flag_service_run_${part}.err"; exit 1; }
done
step "sla lines: $(wc -l < "$EVIDENCE/flag_service_sla.txt")"

if diff -u "$EVIDENCE/flag_service_ocaml.txt" "$EVIDENCE/flag_service_sla.txt" > "$EVIDENCE/flag_service_diff.txt"; then
  echo "PASS flag_service object-mode differential: $(wc -l < "$EVIDENCE/flag_service_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/flag_service_verdict.txt"
else
  echo "FAIL flag_service object-mode differential" | tee "$EVIDENCE/flag_service_verdict.txt"
  head -40 "$EVIDENCE/flag_service_diff.txt"
  exit 1
fi
step "done"
