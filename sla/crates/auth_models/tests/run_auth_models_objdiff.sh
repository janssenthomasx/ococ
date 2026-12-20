#!/usr/bin/env bash
# auth_models object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object + runtime
# -> ld -> run). Seconds-level route; every step capped at 120s.
# Exit 0 iff canonical outputs are identical.
# The oracle compiles the real auth_models.ml + json.ml + fuzzy.ml
# + fuzzy_accents.ml; Credential and Tui_util are mechanically
# extracted from lib/ (same extraction as run_auth_models_diff.sh).
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/auth_models"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-k-evidence}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/auth_models.ml" "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/fuzzy.ml" \
   "$REPO_ROOT/lib/fuzzy_accents.ml" "$CRATE/tests/auth_models_oracle.ml" "$WORK/"
awk '/^let decode /,/^let replacement/' "$REPO_ROOT/lib/tui_util.ml" | sed '$d' > "$WORK/tui_util.ml"
{
  sed -n '/^type metadata/,/^$/p' "$REPO_ROOT/lib/credential.ml"
  sed -n '/^type value =/,/^type info/p' "$REPO_ROOT/lib/credential.ml" | sed '$d'
  sed -n '/^let method_name/,/^$/p' "$REPO_ROOT/lib/credential.ml"
  sed -n '/^type stored/,/^let create_store/p' "$REPO_ROOT/lib/credential.ml" | sed '$d'
  sed -n '/^let sorted rows/,/^let get store/p' "$REPO_ROOT/lib/credential.ml" | sed '$d'
} > "$WORK/credential.ml"
(cd "$WORK" && timeout 120 "$OCAMLC" -thread -I "$WORK" -o oracle unix.cma threads.cma \
  json.ml tui_util.ml fuzzy_accents.ml fuzzy.ml credential.ml auth_models.ml auth_models_oracle.ml) \
  > "$EVIDENCE/auth_models_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/auth_models_oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/auth_models_ocaml.txt" 2> "$EVIDENCE/auth_models_exn_evidence.txt" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/auth_models_exn_evidence.txt"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/auth_models_ocaml.txt")"

step "dump-sa harness"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/auth_models_harness.sla" > "$WORK/auth_models.sa" 2> "$EVIDENCE/auth_models_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/auth_models_dump.err"; exit 1; }

python3 - "$WORK/auth_models.sa" "$WORK/auth_models_runtime.sa" <<'PY'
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
PY
rkey=$(sha256sum "$WORK/auth_models_runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/auth_models_runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi

step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/auth_models.sa" --object -o "$WORK/auth_models.s" 2> "$EVIDENCE/auth_models_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/auth_models_build.err"; exit 1; }
as -o "$WORK/auth_models.o" "$WORK/auth_models.s" && ld -o "$WORK/auth_models.bin" "$WORK/auth_models.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }

step "native run"
timeout 120 "$WORK/auth_models.bin" > "$EVIDENCE/auth_models_sla.txt" 2> "$EVIDENCE/auth_models_run.err" \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/auth_models_run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/auth_models_sla.txt")"

if diff -u "$EVIDENCE/auth_models_ocaml.txt" "$EVIDENCE/auth_models_sla.txt" > "$EVIDENCE/auth_models_diff.txt"; then
  echo "PASS auth_models object-mode differential: $(wc -l < "$EVIDENCE/auth_models_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/auth_models_verdict.txt"
else
  echo "FAIL auth_models object-mode differential" | tee "$EVIDENCE/auth_models_verdict.txt"
  head -40 "$EVIDENCE/auth_models_diff.txt"
  exit 1
fi
step "done"
