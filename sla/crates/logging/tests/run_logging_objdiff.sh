#!/usr/bin/env bash
# logging object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object + runtime
# -> ld -> run). Seconds-level route; every step capped at 120s.
# Exit 0 iff canonical outputs are identical and trim bytes match.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/logging"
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
cp "$REPO_ROOT/lib/global_paths.ml" "$REPO_ROOT/lib/logging.ml" "$CRATE/tests/logging_oracle.ml" "$WORK/"
(cd "$WORK" && OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLC" -thread -I "$WORK" -o oracle unix.cma threads.cma global_paths.ml logging.ml logging_oracle.ml) \
  > "$EVIDENCE/logging_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/logging_oracle_build.log"; exit 1; }

FIX="$EVIDENCE/fix"
rm -rf "$FIX"
mkdir -p "$FIX/home" "$FIX/trim_ocaml" "$FIX/trim_sla"
FIXDIR="$FIX" HOME="$FIX/home" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/logging_ocaml.txt" 2> "$EVIDENCE/logging_ocaml_stderr.txt" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/logging_ocaml_stderr.txt"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/logging_ocaml.txt")"

: > "$EVIDENCE/logging_sla.txt"
for part in p1 p2a p2b p2c p3a p3b p3c p3d; do
  step "part $part dump-sa"
  timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/logging_harness_${part}.sla" > "$WORK/lg_${part}.sa" 2> "$EVIDENCE/logging_dump_${part}.err" \
    || { echo "DUMP FAILED $part"; tail -5 "$EVIDENCE/logging_dump_${part}.err"; exit 1; }
  python3 - "$WORK/lg_${part}.sa" "$WORK/lg_${part}_runtime.sa" <<'PY'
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
  rkey=$(sha256sum "$WORK/lg_${part}_runtime.sa" | cut -c1-16)
  if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
    step "part $part build runtime $rkey"
    timeout 120 "$SA" build-asm "$WORK/lg_${part}_runtime.sa" --runtime -o "$WORK/runtime_${part}.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
      && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime_${part}.s" \
      || { echo "RUNTIME BUILD FAILED $part"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
  fi
  step "part $part build-asm --object"
  timeout 120 "$SA" build-asm "$WORK/lg_${part}.sa" --object -o "$WORK/lg_${part}.s" 2> "$EVIDENCE/logging_build_${part}.err" \
    || { echo "BUILD FAILED $part"; tail -8 "$EVIDENCE/logging_build_${part}.err"; exit 1; }
  as -o "$WORK/lg_${part}.o" "$WORK/lg_${part}.s" && ld -o "$WORK/lg_${part}.bin" "$WORK/lg_${part}.o" "$EVIDENCE/runtime_${rkey}.o" \
    || { echo "LINK FAILED $part"; exit 1; }
  step "part $part native run"
  FIXDIR="$FIX" HOME="$FIX/home" timeout 120 "$WORK/lg_${part}.bin" >> "$EVIDENCE/logging_sla.txt" 2> "$EVIDENCE/logging_run_${part}.err" \
    || { echo "RUN FAILED $part"; tail -5 "$EVIDENCE/logging_run_${part}.err"; exit 1; }
done
step "sla lines: $(wc -l < "$EVIDENCE/logging_sla.txt")"

status=0
sed -E 's|/tmp/tmp\.[A-Za-z0-9]+|FIXROOT|g' "$EVIDENCE/logging_ocaml.txt" > "$EVIDENCE/logging_ocaml_norm.txt"
sed -E 's|/tmp/tmp\.[A-Za-z0-9]+|FIXROOT|g' "$EVIDENCE/logging_sla.txt" > "$EVIDENCE/logging_sla_norm.txt"
if diff -u "$EVIDENCE/logging_ocaml_norm.txt" "$EVIDENCE/logging_sla_norm.txt" > "$EVIDENCE/logging_diff.txt"; then
  echo "PASS logging object-mode differential: $(wc -l < "$EVIDENCE/logging_ocaml.txt") canonical lines, 0 diff" | tee "$EVIDENCE/logging_verdict.txt"
else
  echo "FAIL logging object-mode differential" | tee "$EVIDENCE/logging_verdict.txt"
  head -40 "$EVIDENCE/logging_diff.txt"
  status=1
fi
for f in "$FIX"/trim_ocaml/*; do
  name="$(basename "$f")"
  if [ -d "$f" ]; then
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
step "done"
exit $status
