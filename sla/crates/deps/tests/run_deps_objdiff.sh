#!/usr/bin/env bash
# deps object-mode differential: OCaml oracle vs SLA port,
# each against its own identical fixture tree (fix/ for the
# oracle, fixsla/ for the SLA binary) with tool dirs,
# ripgrep download layouts and state dirs; gate scenarios
# create tool files in their own tree. PATH and
# OPENCODE_RIPGREP_PATH point into each tree for the
# real-env cases; outputs normalized to /fix. Every step
# capped at 120s (user rule 2026-12-20).
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/deps"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-p-evidence}"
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

build_fixture() {
  local F="$1"
  mkdir -p "$F/bin1/git" "$F/bin2" "$F/gbin/ripgrep/16.0.0" "$F/gbin/ripgrep/15.1.0" \
    "$F/gbin/ripgrep/14.0.0" "$F/gbin2/ripgrep/16.0.0" "$F/empty" \
    "$F/bin3" "$F/bin4" "$F/bin5" "$F/bin6" "$F/bin8" \
    "$F/state2" "$F/state3" "$F/state4" "$F/state5" "$F/state6" "$F/state7" "$F/state8"
  for t in sqlite3 curl ffmpeg apt-get sudo; do echo x > "$F/bin1/$t"; chmod 755 "$F/bin1/$t"; done
  echo x > "$F/bin1/rg"; chmod 644 "$F/bin1/rg"
  for t in brew rg; do echo x > "$F/bin2/$t"; chmod 755 "$F/bin2/$t"; done
  echo x > "$F/gbin/zstd"; chmod 755 "$F/gbin/zstd"
  echo x > "$F/gbin/ripgrep/16.0.0/rg"; chmod 644 "$F/gbin/ripgrep/16.0.0/rg"
  echo x > "$F/gbin/ripgrep/15.1.0/rg"; chmod 755 "$F/gbin/ripgrep/15.1.0/rg"
  echo x > "$F/gbin/ripgrep/14.0.0/rg"; chmod 755 "$F/gbin/ripgrep/14.0.0/rg"
  echo x > "$F/gbin/ripgrep/rg"; chmod 755 "$F/gbin/ripgrep/rg"
  echo x > "$F/gbin2/ripgrep/16.0.0/rg"; chmod 755 "$F/gbin2/ripgrep/16.0.0/rg"
  for t in apt-get sudo; do echo x > "$F/bin3/$t"; chmod 755 "$F/bin3/$t"; done
  echo x > "$F/bin4/apt-get"; chmod 755 "$F/bin4/apt-get"
  for t in sqlite3 curl zstd gzip ffmpeg git openssl rg apt-get; do echo x > "$F/bin5/$t"; chmod 755 "$F/bin5/$t"; done
  for t in curl zstd gzip ffmpeg git openssl rg apt-get sudo; do echo x > "$F/bin6/$t"; chmod 755 "$F/bin6/$t"; done
  for t in apt-get sudo; do echo x > "$F/bin8/$t"; chmod 755 "$F/bin8/$t"; done
  printf '1\n' > "$F/state2/deps-checked"
}
build_fixture "$WORK/fix"
build_fixture "$WORK/fixsla"

step "build oracle"
cp "$REPO_ROOT/lib/which_util.ml" "$REPO_ROOT/lib/deps.ml" "$WORK/"
cp "$CRATE/tests/deps_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -I "$WORK" -o "$WORK/oracle" unix.cma \
  "$WORK/which_util.ml" "$WORK/deps.ml" "$WORK/deps_oracle.ml" \
  > "$EVIDENCE/deps_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/deps_oracle_build.log"; exit 1; }
timeout 120 env FIXDIR="$WORK/fix" PATH="$WORK/fix/bin1" OPENCODE_RIPGREP_PATH="$WORK/fix/bin2/rg" \
  "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/deps_ocaml.txt" 2> "$EVIDENCE/deps_oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/deps_oracle_err.log"; exit 1; }
sed -i "s|$WORK/fix|/fix|g" "$EVIDENCE/deps_ocaml.txt"
step "oracle lines: $(wc -l < "$EVIDENCE/deps_ocaml.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/deps_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/deps_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/deps_dump.err"; exit 1; }
python3 - "$WORK/unit.sa" "$WORK/runtime.sa" <<'PYEOF'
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
rkey=$(sha256sum "$WORK/runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/deps_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/deps_build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 env FIXDIR="$WORK/fixsla" PATH="$WORK/fixsla/bin1" OPENCODE_RIPGREP_PATH="$WORK/fixsla/bin2/rg" \
  "$WORK/unit.bin" > "$EVIDENCE/deps_sla_raw.txt" 2> "$EVIDENCE/deps_run.err") \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/deps_run.err"; exit 1; }
sed "s|$WORK/fixsla|/fix|g" "$EVIDENCE/deps_sla_raw.txt" > "$EVIDENCE/deps_sla.txt"
step "sla lines: $(wc -l < "$EVIDENCE/deps_sla.txt")"

if diff -u "$EVIDENCE/deps_ocaml.txt" "$EVIDENCE/deps_sla.txt" > "$EVIDENCE/deps_diff.txt"; then
  echo "PASS deps object-mode differential: $(wc -l < "$EVIDENCE/deps_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/deps_verdict.txt"
else
  echo "FAIL deps object-mode differential" | tee "$EVIDENCE/deps_verdict.txt"
  head -60 "$EVIDENCE/deps_diff.txt"
  exit 1
fi
step "done"
