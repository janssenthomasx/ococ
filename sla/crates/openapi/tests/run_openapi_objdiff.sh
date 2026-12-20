#!/usr/bin/env bash
# openapi object-mode differential: OCaml oracle
# (lib/openapi.ml) vs SLA port compiled natively
# (dump-sa -> bear build-asm --object + generated runtime
# -> ld -> native run). Seconds-level route per user rule
# 2026-12-20: every step capped at 120s. Exit 0 iff the
# canonical outputs are identical.
#
# Oracle caliber: the JSON transforms are pure. The
# gzip/LZW/zip surface runs the real `gzip -dc`
# subprocess in the oracle (lib/openapi.ml gunzip_text)
# against the port's pure-SLA decompressor; both sides
# observe the same fixture environment: FIXDIR holds
# xdg-empty/ (no gzip in its opencode/bin), xdg-bin/
# (opencode/bin/gzip -> the system gzip), xdg-noexec/
# (non-executable file named gzip) and xdg-bindir/ (a
# directory named gzip). PATH / XDG_CACHE_HOME are set
# per case (oracle: Unix.putenv; harness: EnvPair list),
# HOME is $WORK/fix/home, and the base PATH is
# /usr/bin:/bin. No output line carries a fixture path,
# so no path normalization is needed. Dependency
# closure: lib/json.ml, lib/global_paths.ml,
# lib/which_util.ml, lib/openapi_snapshot.ml,
# lib/web_shell_snapshot.ml verbatim, plus the
# Provider_bedrock sha256 face extracted verbatim into
# tests/provider_bedrock.ml (the full module pulls the
# provider stack; sha256_hex is the only surface
# openapi.ml touches).
#
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/openapi"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-q-evidence/openapi}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlc.opt}"
OCAMLRUN="${OCAMLRUN:-$HOME_TC/bin/ocamlrun}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export OCAMLLIB="${OCAMLLIB:-$HOME_TC/lib/ocaml}"
export CAML_LD_LIBRARY_PATH="${CAML_LD_LIBRARY_PATH:-$OCAMLLIB/stublibs:$OCAMLLIB}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
# WORK lives under EVIDENCE, not /tmp: this environment
# reaps /tmp/tmp.* directories within seconds.
WORK="$EVIDENCE/work"
rm -rf "$WORK"
mkdir -p "$WORK"
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "fixtures"
FIXDIR="$WORK/fix"
mkdir -p "$FIXDIR/home" \
  "$FIXDIR/xdg-empty/opencode/bin" \
  "$FIXDIR/xdg-bin/opencode/bin" \
  "$FIXDIR/xdg-noexec/opencode/bin" \
  "$FIXDIR/xdg-bindir/opencode/bin/gzip"
SYS_GZIP="$(command -v gzip)"
ln -s "$SYS_GZIP" "$FIXDIR/xdg-bin/opencode/bin/gzip"
printf 'not a gzip binary\n' > "$FIXDIR/xdg-noexec/opencode/bin/gzip"
chmod 644 "$FIXDIR/xdg-noexec/opencode/bin/gzip"
export FIXDIR
export HOME="$FIXDIR/home"
export XDG_CACHE_HOME="$FIXDIR/xdg-empty"
export PATH="/usr/bin:/bin"

step "build oracle"
cp "$REPO_ROOT/lib/json.ml" "$REPO_ROOT/lib/global_paths.ml" \
   "$REPO_ROOT/lib/which_util.ml" "$REPO_ROOT/lib/openapi_snapshot.ml" \
   "$REPO_ROOT/lib/web_shell_snapshot.ml" "$REPO_ROOT/lib/openapi.ml" "$WORK/"
cp "$CRATE/tests/provider_bedrock.ml" "$CRATE/tests/openapi_oracle.ml" "$WORK/"
timeout 120 "$OCAMLC" -thread -I "$WORK" -o "$WORK/oracle" unix.cma threads.cma \
  "$WORK/json.ml" "$WORK/global_paths.ml" "$WORK/which_util.ml" \
  "$WORK/provider_bedrock.ml" "$WORK/openapi_snapshot.ml" \
  "$WORK/web_shell_snapshot.ml" "$WORK/openapi.ml" "$WORK/openapi_oracle.ml" \
  > "$EVIDENCE/oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/oracle_build.log"; exit 1; }
timeout 120 "$OCAMLRUN" "$WORK/oracle" > "$EVIDENCE/oracle.txt" 2> "$EVIDENCE/oracle_err.log" \
  || { echo "ORACLE RUN FAILED"; tail -20 "$EVIDENCE/oracle_err.log"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/oracle.txt")"

step "dump-sa"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/openapi_harness.sla" > "$WORK/unit.sa" 2> "$EVIDENCE/dump.err" \
  || { echo "DUMP FAILED"; tail -20 "$EVIDENCE/dump.err"; exit 1; }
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
  timeout 120 "$SA" build-asm "$WORK/runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime.err" \
    && sed -i 's/.equ SA_HEAP_BYTES, 268435456/.equ SA_HEAP_BYTES, 2000000000/' "$WORK/runtime.s" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -20 "$EVIDENCE/runtime.err"; exit 1; }
fi
step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/unit.sa" --object -o "$WORK/unit.s" 2> "$EVIDENCE/build.err" \
  || { echo "BUILD FAILED"; tail -20 "$EVIDENCE/build.err"; exit 1; }
as -o "$WORK/unit.o" "$WORK/unit.s" && ld -o "$WORK/unit.bin" "$WORK/unit.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(ulimit -s unlimited; timeout 120 "$WORK/unit.bin" > "$EVIDENCE/sla.txt" 2> "$EVIDENCE/run.err") \
  || { echo "RUN FAILED"; tail -20 "$EVIDENCE/run.err"; exit 1; }
step "sla lines: $(wc -l < "$EVIDENCE/sla.txt")"

if diff -u "$EVIDENCE/oracle.txt" "$EVIDENCE/sla.txt" > "$EVIDENCE/diff.txt"; then
  echo "PASS openapi object-mode differential: $(wc -l < "$EVIDENCE/oracle.txt") lines, 0 diff" | tee "$EVIDENCE/verdict.txt"
else
  echo "FAIL openapi object-mode differential" | tee "$EVIDENCE/verdict.txt"
  head -60 "$EVIDENCE/diff.txt"
  exit 1
fi
step "done"
