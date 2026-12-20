#!/usr/bin/env bash
# config_discovery object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object + runtime
# -> ld -> run). Seconds-level route; every step capped at 120s.
# Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/config_discovery"
EVIDENCE="${EVIDENCE:-$HOME/workspace/goals/goal/hidden_files/ococ-port-i-evidence-obj}"
HOME_TC="$HOME/workspace/toolchain-ocaml-4.14.1/root/usr"
OCAMLC="${OCAMLC:-$HOME_TC/bin/ocamlopt.opt}"
TEST_SLA="${TEST_SLA:-$HOME/workspace/goals/goal/hidden_files/sla-frontend-03c8688/_build/default/test/test_sla.exe}"
SA="${SA:-$HOME/workspace/goals/goal/hidden_files/bear-bin-6cc121b/_build/default/bin/main.exe}"
export SA_STD_PATH="${SA_STD_PATH:-$HOME/workspace/goals/goal/hidden_files/hark-3heads-20261216/sci-local}"
mkdir -p "$EVIDENCE"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
t0=$(date +%s)
step() { echo "[$(date +%T)] $1 (elapsed $(( $(date +%s) - t0 ))s)"; }

step "build oracle"
cp "$REPO_ROOT/lib/global_paths.ml" "$REPO_ROOT/lib/config_discovery.ml" "$CRATE/tests/config_discovery_oracle.ml" "$WORK/"
(cd "$WORK" && OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLC" -I "$WORK" unix.cmxa global_paths.ml config_discovery.ml config_discovery_oracle.ml -o oracle) \
  > "$EVIDENCE/config_discovery_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/config_discovery_oracle_build.log"; exit 1; }

step "fixture"
FIX="$EVIDENCE/fix"
rm -rf "$FIX"
mkdir -p "$FIX/home/.config/opencode" "$FIX/home/.claude" "$FIX/home/.agents"
mkdir -p "$FIX/proj/a/b/c" "$FIX/proj/.opencode" "$FIX/proj/.claude" "$FIX/proj/a/.agents" "$FIX/elsewhere/opencode-dir"
touch "$FIX/proj/a/.opencode" "$FIX/proj/a/opencode.json" "$FIX/proj/opencode.jsonc" "$FIX/home/.config/opencode/opencode.json"
ln -s "$FIX/proj/a" "$FIX/proj/linkdir"
ln -s "$FIX/elsewhere/opencode-dir" "$FIX/proj/b-link"
mkdir -p "$FIX/proj/b"
ln -s "$FIX/elsewhere/opencode-dir" "$FIX/proj/b/.opencode"
ln -s "$FIX/proj/nowhere" "$FIX/proj/dangling"
ln -s "$FIX/proj/loop2" "$FIX/proj/loop1"
ln -s "$FIX/proj/loop1" "$FIX/proj/loop2"
ln -s "$FIX/proj/nowhere-claude" "$FIX/proj/a/.claude"

(cd "$FIX/proj" && FIXDIR="$FIX" timeout 120 "$WORK/oracle") > "$EVIDENCE/config_discovery_oracle.txt" \
  || { echo "ORACLE RUN FAILED"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/config_discovery_oracle.txt")"

: > "$EVIDENCE/config_discovery_sla.txt"
for part in p1 p2a p2b p3a p3b; do
  step "part $part dump-sa"
  timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/config_discovery_harness_${part}.sla" > "$WORK/cd_${part}.sa" 2> "$EVIDENCE/config_discovery_dump_${part}.err" \
    || { echo "DUMP FAILED $part"; tail -5 "$EVIDENCE/config_discovery_dump_${part}.err"; exit 1; }
  python3 - "$WORK/cd_${part}.sa" "$WORK/cd_${part}_runtime.sa" <<'PY'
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
  rkey=$(sha256sum "$WORK/cd_${part}_runtime.sa" | cut -c1-16)
  if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
    step "part $part build runtime $rkey"
    timeout 120 "$SA" build-asm "$WORK/cd_${part}_runtime.sa" --runtime -o "$WORK/runtime_${part}.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
      && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime_${part}.s" \
      || { echo "RUNTIME BUILD FAILED $part"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
  fi
  step "part $part build-asm --object"
  timeout 120 "$SA" build-asm "$WORK/cd_${part}.sa" --object -o "$WORK/cd_${part}.s" 2> "$EVIDENCE/config_discovery_build_${part}.err" \
    || { echo "BUILD FAILED $part"; tail -8 "$EVIDENCE/config_discovery_build_${part}.err"; exit 1; }
  as -o "$WORK/cd_${part}.o" "$WORK/cd_${part}.s" && ld -o "$WORK/cd_${part}.bin" "$WORK/cd_${part}.o" "$EVIDENCE/runtime_${rkey}.o" \
    || { echo "LINK FAILED $part"; exit 1; }
  step "part $part native run"
  (cd "$FIX/proj" && FIXDIR="$FIX" timeout 120 "$WORK/cd_${part}.bin") >> "$EVIDENCE/config_discovery_sla.txt" 2> "$EVIDENCE/config_discovery_run_${part}.err" \
    || { echo "RUN FAILED $part"; tail -5 "$EVIDENCE/config_discovery_run_${part}.err"; exit 1; }
done
step "sla lines: $(wc -l < "$EVIDENCE/config_discovery_sla.txt")"

if diff -u "$EVIDENCE/config_discovery_oracle.txt" "$EVIDENCE/config_discovery_sla.txt" > "$EVIDENCE/config_discovery_diff.txt"; then
  echo "PASS config_discovery object-mode differential: $(wc -l < "$EVIDENCE/config_discovery_oracle.txt") lines, 0 diff" | tee "$EVIDENCE/config_discovery_verdict.txt"
else
  echo "FAIL config_discovery object-mode differential" | tee "$EVIDENCE/config_discovery_verdict.txt"
  head -40 "$EVIDENCE/config_discovery_diff.txt"
  exit 1
fi
step "done"
