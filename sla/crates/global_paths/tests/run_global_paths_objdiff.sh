#!/usr/bin/env bash
# global_paths object-mode differential: OCaml oracle vs SLA port
# compiled natively (dump-sa -> bear build-asm --object + runtime
# -> ld -> run). Seconds-level route; every step capped at 120s.
# Exit 0 iff canonical outputs are identical.
# Env: OCAMLC, OCAMLRUN, TEST_SLA, SA, EVIDENCE.
set -u
REPO_ROOT="$(cd "$(dirname "$0")/../../../.." && pwd)"
CRATE="$REPO_ROOT/sla/crates/global_paths"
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
cp "$REPO_ROOT/lib/global_paths.ml" "$CRATE/tests/global_paths_oracle.ml" "$WORK/"
(cd "$WORK" && OCAMLLIB="$HOME_TC/lib/ocaml" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLC" -I "$WORK" -o oracle unix.cma global_paths.ml global_paths_oracle.ml) \
  > "$EVIDENCE/global_paths_oracle_build.log" 2>&1 \
  || { echo "ORACLE BUILD FAILED"; tail -20 "$EVIDENCE/global_paths_oracle_build.log"; exit 1; }

FIX="$EVIDENCE/fix"
rm -rf "$FIX"
mkdir -p "$FIX/cwd"
PASSWD_HOME="$(python3 -c 'import os,pwd; print(pwd.getpwuid(os.getuid()).pw_dir)')"
(cd "$FIX/cwd" && FIXDIR="$FIX" CAML_LD_LIBRARY_PATH="$HOME_TC/lib/ocaml/stublibs:$HOME_TC/lib/ocaml" \
  timeout 120 "$OCAMLRUN" "$WORK/oracle") > "$EVIDENCE/global_paths_ocaml.txt" 2> "$EVIDENCE/global_paths_ocaml_stderr.txt" \
  || { echo "ORACLE RUN FAILED"; tail -5 "$EVIDENCE/global_paths_ocaml_stderr.txt"; exit 1; }
step "oracle lines: $(wc -l < "$EVIDENCE/global_paths_ocaml.txt")"

step "dump-sa harness"
timeout 120 "$TEST_SLA" --dump-sa "$CRATE/tests/global_paths_harness.sla" > "$WORK/gp.sa" 2> "$EVIDENCE/global_paths_dump.err" \
  || { echo "DUMP FAILED"; tail -5 "$EVIDENCE/global_paths_dump.err"; exit 1; }
python3 - "$WORK/gp.sa" "$WORK/gp_runtime.sa" <<'PY'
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
rkey=$(sha256sum "$WORK/gp_runtime.sa" | cut -c1-16)
if [ ! -f "$EVIDENCE/runtime_${rkey}.o" ]; then
  step "build runtime $rkey"
  timeout 120 "$SA" build-asm "$WORK/gp_runtime.sa" --runtime -o "$WORK/runtime.s" 2> "$EVIDENCE/runtime_${rkey}.err" \
    && as -o "$EVIDENCE/runtime_${rkey}.o" "$WORK/runtime.s" \
    || { echo "RUNTIME BUILD FAILED"; tail -5 "$EVIDENCE/runtime_${rkey}.err"; exit 1; }
fi
step "build-asm --object"
timeout 120 "$SA" build-asm "$WORK/gp.sa" --object -o "$WORK/gp.s" 2> "$EVIDENCE/global_paths_build.err" \
  || { echo "BUILD FAILED"; tail -8 "$EVIDENCE/global_paths_build.err"; exit 1; }
as -o "$WORK/gp.o" "$WORK/gp.s" && ld -o "$WORK/gp.bin" "$WORK/gp.o" "$EVIDENCE/runtime_${rkey}.o" \
  || { echo "LINK FAILED"; exit 1; }
step "native run"
(cd "$FIX/cwd" && FIXDIR="$FIX" PASSWD_HOME="$PASSWD_HOME" timeout 120 "$WORK/gp.bin") > "$EVIDENCE/global_paths_sla_raw.txt" 2> "$EVIDENCE/global_paths_run.err" \
  || { echo "RUN FAILED"; tail -5 "$EVIDENCE/global_paths_run.err"; exit 1; }
python3 - "$EVIDENCE/global_paths_sla_raw.txt" "$EVIDENCE/global_paths_sla.txt" "$FIX/gp_sla" <<'PY'
import os, sys
text = open(sys.argv[1], encoding="utf-8", errors="surrogateescape").read()
lines = [l for l in text.split("\n") if l != "ensure_done=1" and l != ""]
root = sys.argv[3]
dirs = []
for dirpath, dirnames, _ in os.walk(root):
    for d in dirnames:
        dirs.append(os.path.relpath(os.path.join(dirpath, d), root))
dirs.sort()
lines.append("ensure_dirs=" + ";".join(dirs))
open(sys.argv[2], "w", encoding="utf-8", newline="").write("\n".join(lines) + "\n")
PY
step "sla lines: $(wc -l < "$EVIDENCE/global_paths_sla.txt")"

if diff -u "$EVIDENCE/global_paths_ocaml.txt" "$EVIDENCE/global_paths_sla.txt" > "$EVIDENCE/global_paths_diff.txt"; then
  echo "PASS global_paths object-mode differential: $(wc -l < "$EVIDENCE/global_paths_ocaml.txt") lines, 0 diff" | tee "$EVIDENCE/global_paths_verdict.txt"
else
  echo "FAIL global_paths object-mode differential" | tee "$EVIDENCE/global_paths_verdict.txt"
  head -40 "$EVIDENCE/global_paths_diff.txt"
  exit 1
fi
step "done"
